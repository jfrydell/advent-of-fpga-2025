open! Core
open Hardcaml
open Signal

let output_width = 64
let max_row_length = 500

(* Big buffer for entire grid to run it multiple times. *)
let loopback_buffer_capacity = 65536

(* Number of pipelined [Remove_accessible] stages (after running through all of them, we loop back to the start. *)
let stages = 16

module I = struct
  type 'a t =
    { clocking : 'a Types.Clocking.t
    ; byte : 'a [@bits 8]
    ; byte_valid : 'a
    }
  [@@deriving hardcaml ~rtlmangle:"$"]
end

module O = struct
  type 'a t =
    { part1 : 'a [@bits output_width]
    ; part2 : 'a [@bits output_width]
    ; result_valid : 'a
    ; error : 'a
    ; ready : 'a
    }
  [@@deriving hardcaml ~rtlmangle:"$"]
end

(** Buffer a row of data in a FIFO, outputting it in sync with the next row. The cycle
    after [newline] first goes high, the output is the first input [data]. Any time data
    is [valid] after that, we move on to the next, ensuring the output will always be
    aligned with the input (it's basically a showahead FIFO). *)
let row_buffer scope ~name ~capacity ~clocking ~data ~valid ~newline =
  let seen_newline = Utils.sr clocking ~style:`Mealy ~set:newline ~reset:gnd in
  let fifo =
    Fifo.create
      ~scope:(Scope.sub_scope scope name)
      ~clock:clocking.clock
      ~clear:clocking.clear
      ~wr:valid
      ~d:data
      ~rd:(valid &&: seen_newline)
      ~capacity
      ()
  in
  fifo.q
;;

(* Count and remove forklift-accessible rolls. *)
module Remove_accessible = struct
  module I = struct
    type 'a t =
      { clocking : 'a Types.Clocking.t
      ; roll : 'a
      ; valid : 'a
      (** Valid, including a non-roll between each row and an empty row in between grids
          to avoid having to deal with borders. *)
      ; newline : 'a
      (** For buffering a row. Just needs to be high for the first time after one row's
          worth of [valid]. *)
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { count : 'a [@bits output_width]
      ; out_roll : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  let create scope ({ clocking; roll; valid; newline } : _ I.t) =
    (* Buffer 3x3 window. *)
    let rec build_window ~width ~height data =
      if height = 0
      then []
      else
        Utils.shreg clocking ~enable:valid ~len:width data
        @ build_window
            ~width
            ~height:(height - 1)
            (row_buffer
               scope
               ~name:[%string "row_buffer_%{height#Int}"]
               ~capacity:max_row_length
               ~clocking
               ~data
               ~valid
               ~newline)
    in
    let window = build_window ~width:3 ~height:3 roll in
    Utils.name_list scope window "window";
    let%hw center = List.nth_exn window 4 in
    (* Can access roll at [center] if window includes less than 5 rolls, including center. *)
    let%hw access_center = center &: (popcount (concat_lsb window) <:. 5) in
    let%hw count =
      Utils.accumulator
        ~clocking
        ~enable:valid
        (uresize access_center ~width:output_width)
    in
    ({ count; out_roll = center &: ~:access_center } : _ O.t)
  ;;

  let hierarchical ?instance =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ?instance ~name:"remove_accessible" create
  ;;
end

let create scope ({ clocking; byte; byte_valid } : _ I.t) =
  let%hw newline = byte_valid &&: (byte ==:. Char.to_int '\n') in
  let%hw input_roll = byte ==:. Char.to_int '@' in
  (* Feed roll into several [Remove_accessible]s in a row to pipeline multiple stages of removing. *)
  let%hw first_stage_roll = wire 1 in
  let%hw valid = wire 1 in
  let remove_stages =
    let rec build n roll =
      if n = stages
      then []
      else (
        let this_stage =
          Remove_accessible.hierarchical
            ~instance:[%string "remove_accessible_%{n#Int}"]
            ~scope
            { clocking; roll; valid; newline }
        in
        this_stage :: build (n + 1) this_stage.out_roll)
    in
    build 0 first_stage_roll
  in
  (* Once the initial stream is done, we continue feeding data in. First a row of blanks to flush last
     row of input through, then switch over to loopback from last stage to keep removing rolls. *)
  let%hw initial_load_done =
    Utils.sr clocking ~set:(byte_valid &&: byte ==:. 0) ~reset:gnd
  in
  valid <-- (byte_valid ||: initial_load_done);
  let%hw first_iter_processed =
    row_buffer
      scope
      ~name:"initial_load_rowbuffer"
      ~capacity:max_row_length
      ~clocking
      ~data:initial_load_done
      ~valid
      ~newline
  in
  (* Feed last stage back into the first once input and following line are flushed. *)
  let loopback =
    Fifo.create
      ~scope:(Scope.sub_scope scope "loopback_fifo")
      ~clock:clocking.clock
      ~clear:clocking.clear
      ~wr:valid
      ~d:(List.last_exn remove_stages).out_roll
      ~rd:first_iter_processed
      ~capacity:loopback_buffer_capacity
      ()
  in
  first_stage_roll <-- mux2 first_iter_processed loopback.q input_roll;
  (* Part 1 is just first stage count once first iteration is done, part 2 is sum of all. *)
  let%hw part1 =
    Types.Clocking.reg
      clocking
      ~enable:~:first_iter_processed
      (List.hd_exn remove_stages).count
  in
  let%hw part2 =
    List.map remove_stages ~f:(fun s -> s.count)
    |> tree ~arity:2 ~f:(fun l -> Types.Clocking.reg clocking (reduce ~f:( +: ) l))
  in
  (* Count number of input bytes, including buffer, and output valid if we don't remove anything for that many cycles. Could make this more precise for lower latency, but it's fine. *)
  let%hw input_count =
    Utils.accumulator
      ~clocking
      ~enable:(valid &&: ~:first_iter_processed)
      (one output_width)
  in
  let%hw watchdog_counter =
    Types.Clocking.reg_fb clocking ~width:output_width ~f:(fun q ->
      mux2 (q >: input_count) (zero output_width) (q +:. 1))
  in
  let%hw old_part2 =
    Types.Clocking.reg clocking ~enable:(watchdog_counter ==:. 0) part2
  in
  let%hw result_valid =
    Utils.sr
      clocking
      ~set:(watchdog_counter ==:. 0 &&: first_iter_processed &&: (part2 ==: old_part2))
      ~reset:gnd
  in
  ({ part1; part2; result_valid; error = loopback.nearly_full; ready = vdd } : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day04" create
;;
