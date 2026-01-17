open! Core
open Hardcaml
open Signal

let output_width = 64
let max_row_length = 512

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

let create scope ({ clocking; byte; byte_valid } : _ I.t) =
  (* Buffer a row of the number of paths to each point. Write to buffer lags behind by 1, so we can look ahead to next char and see splitter.
   Read is aligned with incoming character (so we first read when we see newline, ensuring values line up starting from the next cycle). *)
  let%hw newline = byte_valid &&: (byte ==:. Char.to_int '\n') in
  let%hw past_first_row = Utils.sr clocking ~set:newline ~reset:gnd in
  let%hw first_row_paths =
    Types.Clocking.reg clocking ~enable:byte_valid
    @@ uresize (byte ==:. Char.to_int 'S') ~width:output_width
  in
  let%hw next_paths = wire output_width in
  let prev_row_fifo =
    Fifo.create
      ~scope:(Scope.sub_scope scope "fifo")
      ~clock:clocking.clock
      ~clear:clocking.clear
        (* Since writes are delayed until next byte, skip the first one. *)
      ~wr:(byte_valid &&: Utils.sr clocking ~set:byte_valid ~reset:gnd)
      ~d:(mux2 past_first_row next_paths first_row_paths)
      ~rd:(past_first_row ||: newline)
      ()
      ~capacity:max_row_length
  in
  (* Current byte is right of the [next_beam] we are computing. *)
  let%hw right_splitter = byte ==:. Char.to_int '^' in
  let%hw curr_splitter = Types.Clocking.reg clocking ~enable:byte_valid right_splitter in
  let%hw left_splitter = Types.Clocking.reg clocking ~enable:byte_valid curr_splitter in
  let%hw right_paths = prev_row_fifo.q in
  let%hw curr_paths = Types.Clocking.reg clocking ~enable:byte_valid right_paths in
  let%hw left_paths = Types.Clocking.reg clocking ~enable:byte_valid curr_paths in
  (* (not clear what should happen with two splitters in a row, but input doesn't have that. *)
  next_paths
  <-- Utils.zero_if curr_splitter curr_paths
      +: Utils.zero_unless left_splitter left_paths
      +: Utils.zero_unless right_splitter right_paths;
  (* Part 1: How many times was a beam split? *)
  let%hw part1 =
    Utils.accumulator
      ~clocking
      ~enable:(byte_valid &&: past_first_row)
      (uresize (curr_paths >:. 0 &&: curr_splitter) ~width:output_width)
  in
  (* Part 2: How many paths at the end? Zeroed on first character after newline. *)
  (* TODO: super fragile, adding extra if we get 2 newlines at end. *)
  let%hw saw_char =
    byte ==:. Char.to_int '.' ||: (byte ==:. Char.to_int '^') &&: byte_valid
  in
  let%hw empty_line = Utils.sr clocking ~enable:byte_valid ~set:newline ~reset:saw_char in
  let%hw part2 =
    Types.Clocking.reg_fb clocking ~enable:byte_valid ~width:output_width ~f:(fun c ->
      c +: next_paths |> Utils.zero_if (empty_line &&: saw_char))
  in
  let%hw result_valid =
    Utils.sr clocking ~set:(byte_valid &&: (byte ==:. 0)) ~reset:gnd
  in
  ({ part1; part2; result_valid; error = gnd; ready = vdd } : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day07" create
;;
