open! Core
open Hardcaml
open Signal

let output_width = 54
let addition_width = 18
let max_cols = 4096
let col_addr_width = address_bits_for max_cols
let mul_pipeline_stages = 4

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

let accumulating_memory
  ~name
  ~op
  ~pipeline_stages
  scope
  ~first
  ~clocking
  ~number
  ~valid
  ~index
  =
  let scope = Scope.sub_scope scope name in
  let%hw prev_value = wire (width number) in
  let%hw new_value = mux2 first number @@ op prev_value number in
  let%hw write_data = Types.Clocking.pipeline clocking new_value ~n:pipeline_stages in
  let%hw write_enable = Types.Clocking.pipeline clocking valid ~n:pipeline_stages in
  (* TODO: backpressure *)
  (* Address 1 cycle behind since read is from previous cycle. *)
  let%hw write_address =
    Types.Clocking.pipeline clocking index ~n:(pipeline_stages + 1)
  in
  let ram =
    Ram.create
      ~collision_mode:Write_before_read
      ~size:max_cols
      ~read_ports:
        [| { read_clock = clocking.clock; read_enable = vdd; read_address = index } |]
      ~write_ports:
        [| { write_clock = clocking.clock; write_enable; write_data; write_address } |]
      ()
  in
  prev_value <-- ram.(0);
  prev_value
;;

let part1 scope ({ clocking; byte; byte_valid } : _ I.t) =
  (* Parse numbers row by row. *)
  let%hw digit = Utils.byte_is_digit byte in
  let%hw number =
    Types.Clocking.reg_fb
      clocking
      ~width:addition_width
      ~enable:byte_valid
      ~f:(fun prev ->
        Utils.times_10_trunc prev
        +: uresize ~width:addition_width (Utils.byte_to_digit byte)
        |> Utils.(zero_unless digit))
  in
  let%hw saw_number = Utils.sr clocking ~enable:byte_valid ~set:digit ~reset:~:digit in
  let%hw column_valid = byte_valid &&: ~:digit &&: saw_number in
  (* Delay symbol by a cycle to match column and ensure [index] is set one cycle before. *)
  let%hw symbol_valid =
    byte_valid
    &&: (byte ==:. Char.to_int '*' ||: (byte ==:. Char.to_int '+'))
    |> Types.Clocking.reg clocking
  in
  let%hw symbol_mul =
    byte_valid &&: (byte ==:. Char.to_int '*') |> Types.Clocking.reg clocking
  in
  let%hw newline = byte_valid &&: (byte ==:. Char.to_int '\n') in
  let%hw index =
    Types.Clocking.reg_fb
      { clocking with clear = clocking.clear ||: newline }
      ~enable:(column_valid ||: symbol_valid)
      ~width:col_addr_width
      ~f:(fun i -> i +:. 1)
  in
  let%hw first = ~:(Utils.sr clocking ~set:newline ~reset:gnd) in
  let%hw add_accum =
    accumulating_memory
      ~name:"add"
      ~op:( +: )
      ~pipeline_stages:1
      scope
      ~clocking
      ~first
      ~number
      ~index
      ~valid:column_valid
  in
  let%hw mul_accum =
    accumulating_memory
      ~name:"mul"
      ~op:(fun a b -> uresize ~width:output_width (a *: b))
      ~pipeline_stages:mul_pipeline_stages
      scope
      ~clocking
      ~first
      ~number:(uresize ~width:output_width number)
      ~index
      ~valid:column_valid
  in
  (* Accumulate the cycle after we see symbol, as [index] was correct the previous cycle. *)
  Utils.accumulator
    ~clocking
    ~enable:symbol_valid
    (mux2 symbol_mul mul_accum (uresize ~width:output_width add_accum))
;;

let part2 scope ({ clocking; byte; byte_valid } : _ I.t) =
  (* Build number in each column of file. *)
  let%hw newline = byte_valid &&: (byte ==:. Char.to_int '\n') in
  let%hw first_line = ~:(Utils.sr clocking ~set:newline ~reset:gnd) in
  let%hw col = wire col_addr_width in
  let%hw next_col = mux2 byte_valid (col +:. 1 |> Utils.zero_if newline) col in
  col <-- Types.Clocking.reg clocking next_col;
  let%hw is_digit = Utils.byte_is_digit byte in
  (* For first line, want to initialize all elements to 0, so ignore [is_digit] and mux in zero.
     Then, we can identify column breaks by zeros (relying on there being no actual 0s in the input). *)
  let%hw digit = Utils.zero_unless is_digit (Utils.byte_to_digit byte) in
  let%hw column_number =
    accumulating_memory
      ~name:"column_numbers"
      ~op:(fun a b -> Utils.times_10_trunc a +: b)
      ~pipeline_stages:1
      scope
      ~clocking
      ~first:first_line
      ~number:(uresize ~width:addition_width digit)
      ~index:next_col
      ~valid:(byte_valid &&: (is_digit ||: first_line))
  in
  (* Add/multiply as we get last column of symbols. TODO: pipeline multiply *)
  let%hw column_gap = column_number ==:. 0 in
  let%hw add_acc =
    Types.Clocking.reg_fb ~enable:byte_valid clocking ~width:addition_width ~f:(fun v ->
      v +: column_number |> Utils.zero_if column_gap)
  in
  let%hw mul_acc =
    Types.Clocking.reg_fb ~enable:byte_valid clocking ~width:output_width ~f:(fun v ->
      mux2
        (v ==:. 0)
        (uresize ~width:output_width column_number)
        (uresize ~width:output_width (v *: column_number))
      |> Utils.zero_if column_gap)
  in
  let%hw saw_mul =
    Utils.sr
      clocking
      ~set:(byte_valid &&: (byte ==:. Char.to_int '*'))
      ~reset:(byte_valid &&: (byte ==:. Char.to_int '+'))
  in
  let%hw saw_symbol =
    Utils.sr
      clocking
      ~set:(byte_valid &&: (byte ==:. Char.to_int '*' ||: (byte ==:. Char.to_int '+')))
      ~reset:gnd
  in
  Types.Clocking.reg_fb
    ~enable:(byte_valid &&: column_gap &&: saw_symbol)
    clocking
    ~width:output_width
    ~f:(fun v -> v +: mux2 saw_mul mul_acc (uresize ~width:output_width add_acc))
;;

let create scope ins =
  let%hw part1 = part1 (Scope.sub_scope scope "part1") ins in
  let%hw part2 = part2 (Scope.sub_scope scope "part2") ins in
  let%hw result_valid =
    Utils.sr ins.clocking ~set:(ins.byte_valid &&: ins.byte ==:. 0) ~reset:gnd
  in
  ({ part1; part2; result_valid; error = gnd; ready = vdd } : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day06" create
;;
