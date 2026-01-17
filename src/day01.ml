open! Core
open Hardcaml
open Signal

(** Take in the actual stream of bytes of the input file. *)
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
    { part1 : 'a [@bits 32]
    (** Number of times the dial has hit 0. Valid the cycle after the last rotation. *)
    ; part2 : 'a [@bits 32] (** Number of times the dial has gone over or hit 0. *)
    ; result_valid : 'a
    ; error : 'a
    ; ready : 'a
    }
  [@@deriving hardcaml ~rtlmangle:"$"]
end

(** Track the position and number of zeros given rotations from -100 to 100. *)
let process scope ~clocking ~rotation ~rotation_valid ~full_rotations =
  (* Extend rotation to 9 bits so we know if we over or underflowed. *)
  let rotation = se rotation in
  let%hw_var pos =
    Types.Clocking.Var.reg_with_int_default clocking ~width:9 ~clear_to:50
  in
  let%hw_var part1 = Types.Clocking.Var.reg clocking ~width:32 in
  let%hw_var part2 = Types.Clocking.Var.reg clocking ~width:32 in
  let%hw new_pos_denorm = pos.value +: rotation in
  let%hw overflow_left = msb new_pos_denorm in
  let%hw overflow_right = new_pos_denorm >=:. 100 in
  let%hw new_pos =
    mux2 overflow_left (new_pos_denorm +:. 100)
    @@ mux2 overflow_right (new_pos_denorm -:. 100) new_pos_denorm
  in
  (* probably better for critical path to use denorm with an extra comparison. no need for -100 case, as we can't rotate by that much *)
  let%hw new_pos_zero = new_pos_denorm ==:. 0 ||: (new_pos_denorm ==:. 100) in
  (* feels like there should be a nicer way to do this, but i guess it's fine *)
  let%hw pass_through_zero =
    new_pos_zero
    ||: (overflow_right &&: ~:overflow_left)
    ||: (pos.value <>:. 0 &&: overflow_left)
  in
  Always.(
    compile
      [ when_
          rotation_valid
          [ pos <-- new_pos
          ; when_ new_pos_zero [ part1 <-- part1.value +:. 1 ]
          ; part2 <-- part2.value +: full_rotations +: uresize pass_through_zero ~width:32
          ]
      ]);
  part1.value, part2.value
;;

(** Convert the input stream of bytes into rotations and feed into [process]. *)
let create scope ({ clocking; byte; byte_valid } : _ I.t) =
  let%hw newline = byte_valid &&: (byte ==:. Char.to_int '\n') in
  (* When we see an [L] or [R], set direction. 0 = right, 1 = left. *)
  let%hw dir =
    Utils.sr clocking ~set:(byte ==:. Char.to_int 'L') ~reset:(byte ==:. Char.to_int 'R')
  in
  (* Track the value of the last two digits we've seen, as well as any digits beyond that separately for full rotations. Resets on clear or newline to handle 1 digit numbers correctly. *)
  let%hw valid_digit =
    byte_valid &&: (byte >=:. Char.to_int '0') &&: (byte <=:. Char.to_int '9')
  in
  let%hw digit = byte -:. Char.to_int '0' |> uresize ~width:4 in
  let clear_on_newline = { clocking with clear = clocking.clear ||: newline } in
  let%hw ones_digit = Types.Clocking.reg clear_on_newline ~enable:valid_digit digit in
  let%hw tens_digit =
    Types.Clocking.reg clear_on_newline ~enable:valid_digit ones_digit
  in
  let%hw rotation_magnitude =
    Types.Clocking.reg
      clear_on_newline
      ~enable:valid_digit
      ((ones_digit *: of_int_trunc ~width:4 10) +: uresize digit ~width:8)
  in
  let%hw full_rotations =
    Types.Clocking.reg_fb clear_on_newline ~enable:valid_digit ~width:32 ~f:(fun r ->
      uresize (r *: of_int_trunc ~width:4 10) ~width:32 +: uresize tens_digit ~width:32)
  in
  (* Feed rotations into [process]. *)
  let%hw rotation = mux2 dir (negate rotation_magnitude) rotation_magnitude in
  let%hw input_done = Utils.sr clocking ~reset:gnd ~set:(byte_valid &&: (byte ==:. 0)) in
  let part1, part2 =
    process scope ~clocking ~rotation ~rotation_valid:newline ~full_rotations
  in
  ({ part1; part2; result_valid = input_done; error = gnd; ready = vdd } : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day01" create
;;
