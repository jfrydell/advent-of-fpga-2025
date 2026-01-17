open! Core
open Hardcaml
open Signal

let output_width = 64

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

(* Find the biggest joltage made up of [n] numbers from a stream.
   Output is valid the cycle after the last digit, so latching and clearing on non-digit is intended.
   Works by considering a sliding window of [n], overwriting a digit and all the ones after it in
   the best solution if the current window's digit is greater. *)
let search scope n ~clocking ~digit ~valid =
  (* Construct window. Lists are numbered from least to most significant. *)
  let window =
    let rec build n s =
      if n = 0
      then []
      else s :: build (n - 1) (Types.Clocking.reg clocking ~enable:valid s)
    in
    build n digit
  in
  Utils.name_list scope window "window";
  (* Registers for best so far, with wires to update to window. *)
  let update = List.init n ~f:(fun _ -> wire 1) in
  Utils.name_list scope update "update";
  let best_digits =
    List.map2_exn window update ~f:(fun w u -> Types.Clocking.reg clocking ~enable:u w)
  in
  Utils.name_list scope best_digits "best_digits";
  (* Update when found a better digit somewhere above (to avoid reordering). *)
  let found_better =
    List.map2_exn best_digits window ~f:(fun best new_ -> new_ >: best)
  in
  Utils.name_list scope found_better "found_better";
  List.iteri update ~f:(fun i u ->
    u <-- tree ~arity:3 ~f:(reduce ~f:( ||: )) (List.drop found_better i));
  (* Avoid multiplications when calculating best (just because we can). *)
  let multiplied_window =
    let rec build n s =
      if n = 0
      then []
      else
        s
        :: build
             (n - 1)
             (Types.Clocking.reg clocking ~enable:valid (Utils.times_10_trunc s))
    in
    build n (uresize ~width:output_width digit)
  in
  Utils.name_list scope multiplied_window "multiplied_window";
  let multiplied_best =
    List.map2_exn multiplied_window update ~f:(fun w u ->
      Types.Clocking.reg clocking ~enable:u w)
  in
  Utils.name_list scope multiplied_best "multiplied_best";
  tree ~arity:3 ~f:(reduce ~f:( +: )) multiplied_best
;;

let create scope ({ clocking; byte; byte_valid } : _ I.t) =
  let%hw on_last_digit = byte_valid &: ~:(Utils.byte_is_digit byte) in
  let clocking_clearline = { clocking with clear = on_last_digit } in
  let%hw digit = Utils.byte_to_digit byte in
  let%hw part1_perline =
    search
      (Scope.sub_scope scope "part1")
      2
      ~clocking:clocking_clearline
      ~digit
      ~valid:byte_valid
  in
  let%hw part2_perline =
    search
      (Scope.sub_scope scope "part2")
      12
      ~clocking:clocking_clearline
      ~digit
      ~valid:byte_valid
  in
  ({ part1 = Utils.accumulator ~clocking ~enable:on_last_digit part1_perline
   ; part2 = Utils.accumulator ~clocking ~enable:on_last_digit part2_perline
   ; result_valid = Utils.sr clocking ~reset:gnd ~set:(byte_valid &&: (byte ==:. 0))
   ; error = gnd
   ; ready = vdd
   }
   : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day03" create
;;
