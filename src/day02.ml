open! Core
open Hardcaml
open Signal

let max_digits = 16
let id_width = 32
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

(** Get the sum of invalid IDs with a given number of repeats before a streamed-in base 10
    number assuming it has a given number of digits. We can calculate the sum of such IDs
    by summing the 'repetends', which will be consecutive, and multiplying by
    e.g. 1001001. *)
module Sum_invalid_before = struct
  module I = struct
    type 'a t =
      { clocking : 'a Types.Clocking.t
      ; digit : 'a [@bits 4]
      ; valid : 'a
      ; inclusive : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { sum : 'a [@bits output_width]
      (** Sum of invalid IDs before number, so 99 -> 8 (11,22,...,88). Only valid when
          `valid` has been high `num_digits` times since last clear. *)
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  (** Thing to multiply repetend by to get invalid ID, given a number of repeats and
      repetend length. *)
  let rec multiplier ~rep_len ~repeats =
    (* Could use power series formula, but this is fine. *)
    if repeats = 1
    then 1
    else multiplier ~rep_len ~repeats:(repeats - 1) + Int.pow 10 (rep_len * (repeats - 1))
  ;;

  let rec sum_invalid_fewer_digits_than ~repeats n =
    if n <= 1
    then 0
    else if n % repeats <> 1
    then sum_invalid_fewer_digits_than ~repeats (n - 1)
    else (
      let rep_len = (n - 1) / repeats in
      (* (10^half + 1) * (sum from 10^(half-1) to 10^half - 1) *)
      let min_rep = Int.pow 10 (rep_len - 1) in
      let max_rep = Int.pow 10 rep_len - 1 in
      let this_digits =
        multiplier ~rep_len ~repeats * (max_rep - min_rep + 1) * (min_rep + max_rep) / 2
      in
      this_digits + sum_invalid_fewer_digits_than ~repeats (n - 1))
  ;;

  let create scope ({ clocking; digit; valid; inclusive } : _ I.t) ~repeats ~num_digits =
    if num_digits = 0
    then { O.sum = zero output_width }
    else if num_digits % repeats <> 0
    then
      { O.sum =
          of_int_trunc ~width:output_width
          @@ sum_invalid_fewer_digits_than ~repeats num_digits
      }
    else (
      let rep_len = num_digits / repeats in
      (* Extract the first [rep_len] digits as a number. The invalid ID made up of [first_rep] will be either the last invalid below our number, or the first above it. *)
      let%hw gotten_rep = Types.Clocking.pipeline clocking ~enable:valid ~n:rep_len vdd in
      let%hw first_rep =
        Types.Clocking.reg_fb
          clocking
          ~enable:(valid &: ~:gotten_rep)
          ~width:id_width
          ~f:(fun v ->
            uresize (v *: of_int_trunc ~width:4 10) ~width:id_width
            +: uresize digit ~width:id_width)
      in
      (* Get cycling stream of [first_rep] to see if input is above or below invalid ID made up of that repeating. *)
      let%hw first_rep_repeating = wire 4 in
      first_rep_repeating
      <-- mux2
            gotten_rep
            (Types.Clocking.pipeline
               clocking
               ~enable:valid
               ~n:rep_len
               first_rep_repeating)
            digit;
      (* Compare digit by digit to see whether [first_rep_repeating] should be included in sum below input. *)
      let%hw first_rep_greater = wire 1 in
      let%hw first_rep_less =
        Utils.sr
          clocking
          ~enable:valid
          ~set:(first_rep_repeating <: digit &&: ~:first_rep_greater)
          ~reset:gnd
      in
      first_rep_greater
      <-- Utils.sr
            clocking
            ~enable:valid
            ~set:(first_rep_repeating >: digit &&: ~:first_rep_less)
            ~reset:gnd;
      (* Find lowest repetend past our input based on whether [first_rep_repeating] is included or not. *)
      let%hw first_rep_included = mux2 inclusive ~:first_rep_greater first_rep_less in
      let%hw past_max_rep = first_rep +: uresize first_rep_included ~width:32 in
      let%hw min_rep = of_int_trunc ~width:32 @@ Int.pow 10 (rep_len - 1) in
      (* Sum all possible repetends, multiply by 100...001, and add smaller digits. *)
      let%hw rep_sum =
        (past_max_rep -:. 1 +: min_rep) *: (past_max_rep -: min_rep)
        |> drop_bottom ~width:1
      in
      let multiplier = of_int_trunc ~width:output_width @@ multiplier ~repeats ~rep_len in
      let%hw sum =
        uresize (rep_sum *: multiplier) ~width:output_width
        +:. sum_invalid_fewer_digits_than ~repeats num_digits
      in
      ({ sum } : _ O.t))
  ;;
end

(** Want to count IDs made up of k>1 repeats exactly once. Tricky because things like
    111111 count as 2, 3, and 6 repeats. But if add 2-repeats and 3-repeats and subtract
    6-repeats, we count it once in total. This list stores each repeat count and what we
    need to weight it by to count each length once. (Looks like this is negative the
    Mobius function, which is interesting and means it's always +/- 1 or 0.) *)
let repeat_coefficients =
  let rec build sofar k =
    if k > max_digits
    then sofar
    else (
      let current_coeff =
        List.filter_map sofar ~f:(fun (k', c) -> if k % k' = 0 then Some c else None)
        |> List.fold ~init:0 ~f:( + )
      in
      build (sofar @ [ k, 1 - current_coeff ]) (k + 1))
  in
  build [] 2
;;

let create scope ({ clocking; byte; byte_valid } : _ I.t) =
  let%hw digit = Utils.byte_to_digit byte in
  let%hw id_done = byte_valid &&: ~:(Utils.byte_is_digit byte) in
  let clear_per_id = { clocking with clear = id_done } in
  let%hw end_of_interval =
    Types.Clocking.reg_fb clocking ~enable:id_done ~width:1 ~f:( ~: )
  in
  let%hw digit_count =
    Types.Clocking.reg_fb
      clear_per_id
      ~width:(num_bits_to_represent max_digits)
      ~f:(fun c -> c +: uresize byte_valid ~width:(width c))
  in
  (* Get the number of invalid IDs before each ID being input for each length of repeats by instantiating a module for each digit length. *)
  let sums =
    List.map repeat_coefficients ~f:(fun (repeats, _) ->
      List.init (max_digits + 1) ~f:(fun num_digits ->
        Sum_invalid_before.create
          (Scope.sub_scope
             scope
             [%string "index_repeat%{repeats#Int}_digits%{num_digits#Int}"])
          { clocking = clear_per_id
          ; digit
          ; valid =
              byte_valid &: Utils.byte_is_digit byte
              (* Count end of interval as before end, start as after start. *)
          ; inclusive = end_of_interval
          }
          ~repeats
          ~num_digits)
      |> List.map ~f:(fun i -> i.sum)
      |> mux digit_count)
  in
  (* Get sum for just repeats=2 for part 1, and sum with coefficients for part 2. *)
  assert (fst @@ List.hd_exn repeat_coefficients = 2);
  let%hw part1_id_sum = List.hd_exn sums in
  let%hw part2_id_sum =
    List.fold2_exn
      repeat_coefficients
      sums
      ~init:(zero output_width)
      ~f:(fun acc (_, coeff) s ->
        match coeff with
        | 0 -> acc
        | 1 -> acc +: s
        | -1 -> acc -: s
        | c -> raise_s [%message "unexpected coefficient" (c : int)])
  in
  (* Sum within interval is just sum through end minus sum to start, then add for each interval. *)
  let sum_intervals id_sum =
    let prev_sum = Types.Clocking.reg clocking ~enable:id_done id_sum in
    Types.Clocking.reg_fb
      clocking
      ~enable:(id_done &: end_of_interval)
      ~width:output_width
      ~f:(fun s -> s +: id_sum -: prev_sum)
  in
  ({ part1 = sum_intervals part1_id_sum
   ; part2 = sum_intervals part2_id_sum
   ; result_valid = Utils.sr clocking ~reset:gnd ~set:(byte_valid &&: (byte ==:. 0))
   ; error = gnd
   ; ready = vdd
   }
   : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day02" create
;;
