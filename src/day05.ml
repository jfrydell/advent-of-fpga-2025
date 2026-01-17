open! Core
open Hardcaml
open Signal

let output_width = 64
let number_width = 64

(* We get a new value every ~10 cycles, so want fewer than 10 elements per stage to avoid falling behind. With 177 intervals in the actual input, 64 stages in more than enough. *)
let memory_depth = 8
let pipeline_depth = 64

module I = struct
  type 'a t =
    { clocking : 'a Types.Clocking.t
    ; byte : 'a [@bits 8]
    ; byte_valid : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { part1 : 'a [@bits output_width]
    ; part2 : 'a [@bits output_width]
    ; result_valid : 'a
    ; error : 'a
    ; ready : 'a
    }
  [@@deriving hardcaml]
end

module Fold_map = struct
  (* Memory holds intervals, with [valid] bit so we can start with none and then add. *)
  module Element = struct
    type 'a t =
      { start : 'a [@bits number_width]
      ; end_ : 'a [@bits number_width]
      }
    [@@deriving hardcaml]
  end

  module Element_with_valid = With_valid.Wrap.Make (Element)

  (* Two types of command to fold over list:
     - Add an interval, ensuring it doesn't overlap by updating existing.
     - Determine whether a point is contained in an interval.
     All intervals are open at the start and closed at the end (so the
     endpoint can be the same for both cases). *)
  module Accum = struct
    type 'a t =
      { start : 'a [@bits number_width]
      ; end_ : 'a [@bits number_width]
      (** End of interval _or_ point to check for inclusion. *)
      ; add_interval : 'a
      (** Adds this interval where possible, updating others to ensure disjoint. *)
      ; match_counts : 'a
      ; match_ : 'a (** Whether [start] matched an existing interval. *)
      ; count : 'a [@bits output_width]
      (** Number of points included in all existing intervals. *)
      }
    [@@deriving hardcaml]
  end

  module Step_out = Interface.Empty

  module I = struct
    type 'a t =
      { acc : 'a Accum.t
      ; element : 'a Element.t
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { new_acc : 'a Accum.t
      ; overwrite_element : 'a Element_with_valid.t
      ; add_element : 'a Element_with_valid.t
      }
    [@@deriving hardcaml]
  end

  let create
    scope
    ({ acc = { start; end_; add_interval; match_counts; match_; count }
     ; element = interval
     } :
      _ I.t)
    =
    let%hw this_match = interval.start <: end_ &&: (end_ <=: interval.end_) in
    let%hw this_count = interval.end_ -: interval.start in
    (* If the intervals overlap, collapse the old one to nothing and include it with the new one. *)
    let%hw overlapping = start <: interval.end_ &&: (end_ >: interval.start) in
    let%hw min_start = mux2 (start <: interval.start) start interval.start in
    let%hw max_end = mux2 (end_ >: interval.end_) end_ interval.end_ in
    ({ new_acc =
         { start = mux2 (add_interval &&: overlapping) min_start start
         ; end_ = mux2 (add_interval &&: overlapping) max_end end_
         ; match_counts
         ; add_interval
         ; match_ = match_ ||: this_match
         ; count = count +: this_count
         }
     ; overwrite_element =
         { value = { interval with end_ = interval.start }
         ; valid = add_interval &&: overlapping
         }
     ; add_element = { value = { start; end_ }; valid = add_interval }
     }
     : _ O.t)
  ;;
end

module Fold_engine = Fold_engine.Make (struct
    module Computation = Fold_engine.Computation.From_simple (Fold_map)

    let memory_depth = memory_depth
    let pipeline_depth = pipeline_depth
  end)

let create scope ({ clocking; byte; byte_valid } : _ I.t) =
  let%hw ready = wire 1 in
  let%hw newline = byte_valid &&: (byte ==:. Char.to_int '\n') in
  let%hw accept_newline = ready &&: newline in
  let%hw accept_byte = byte_valid &&: ready in
  let%hw dash = accept_byte &&: (byte ==:. Char.to_int '-') in
  let%hw base10 =
    Types.Clocking.reg_fb clocking ~width:number_width ~enable:accept_byte ~f:(fun prev ->
      mux2
        (Utils.byte_is_digit byte)
        (Utils.times_10_trunc prev
         +: uresize ~width:number_width (Utils.byte_to_digit byte))
        (zero number_width))
  in
  let%hw engine_ready = wire 1 in
  (* At each newline, either have an interval or a value, depending on whether we saw a dash.
     Empty lines end up being the value 0, which aren't in any of our intervals. *)
  let%hw interval_start = Types.Clocking.reg clocking ~enable:dash base10 in
  let%hw seen_dash = Utils.sr clocking ~set:dash ~reset:accept_newline in
  let%hw.Fold_map.Accum.Of_signal value =
    { start = interval_start -:. 1
    ; end_ = base10
    ; add_interval = seen_dash
    ; match_counts = ~:seen_dash
    ; match_ = gnd
    ; count = zero output_width
    }
  in
  let%hw.Fold_engine.O.Of_signal engine_out =
    Fold_engine.hierarchical
      ~scope
      { clocking
      ; value = { value; valid = newline }
      ; steps_in = Fold_engine.zero_steps_in
      ; dn_ready = vdd
      }
  in
  engine_ready <-- engine_out.ready;
  (* TODO: As long as we're not receiving a newline, we're ready (kind of unrelated, but
     should add FIFO to decouple interface ready from fold engine, but I'm lazy).
     But Cyclesim doesn't seem to work with this (even with [cycle_before_clock_edge]. *)
  (* ready <== (engine_ready ||: ~:newline); *)
  ready <-- engine_ready;
  let%hw seen_end = Utils.sr clocking ~set:(accept_byte &&: byte ==:. 0) ~reset:gnd in
  let%hw result_valid = engine_out.in_flight ==:. 0 &&: seen_end in
  (* Count matching values. *)
  let%hw part1 =
    Utils.accumulator
      ~clocking
      ~enable:engine_out.result.valid
      (uresize
         ~width:output_width
         (engine_out.result.value.match_ &&: engine_out.result.value.match_counts))
  in
  let%hw part2 =
    Types.Clocking.reg
      clocking
      ~enable:engine_out.result.valid
      engine_out.result.value.count
  in
  ({ part1; part2; result_valid; error = gnd; ready } : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day05" create
;;

(* TODO: could do better with sorted list of intervals. Would be cool to store sorted in
   fold engine so we could skip entire blocks (1 cycle instead of 8 cycle latency) if past them.
   But inserting would require shifting things forward, which would take 8 cycles anyway for
   blocks after insertion point in current design. But could rotate addressing and only move
   one element per buffer. At that point thing is more complicated than [Fold_engine] (which
   is already more complicated than my original non-mapping fold engine), but designing general
   multi-memory pipelined processor thing would be interesting... *)
