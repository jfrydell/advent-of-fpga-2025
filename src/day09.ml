open! Core
open Hardcaml
open Signal

let output_width = 48
let coord_width = 18
let memory_depth = 32
let pipeline_depth = 32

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
  module Element = struct
    type 'a t =
      { x : 'a [@bits coord_width]
      ; y : 'a [@bits coord_width]
      }
    [@@deriving hardcaml]
  end

  module Accum = struct
    type 'a t =
      { new_coord : 'a Element.t
      ; best_area : 'a [@bits output_width]
      }
    [@@deriving hardcaml]
  end

  module I = struct
    type 'a t =
      { acc : 'a Accum.t
      ; element : 'a Element.t
      }
    [@@deriving hardcaml]
  end

  module Element_with_valid = With_valid.Wrap.Make (Element)

  module O = struct
    type 'a t =
      { new_acc : 'a Accum.t
      ; overwrite_element : 'a Element_with_valid.t
      ; add_element : 'a Element_with_valid.t
      }
    [@@deriving hardcaml]
  end

  let create scope ({ acc = { new_coord; best_area }; element } : _ I.t) =
    let abs n = mux2 (msb n) (negate n) n in
    let%hw diff_x = ue new_coord.x -: ue element.x |> abs in
    let%hw diff_y = ue new_coord.y -: ue element.y |> abs in
    let%hw area = (diff_x +:. 1) *+ (diff_y +:. 1) |> uresize ~width:output_width in
    ({ new_acc = { new_coord; best_area = mux2 (area >: best_area) area best_area }
     ; overwrite_element = { valid = gnd; value = Element.Of_signal.zero () }
     ; add_element = { valid = vdd; value = new_coord }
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
  let%hw accept_byte = byte_valid &&: ready in
  let%hw base10 =
    Types.Clocking.reg_fb clocking ~width:coord_width ~enable:accept_byte ~f:(fun prev ->
      Utils.zero_unless
        (Utils.byte_is_digit byte)
        (Utils.times_10_trunc prev
         +: uresize ~width:coord_width (Utils.byte_to_digit byte)))
  in
  let%hw x =
    Types.Clocking.reg clocking ~enable:(byte ==:. Char.to_int ',' &&: accept_byte) base10
  in
  let%hw newline = byte ==:. Char.to_int '\n' &&: accept_byte in
  let%hw.Fold_engine.O.Of_signal engine_out =
    Fold_engine.hierarchical
      ~scope
      { clocking
      ; value =
          { value = { new_coord = { x; y = base10 }; best_area = zero output_width }
          ; valid = newline
          }
      ; steps_in = Fold_engine.zero_steps_in
      ; dn_ready = vdd
      }
  in
  (* TODO: can be ready even when engine not, either because input is not newline or with fifo separating the two *)
  ready <-- engine_out.ready;
  let%hw seen_end = Utils.sr clocking ~set:(accept_byte &&: byte ==:. 0) ~reset:gnd in
  let%hw result_valid = engine_out.in_flight ==:. 0 &&: seen_end in
  let%hw part1 =
    Types.Clocking.reg_fb
      clocking
      ~enable:engine_out.result.valid
      ~width:output_width
      ~f:(fun prev_max ->
        mux2
          (prev_max >: engine_out.result.value.best_area)
          prev_max
          engine_out.result.value.best_area)
  in
  ({ part1; part2 = zero output_width; result_valid; error = gnd; ready } : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day09" create
;;
