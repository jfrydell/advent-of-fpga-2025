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
    }
  [@@deriving hardcaml ~rtlmangle:"$"]
end

let create scope ({ clocking; byte; byte_valid } : _ I.t) =
  let%hw _byte = Types.Clocking.reg clocking ~enable:byte_valid byte in
  ({ part1 = zero output_width
   ; part2 = zero output_width
   ; result_valid = gnd
   ; error = gnd
   }
   : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical ~name:"day00" create
;;
