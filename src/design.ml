open! Core
open! Hardcaml

module type S = sig
  module I : sig
    type 'a t =
      { clocking : 'a Types.Clocking.t
      ; byte : 'a [@bits 8]
      ; byte_valid : 'a
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { part1 : 'a [@bits output_width]
      ; part2 : 'a [@bits output_width]
      ; result_valid : 'a
      ; error : 'a
      ; ready : 'a
      }
    [@@deriving hardcaml]
  end

  val hierarchical : scope:Scope.t -> Interface.Create_fn(I)(O).t
end
