open! Core
open! Hardcaml

module type S = sig
  module Computation : Computation.S

  (** Max size of each memory. *)
  val memory_depth : int

  (** Number of memories in our pipeline. *)
  val pipeline_depth : int
end

module Include (C : S) = struct
  include C
  module Accum = C.Computation.Accum
  module Element = C.Computation.Element
  module Step_in = C.Computation.Step_in
  module Step_out = C.Computation.Step_out
  module Element_with_valid = With_valid.Wrap.Make (Element)
  module Accum_with_valid = With_valid.Wrap.Make (Accum)

  let mem_addr_bits = Signal.address_bits_for memory_depth
end
