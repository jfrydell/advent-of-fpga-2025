(** A pipeline which stores an array and allows values to be folded across its values. For
    example, in day 5, we stream in a list of ranges, then check whether IDs fall into one
    of these ranges.

    Implemented as a series of memories which each hold a portion of the list. When a
    folded value arrives, it is folded over the values in each memory in sequence. If each
    memory holds [k] elements, we can process a new value every [k] cycles. *)

open! Core
open! Hardcaml

module type Config = Config.S

module Computation = Computation
module Make = Top.Make
