open! Core
open! Hardcaml

module type S = sig
  (** Elements stored in the memories along the pipeline. *)
  module Element : Interface.S

  (** Value being folded across [Element]s, updated with each element processed. *)
  module Accum : Interface.S

  (** Inputs to each instantiation of the computation, one per stage. *)
  module Step_in : Interface.S

  (** Output at each stage, separate from the folded value. *)
  module Step_out : Interface.S

  module Element_with_valid : With_valid.Wrap.M(Element).S
  module Accum_with_valid : With_valid.Wrap.M(Accum).S

  module I : sig
    type 'a t =
      { acc : 'a Accum_with_valid.t
      (** [acc.valid] is low if there isn't an actual computation going on. In this case,
          most of the outputs are ignored, but [step_out] is still passed through to the
          output. *)
      ; element : 'a Element_with_valid.t
      ; step_in : 'a Step_in.t
      ; ready : 'a (** If [done_], an [overwrite_element] will be accepted this cycle. *)
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { new_acc : 'a Accum.t
      (** New accumulator value. [acc] will take on this value on the next cycle,
          regardless of the state of valid signals, [ready], or [done_]. *)
      ; overwrite_element : 'a Element_with_valid.t
      (** Element to overwrite the currently-read [element] with. *)
      ; step_out : 'a Step_out.t
      (** Output of this step. This should be set to some default/invalid value if
          [acc.valid] is low. *)
      ; done_ : 'a
      (** Signifies that our computation is done and we can move on to the next element,
          possibly overwriting the current element or moving on to the next stage. This
          should only be set when [element.valid] is high and held until [ready] is high,
          at which point [element.valid] will fall until/unless there is another element
          to process. *)
      ; add_element : 'a Element_with_valid.t
      (** Element to add based on the input [acc]. This is read after folding over all
          [element]s already in the list, and is thus should depend only on [acc]. *)
      }
    [@@deriving hardcaml]
  end

  val create : Scope.t -> Interface.Create_fn(I)(O).t
end

(** A computation with no sidechannel in/outs where all outputs are computed
    combinationally from the input. *)
module type Simple = sig
  module Element : Interface.S
  module Accum : Interface.S
  module Element_with_valid : With_valid.Wrap.M(Element).S

  module I : sig
    type 'a t =
      { acc : 'a Accum.t
      ; element : 'a Element.t
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { new_acc : 'a Accum.t
      ; overwrite_element : 'a Element_with_valid.t
      ; add_element : 'a Element_with_valid.t
      }
    [@@deriving hardcaml]
  end

  val create : Scope.t -> Interface.Create_fn(I)(O).t
end

module From_simple (C : Simple) = struct
  module Element = C.Element
  module Accum = C.Accum
  module Step_in = Interface.Empty
  module Step_out = Interface.Empty
  module Element_with_valid = C.Element_with_valid
  module Accum_with_valid = With_valid.Wrap.Make (Accum)

  module I = struct
    type 'a t =
      { acc : 'a Accum_with_valid.t
      ; element : 'a Element_with_valid.t
      ; step_in : 'a Step_in.t
      ; ready : 'a
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { new_acc : 'a Accum.t
      ; overwrite_element : 'a Element_with_valid.t
      ; step_out : 'a Step_out.t
      ; done_ : 'a
      ; add_element : 'a Element_with_valid.t
      }
    [@@deriving hardcaml]
  end

  let create scope ({ acc; element; step_in = _; ready } : _ I.t) =
    let open Signal in
    let s = C.create scope { acc = acc.value; element = element.value } in
    let step = acc.valid &&: element.valid &&: ready in
    ({ new_acc = Accum.Of_signal.mux2 step s.new_acc acc.value
     ; overwrite_element =
         { s.overwrite_element with valid = s.overwrite_element.valid &&: step }
     ; add_element = s.add_element
     ; step_out = Step_out.Of_signal.zero ()
     ; done_ = acc.valid &&: element.valid
     }
     : _ O.t)
  ;;
end
