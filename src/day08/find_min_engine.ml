open Common
open Signal

(** Store the closest connections in the array, replacing larger ones, or invert to read
    out the mins. *)
module Computation = struct
  module Element = Connection

  module Accum = struct
    type 'a t =
      { to_insert : 'a Connection.t
      ; invert : 'a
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

  let create scope ({ acc = { to_insert; invert }; element } : _ I.t) =
    let%hw swap = (to_insert.dist <: element.dist) ^: invert in
    ({ new_acc = { to_insert = Connection.Of_signal.mux2 swap element to_insert; invert }
     ; overwrite_element = { valid = swap; value = to_insert }
     ; add_element = { valid = ~:invert; value = to_insert }
     }
     : _ O.t)
  ;;
end

module Engine = Fold_engine.Make (struct
    module Computation = Fold_engine.Computation.From_simple (Computation)

    let memory_depth = findmin_memory_depth
    let pipeline_depth = findmin_pipeline_depth
  end)

module I = struct
  type 'a t =
    { clocking : 'a Types.Clocking.t
    ; connections : 'a Connection_with_valid.t list [@length calcdist_pipeline_depth]
    ; dn_ready : 'a
    ; read_out : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { up_ready : 'a list [@length calcdist_pipeline_depth]
    ; min_conn : 'a Connection_with_valid.t
    ; err : 'a
    }
  [@@deriving hardcaml]
end

let create scope ({ clocking; connections; dn_ready; read_out } : _ I.t) =
  let%hw engine_ready = wire 1 in
  (* Accept input early if its above the smallest rejected distance we've seen. *)
  let%hw_list early_ack = List.init calcdist_pipeline_depth ~f:(fun _ -> wire 1) in
  let%hw_list up_ready_post_early =
    List.init calcdist_pipeline_depth ~f:(fun _ -> wire 1)
  in
  let%hw.Connection_with_valid.Of_signal arbed_conn =
    Arbitrate.arbitrate_connections
      ~clocking
      ~ins:
        (List.map2_exn connections early_ack ~f:(fun v e ->
           { v with valid = v.valid &&: ~:e }))
      ~dn_ready:engine_ready
      ~up_ready_wires:up_ready_post_early
  in
  (* Delay read out to ensure arbitration is done. *)
  let%hw read_out_delayed =
    Types.Clocking.pipeline
      clocking
      ~enable:engine_ready
      ~n:(2 * Int.ceil_log2 calcdist_pipeline_depth)
      read_out
  in
  let%hw reading_out = Utils.sr clocking ~set:read_out_delayed ~reset:gnd in
  (* Ignore outputs from before we started reading out (setting [invert]). *)
  let%hw getting_mins_out = wire 1 in
  let%hw.Engine.O.Of_signal o =
    Engine.hierarchical
      ~scope
      { clocking
      ; value =
          Engine.Accum_with_valid.Of_signal.mux2
            reading_out
            { value =
                { to_insert =
                    { a = ones index_width; b = ones index_width; dist = ones dist_width }
                ; invert = vdd
                }
            ; valid = vdd
            }
            { value = { to_insert = arbed_conn.value; invert = gnd }
            ; valid = arbed_conn.valid
            }
      ; steps_in = Engine.zero_steps_in
      ; dn_ready = dn_ready ||: ~:getting_mins_out
      }
  in
  getting_mins_out <-- o.result.value.invert;
  engine_ready <-- o.ready;
  let%hw smallest_rejected =
    Types.Clocking.reg_fb
      clocking
      ~clear_to:(ones dist_width)
      ~width:dist_width
      ~enable:o.result.valid
      ~f:(fun m ->
        mux2 (o.result.value.to_insert.dist <: m) o.result.value.to_insert.dist m)
  in
  List.iter2_exn early_ack connections ~f:(fun e c ->
    e <-- (c.valid &&: (c.value.dist >=: smallest_rejected)));
  ({ up_ready = List.map2_exn up_ready_post_early early_ack ~f:( ||: )
   ; min_conn =
       { value = o.result.value.to_insert; valid = o.result.valid &&: getting_mins_out }
   ; err =
       Utils.sr
         clocking
         ~reset:gnd
         ~set:
           (arbed_conn.valid
            &&: engine_ready
            &&: (arbed_conn.value.a ==: arbed_conn.value.b))
   }
   : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical create
;;
