open! Core
open! Hardcaml
open Signal

module Make (C : Config.S) = struct
  include Config.Include (C)
  module Stage = Stage.Make (C)

  module I = struct
    type 'a t =
      { clocking : 'a Types.Clocking.t
      ; value : 'a Accum_with_valid.t
      ; steps_in : 'a Step_in.t list [@length pipeline_depth]
      ; dn_ready : 'a
      }
    [@@deriving hardcaml]
  end

  (** Utility for computations which don't use [steps_in]. *)
  let zero_steps_in = List.init pipeline_depth ~f:(fun _ -> Step_in.Of_signal.zero ())

  let stage_count_width = num_bits_to_represent pipeline_depth

  module O = struct
    type 'a t =
      { result : 'a Accum_with_valid.t
      ; ready : 'a
      ; steps_out : 'a Step_out.t list [@length pipeline_depth]
      ; in_flight : 'a [@bits stage_count_width]
      }
    [@@deriving hardcaml]
  end

  let create scope ({ clocking; value = { value; valid }; steps_in; dn_ready } : _ I.t) =
    (* Instantiate stages feeding into one another. *)
    let rec build steps_and_readys ins =
      match steps_and_readys with
      | [] -> []
      | (step_in, dn_ready) :: readys ->
        let n = pipeline_depth - List.length readys in
        let stage =
          Stage.hierarchical
            ~instance:[%string "stage_%{n#Int}"]
            ~scope
            { ins with step_in; dn_ready }
        in
        stage
        :: build
             readys
             { clocking = ins.clocking
             ; step_in
             ; up_acc = stage.dn_acc
             ; up_valid = stage.dn_valid
             ; up_already_added = stage.dn_already_added
             ; dn_ready = gnd
             }
    in
    let steps_and_readys = List.map steps_in ~f:(fun step_in -> step_in, wire 1) in
    let stages =
      build
        steps_and_readys
        { clocking
        ; step_in = List.hd_exn steps_in
        ; up_acc = value
        ; up_valid = valid
        ; up_already_added = gnd
        ; dn_ready = gnd
        }
    in
    List.iter2_exn
      (List.map steps_and_readys ~f:snd)
      (List.map (List.tl_exn stages) ~f:(fun stage -> stage.up_ready) @ [ dn_ready ])
      ~f:( <-- );
    let first = List.hd_exn stages in
    let last = List.last_exn stages in
    let%hw in_flight =
      Types.Clocking.reg_fb clocking ~width:stage_count_width ~f:(fun c ->
        c
        +: uresize ~width:stage_count_width (first.up_ready &&: valid)
        +: sresize ~width:stage_count_width last.dn_valid)
    in
    ({ result =
         { value = (List.last_exn stages).dn_acc
         ; valid = (List.last_exn stages).dn_valid
         }
     ; ready = (List.hd_exn stages).up_ready
     ; in_flight
     ; steps_out = List.map stages ~f:(fun s -> s.step_out)
     }
     : _ O.t)
  ;;

  let hierarchical ?instance =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ?instance ~name:"fold_engine" create
  ;;
end
