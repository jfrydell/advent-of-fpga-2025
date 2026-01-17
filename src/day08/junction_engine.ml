(** Store junctions, supporting 3 operations:
    - Add a junction, first iterating over previously-added junctions and outputting
      distances.
    - Join two junctions into the same circuit.
    - Calculate the largest 3 circuits.

    Circuits are tracked by each junction pointing to a parent, forming a tree (with edges
    pointing from leaves to roots) of junctions in each circuit. To join two junctions, we
    merge the chains of nodes starting at each as we iterate through.

    The junction index of all ones is reserved to represent the root node, or an invalid
    connection. *)

open Common
open Signal

module Computation = struct
  module Element = Junction

  module Opcode = struct
    module Cases = struct
      type t =
        | Add_junction
        | Join_conn
        | Push_counts
        (** Add the value of [x] for index [push_from_index] to the parent
            [push_to_index]'s. This value serves as a count of the number of junctions in
            a node's circuit, set to 1 during [Join_conn]. *)
      [@@deriving sexp, enumerate, compare ~localize]
    end

    include Enum.Make_one_hot (Cases)
  end

  module Accum = struct
    type 'a t =
      { op : 'a Opcode.t
      ; junction : 'a Junction.t
      ; connection : 'a Connection.t
      ; push_count : 'a [@bits coord_width]
      ; push_from_index : 'a [@bits index_width]
      ; push_to_index : 'a [@bits index_width]
      (** Should start as ones so we hit [push_from_index] first. *)
      }
    [@@deriving hardcaml]
  end

  module Step_in = (val Types.scalar ~name:"ready" 1)
  module Step_out = Connection_with_valid
  module Accum_with_valid = With_valid.Wrap.Make (Accum)
  module Element_with_valid = With_valid.Wrap.Make (Element)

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

  let create
    scope
    ({ acc =
         { value =
             { junction; connection; op; push_count; push_from_index; push_to_index }
         ; valid = acc_valid
         }
     ; element
     ; ready
     ; step_in
     } :
      _ I.t)
    =
    (* Calculate distances as we add junction. *)
    let%hw_list diffs =
      Element.map2 junction element.value ~f:Signed.( -: )
      |> Element.to_dists
      |> List.map ~f:(fun d -> mux2 (msb d) (negate d) d)
    in
    let%hw dist =
      List.map diffs ~f:(fun d -> d *: d |> uresize ~width:dist_width) |> reduce ~f:( +: )
    in
    (* When we see one of the connection we are joining, connect it to the earliest (based on index)
       of its parent and the other index, and update [connection] to the parent so we connect that correctly. *)
    let%hw match_a =
      connection.a
      ==: element.value.index
      &&: Opcode.Of_signal.is op Join_conn
      &&: (connection.a <>: connection.b)
    in
    let%hw match_b =
      connection.b
      ==: element.value.index
      &&: Opcode.Of_signal.is op Join_conn
      &&: (connection.a <>: connection.b)
    in
    let%hw overwrite_a = match_a &&: (connection.b <: element.value.parent) in
    let%hw overwrite_b = match_b &&: (connection.a <: element.value.parent) in
    let%hw new_parent =
      mux2 overwrite_a connection.b
      @@ mux2 overwrite_b connection.a
      @@ element.value.parent
    in
    (* When op is [Push_counts], update [push_count] when we see [from] and
       deposit it when we see [to]. Reset count stored in junction x to 1 when
       joining connections (to prep for pushing) and to 0 once we've pushed it
       forward. *)
    let%hw match_push_from =
      push_from_index ==: element.value.index &&: Opcode.Of_signal.is op Push_counts
    in
    let%hw match_push_to =
      push_to_index ==: element.value.index &&: Opcode.Of_signal.is op Push_counts
    in
    let%hw new_push_count =
      mux2 match_push_from element.value.x push_count |> Utils.zero_if match_push_to
    in
    let%hw overwrite_x =
      element.value.x +: Utils.zero_unless match_push_to push_count
      |> Utils.zero_if match_push_from
      |> mux2 (Opcode.Of_signal.is op Join_conn) (one coord_width)
    in
    ({ new_acc =
         { junction
         ; connection =
             { a = mux2 match_a element.value.parent connection.a
             ; b = mux2 match_b element.value.parent connection.b
             ; dist = connection.dist
             }
         ; op
         ; push_count = new_push_count
         ; push_to_index =
             mux2
               (push_from_index ==: element.value.index)
               element.value.parent
               push_to_index
         ; push_from_index
         }
     ; overwrite_element =
         { value = { element.value with parent = new_parent; x = overwrite_x }
         ; valid = Opcode.Of_signal.(is op Join_conn ||: is op Push_counts)
         }
     ; add_element =
         { value = junction; valid = acc_valid &&: Opcode.Of_signal.is op Add_junction }
     ; step_out =
         { value = { dist; a = junction.index; b = element.value.index }
         ; valid =
             acc_valid &&: element.valid &&: Opcode.Of_signal.is op Add_junction &&: ready
         }
     ; done_ = element.valid &&: acc_valid &&: step_in
     }
     : _ O.t)
  ;;
end

module Engine = Fold_engine.Make (struct
    module Computation = Computation

    let memory_depth = calcdist_memory_depth
    let pipeline_depth = calcdist_pipeline_depth
  end)

module I = struct
  type 'a t =
    { clocking : 'a Types.Clocking.t
    ; new_junction : 'a Junction_with_valid.t
    ; join_connection : 'a Connection_with_valid.t
    ; get_result : 'a
    ; dist_ready : 'a list [@length calcdist_pipeline_depth]
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { dists : 'a Connection_with_valid.t list [@length calcdist_pipeline_depth]
    ; max_circuits : 'a list [@bits output_width] [@length part1_circuit_count]
    ; ready : 'a
    ; active : 'a
    ; done_ : 'a
    ; circuit_size : 'a With_valid.t [@bits coord_width] (** For debugging *)
    ; join_count : 'a [@bits index_width] (** For debugging *)
    ; err : 'a
    }
  [@@deriving hardcaml]
end

let create
  scope
  ({ clocking; new_junction; join_connection; get_result; dist_ready } : _ I.t)
  =
  let%hw input_done = Utils.sr clocking ~set:join_connection.valid ~reset:gnd in
  let%hw joining_done = Utils.sr ~style:`Mealy clocking ~set:get_result ~reset:gnd in
  let%hw ready = wire 1 in
  let%hw done_pushing = wire 1 in
  let%hw junction_count =
    Utils.accumulator ~clocking ~enable:(new_junction.valid &&: ready) (one index_width)
  in
  let%hw push_index =
    Utils.accumulator
      ~clocking
      ~enable:(joining_done &&: ready &&: ~:done_pushing)
      (one index_width)
  in
  done_pushing <-- (push_index ==: junction_count);
  let%hw.Engine.O.Of_signal o =
    Engine.hierarchical
      ~scope
      { clocking
      ; value =
          { value =
              { op =
                  Computation.Opcode.Of_signal.(
                    mux2 joining_done (of_enum Push_counts)
                    @@ mux2 input_done (of_enum Join_conn) (of_enum Add_junction))
              ; junction = new_junction.value
              ; connection =
                  Connection.Of_signal.mux2
                    (input_done &&: ~:joining_done)
                    join_connection.value
                    Connection.(map port_widths ~f:ones)
              ; push_count = zero coord_width
              ; push_from_index = mux2 joining_done push_index (ones index_width)
              ; push_to_index = ones index_width
              }
          ; valid =
              new_junction.valid
              ||: (join_connection.valid &&: ~:joining_done)
              ||: (joining_done &&: ~:done_pushing)
          }
      ; dn_ready = vdd
      ; steps_in = dist_ready
      }
  in
  ready <-- o.ready;
  let rec get_max n (v : _ With_valid.t) =
    if n = 0
    then []
    else (
      let current =
        Types.Clocking.reg_fb
          clocking
          ~enable:v.valid
          ~width:(width v.value)
          ~f:(fun current -> mux2 (v.value >: current) v.value current)
      in
      current
      :: get_max (n - 1) { v with value = mux2 (v.value >: current) current v.value })
  in
  let%hw.With_valid.Of_signal circuit_size =
    { value = o.result.value.push_count
    ; valid =
        o.result.valid &&: Computation.Opcode.Of_signal.is o.result.value.op Push_counts
    }
  in
  ({ dists = o.steps_out
   ; max_circuits = get_max part1_circuit_count circuit_size
   ; ready
   ; active = o.in_flight <>:. 0
   ; done_ = done_pushing &&: (o.in_flight ==:. 0)
   ; circuit_size
   ; join_count =
       Utils.accumulator
         ~clocking
         ~enable:(join_connection.valid &&: ready &&: ~:joining_done)
         (one index_width)
   ; err =
       Utils.sr
         clocking
         ~reset:gnd
         ~set:
           (circuit_size.valid
            &&: circuit_size.value
            >:. 0
            &&: (o.result.value.push_to_index <>: ones index_width))
   }
   : _ O.t)
;;

let hierarchical =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical create
;;
