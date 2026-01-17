open Common
open Signal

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

let create ?(part1_join_count = 1000) scope ({ clocking; byte; byte_valid } : _ I.t) =
  (* Parse input. *)
  let%hw ready = wire 1 in
  let%hw accept_byte = byte_valid &&: ready in
  let%hw z =
    Types.Clocking.reg_fb clocking ~width:coord_width ~enable:accept_byte ~f:(fun prev ->
      Utils.zero_unless
        (Utils.byte_is_digit byte)
        (Utils.times_10_trunc prev
         +: uresize ~width:coord_width (Utils.byte_to_digit byte)))
  in
  let%hw comma = byte ==:. Char.to_int ',' &&: accept_byte in
  let%hw y = Types.Clocking.reg clocking ~enable:comma z in
  let%hw x = Types.Clocking.reg clocking ~enable:comma y in
  let%hw newline = byte ==:. Char.to_int '\n' &&: accept_byte in
  let%hw saw_comma = Utils.sr clocking ~set:comma ~reset:newline in
  let%hw index = Utils.accumulator ~clocking ~enable:newline (one index_width) in
  let%hw.Junction.Of_signal new_point = { x; y; z; index; parent = ones index_width } in
  let%hw seen_end = Utils.sr clocking ~set:(accept_byte &&: byte ==:. 0) ~reset:gnd in
  (* Once we find mins, we'll join them in [junction_engine]. *)
  let%hw_list dist_ready = List.init calcdist_pipeline_depth ~f:(fun _ -> wire 1) in
  let%hw found_enough_mins = wire 1 in
  let%hw.Connection_with_valid.Of_signal join_connection =
    Connection_with_valid.Of_signal.wires ()
  in
  let%hw.Junction_engine.O.Of_signal junction_engine =
    Junction_engine.hierarchical
      ~scope
      { clocking
      ; new_junction = { value = new_point; valid = saw_comma &&: newline }
      ; join_connection
      ; get_result = found_enough_mins
      ; dist_ready
      }
  in
  let%hw.Find_min_engine.O.Of_signal find_min_engine =
    Find_min_engine.hierarchical
      ~scope
      { clocking
      ; connections = junction_engine.dists
      ; dn_ready = junction_engine.ready
      ; read_out = seen_end &&: ~:(junction_engine.active)
      }
  in
  Connection_with_valid.Of_signal.assign join_connection find_min_engine.min_conn;
  List.iter2_exn dist_ready find_min_engine.up_ready ~f:( <-- );
  (* TODO: can be ready even when engine not, either because input is not newline or with fifo separating the two *)
  ready <-- junction_engine.ready;
  (* Join 1000 (part1_join_count) min distances. *)
  let%hw mins_connected =
    Utils.accumulator
      ~clocking
      ~enable:(junction_engine.ready &&: join_connection.valid &&: ~:found_enough_mins)
      (one index_width)
  in
  found_enough_mins <-- (mins_connected ==:. part1_join_count);
  ({ part1 = reduce junction_engine.max_circuits ~f:( *: ) |> uresize ~width:output_width
   ; part2 = zero output_width
   ; result_valid = junction_engine.done_
   ; error = junction_engine.err ||: find_min_engine.err
   ; ready
   }
   : _ O.t)
;;

let hierarchical_configurable ?part1_join_count =
  let module H = Hierarchy.In_scope (I) (O) in
  H.hierarchical (create ?part1_join_count)
;;

let hierarchical = hierarchical_configurable ?part1_join_count:None
