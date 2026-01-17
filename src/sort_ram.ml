open! Core
open Hardcaml
open Signal

module type Config = sig
  val data_width : int
  val addr_width : int
end

module Make (Config : Config) = struct
  module I = struct
    type 'a t =
      { clocking : 'a Types.Clocking.t
      ; read_data : 'a [@bits Config.data_width]
      ; max_addr : 'a [@bits Config.addr_width]
      ; start : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { write_addr : 'a [@bits Config.addr_width]
      ; write_data : 'a [@bits Config.data_width]
      ; write_enable : 'a
      ; read_addr : 'a [@bits Config.addr_width]
      ; sorted : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  (** Start a multi-cycle process on a given trigger, compiling a state machine based on
      which cycle of the process we are on. The cycle [trigger] is set, the first element
      of [procs] will run. Subsequent elements will be run on subsequent cycles. The
      [trigger] is ignored while subsequent cycles are running, so the process can only
      run every [List.length procs] cycles. *)
  let multi_cycle ?name clocking trigger procs =
    let open Always in
    assert (List.length procs > 1);
    (* Onehot representation of current cycle. *)
    let advance = wire 1 in
    let current = Utils.rotating_onehot ~clocking ~advance ~width:(List.length procs) in
    (* When on cycle 0, wait for trigger; otherwise always advance. *)
    Signal.assign advance (trigger ||: ~:current.:(0));
    (match name with
     | Some name -> ignore @@ (current -- name)
     | None -> ());
    List.mapi procs ~f:(fun i p ->
      let cond = if i = 0 then current.:(i) &: trigger else current.:(i) in
      when_ cond p)
    |> proc
  ;;

  let create scope ({ clocking; read_data; max_addr; start } : _ I.t) =
    let%hw_var sorting = Types.Clocking.Var.reg clocking ~width:1 in
    (* Loop through the array, holding the element at [held_addr = current_addr - 1], comparing against the newly read element from [current_addr], and swapping (writing to [current_addr - 1]) if they are out of order.  *)
    let%hw_var next_addr = Always.Variable.wire ~default:(zero Config.addr_width) () in
    let%hw current_addr = Types.Clocking.reg clocking next_addr.value in
    let%hw held_addr = Types.Clocking.reg clocking current_addr in
    let%hw_var held_data = Types.Clocking.Var.reg clocking ~width:Config.data_width in
    let%hw_var write_enable = Always.Variable.wire ~default:gnd () in
    let%hw_var write_data = Always.Variable.wire ~default:(zero Config.data_width) () in
    let%hw_var did_swap = Types.Clocking.Var.reg clocking ~width:1 in
    let%hw_var sorted = Types.Clocking.Var.reg clocking ~width:1 in
    Always.(
      compile
        [ if_
            sorting.value
            [ if_
                (held_data.value >: read_data)
                [ (* Write [read_data] to [held_addr] and continue holding the same thing (now at [current_addr], which is the next [held_addr]. *)
                  write_data <-- read_data
                ; write_enable <-- vdd
                ; did_swap <-- vdd
                ]
                [ (* Write [held_data] to [held_addr] (which may be different from where it was originally read) and start holding the new value. *)
                  write_data <-- held_data.value
                ; write_enable <-- vdd
                ; held_data <-- read_data
                ]
            ; next_addr <-- current_addr +:. 1
              (* At [current_addr = max_addr], the above will set [held_addr = max_addr - 1]
                    to the correct value and set [held_data] to the value that should go at [max_addr]. So, once we're reading past the end, we need to write to the final max addr, then either loop back to the start or be done sorting. *)
            ; when_
                (current_addr >: max_addr)
                [ write_data <-- held_data.value
                ; write_enable <-- vdd
                ; when_ ~:(did_swap.value) [ sorting <-- gnd; sorted <-- vdd ]
                ]
              (* If we're done with this loop but did a swap, go back to the start in 2 cycles. Has to go outside the above condition so [multi_cycle] can run on both cycles. *)
            ; multi_cycle
                clocking
                (current_addr >: max_addr &&: did_swap.value)
                [ [ next_addr <--. 0 ]
                ; [ held_data <-- read_data
                  ; next_addr <--. 1
                  ; did_swap <-- gnd
                    (* Squash any write from the earlier logic (on this cycle, [held_addr] is [max_addr + 1]) *)
                  ; write_enable <-- gnd
                  ]
                ]
            ]
            [ multi_cycle
                clocking
                start
                [ [ (* Read address 0. *) next_addr <--. 0; sorted <-- gnd ]
                ; [ (* Hold address 0 (now [current_addr], next cycle [held_addr]) and read address 1 to start sort. *)
                    held_data <-- read_data
                  ; next_addr <--. 1
                  ; did_swap <-- gnd
                  ; sorting <-- vdd
                  ]
                ]
            ]
        ]);
    ({ write_addr = held_addr
     ; write_data = write_data.value
     ; write_enable = write_enable.value
     ; read_addr = next_addr.value
     ; sorted = sorted.value
     }
     : _ O.t)
  ;;

  let hierarchical =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~name:"sort_ram" create
  ;;
end
