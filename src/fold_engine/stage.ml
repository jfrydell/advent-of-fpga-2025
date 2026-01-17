open! Core
open! Hardcaml
open Signal

module Make (C : Config.S) = struct
  include Config.Include (C)

  module I = struct
    type 'a t =
      { clocking : 'a Types.Clocking.t
      ; step_in : 'a Step_in.t
      ; up_acc : 'a Accum.t
      ; up_valid : 'a
      ; dn_ready : 'a (** Ready to move on once [stage_done]. *)
      ; up_already_added : 'a
      (** Don't add an element because we've already added it in a previous stage. *)
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { step_out : 'a Step_out.t
      ; dn_acc : 'a Accum.t
      ; dn_already_added : 'a
      (** The result of folding the input [acc] over the list stored in this stage's
          memory. *)
      ; dn_valid : 'a
      ; up_ready : 'a
      (** Note that this combinationally depends on [dn_ready], so skid buffers between
          stages may be helpful for timing. *)
      }
    [@@deriving hardcaml]
  end

  (* We'll break [dn_ready] chain (and avoid combinational loop on last element) with skid buffer on output. *)
  module Dn_outs = struct
    type 'a t =
      { acc : 'a Accum.t
      ; already_added : 'a
      }
    [@@deriving hardcaml]
  end

  module Skid_buffer = Hardcaml_circuits.Datapath_register.Make (Dn_outs)

  let create
    scope
    ({ clocking
     ; step_in
     ; up_acc
     ; up_valid
     ; dn_ready = unbuffered_dn_ready
     ; up_already_added
     } :
      _ I.t)
    =
    let%hw dn_ready = wire 1 in
    (* Store list, moving through it as we process a value (reading ahead and writing behind). *)
    let%hw addr = wire mem_addr_bits in
    let%hw_var next_addr = Always.Variable.wire ~default:addr () in
    addr <-- Types.Clocking.reg clocking next_addr.value;
    let%hw.Element_with_valid.Of_signal element = Element_with_valid.Of_signal.wires () in
    (* Read element is valid if it's within the range of addresses to which we've written. *)
    let%hw_var valid_entries =
      Types.Clocking.Var.reg clocking ~width:(mem_addr_bits + 1)
    in
    element.valid <-- (ue addr <: valid_entries.value);
    (* Hold current accumulator (prior to folding over [current_element]) in
         register, with valid bit 0 only when we've sent a value to the next stage
         (and thus [addr] is at start) but haven't yet gotten a [up_acc]. *)
    let%hw.Accum_with_valid.Of_always acc =
      Accum_with_valid.Of_always.reg (Types.Clocking.to_spec clocking)
    in
    (* If we're not on the last element, we're always ready for the current computation to complete. Otherwise,
         we're not ready until [dn_ready]. *)
    let%hw last_element = addr ==:. memory_depth - 1 in
    let%hw comp_ready = ~:last_element ||: dn_ready in
    let%hw.Computation.O.Of_signal comp_out =
      Computation.create
        (Scope.sub_scope scope "computation")
        { acc = Accum_with_valid.Of_always.value acc
        ; element
        ; step_in
        ; ready = comp_ready
        }
    in
    (* A computation can move on whenever we don't have an element for it, so it can get to the next stage. *)
    let%hw comp_done = acc.valid.value &&: (comp_out.done_ ||: ~:(element.valid)) in
    let%hw dn_valid = comp_done &&: last_element in
    (* Along with a valid [acc], track whether we've already appended an element to avoid doing it twice. *)
    let%hw_var adding_new = Always.Variable.wire ~default:gnd () in
    let%hw_var already_added = Types.Clocking.Var.reg clocking ~width:1 in
    (* Load new accumulator from upstream stage if possible. *)
    let%hw_var up_ready = Always.Variable.wire ~default:gnd () in
    let ready_for_up =
      Always.(
        proc
          [ up_ready <-- vdd
          ; when_
              up_valid
              [ Accum.Of_always.assign acc.value up_acc
              ; acc.valid <-- vdd
              ; already_added <-- up_already_added
              ]
          ])
    in
    (* Write to memory to either add a new element or overwrite an existing one. *)
    let%hw.Element_with_valid.Of_always write = Element_with_valid.Of_always.wire zero in
    Always.(
      compile
        [ (* By default, acc just gets new value from ongoing computation, regardless of whether computation is complete. *)
          Accum.Of_always.assign acc.value comp_out.new_acc
        ; (* However, if not currently valid, get new one. *)
          when_ ~:(acc.valid.value) [ ready_for_up ]
        ; (* Other than [acc], nothing changes except when computation successfully completes. *)
          when_
            (comp_done &&: comp_ready)
            [ (* If we're at a valid element, we may overwrite. If not, we may append. *)
              if_
                element.valid
                [ Element_with_valid.Of_always.assign write comp_out.overwrite_element ]
                [ Element_with_valid.Of_always.assign write comp_out.add_element
                ; when_
                    (~:(already_added.value) &&: comp_out.add_element.valid)
                    [ valid_entries <-- valid_entries.value +:. 1
                    ; adding_new <-- comp_out.add_element.valid
                    ; already_added <-- (already_added.value ||: adding_new.value)
                    ]
                ]
            ; (* If at end, start over with new acc from upstream. Otherwise, just go on to next element. *)
              if_
                last_element
                [ acc.valid <-- gnd; next_addr <--. 0; ready_for_up ]
                [ next_addr <-- addr +:. 1 ]
            ]
        ]);
    let ram =
      Ram.create
        ~collision_mode:Write_before_read
        ~size:memory_depth
        ~write_ports:
          [| { write_clock = clocking.clock
             ; write_enable = write.valid.value
             ; write_data = Element.(Of_signal.pack @@ Of_always.value write.value)
             ; write_address = addr
             }
          |]
        ~read_ports:
          [| { read_clock = clocking.clock
             ; read_enable = vdd
             ; read_address = next_addr.value
             }
          |]
        ()
    in
    Element.Of_signal.(assign element.value @@ unpack ram.(0));
    (* Add skid buffer to break dependences in [dn_ready]. *)
    let output_reg =
      Skid_buffer.create
        scope
        { clock = clocking.clock
        ; clear = clocking.clear
        ; i =
            { data =
                { acc = comp_out.new_acc
                ; already_added = already_added.value ||: adding_new.value
                }
            ; valid = dn_valid
            ; ready = unbuffered_dn_ready
            }
        }
    in
    dn_ready <-- output_reg.ready;
    ({ step_out = comp_out.step_out
     ; dn_acc = output_reg.data.acc
     ; dn_already_added = output_reg.data.already_added
     ; dn_valid = output_reg.valid
     ; up_ready = up_ready.value
     }
     : _ O.t)
  ;;

  let hierarchical ?instance =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~name:"stage" ?instance create
  ;;
end
