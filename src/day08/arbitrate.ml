open Common
open Signal

(** Arbitrate between multiple connections to feed one at a time into the min finder. *)
let rec arbitrate_connections
  ~clocking
  ~(ins : _ With_valid.t2 list)
  ~up_ready_wires
  ~dn_ready
  =
  let module Register = Hardcaml_circuits.Datapath_register.Make (Connection) in
  let ins, up_ready_wires =
    List.map2_exn ins up_ready_wires ~f:(fun { value = data; valid } up_ready ->
      let new_ready = wire 1 in
      let outs =
        Register.create_io
          (Types.Clocking.to_spec clocking)
          { data; valid; ready = new_ready }
      in
      up_ready <-- outs.ready;
      { With_valid.value = outs.data; valid = outs.valid }, new_ready)
    |> List.unzip
  in
  if List.length ins <= 1
  then (
    assign (List.hd_exn up_ready_wires) dn_ready;
    List.hd_exn ins)
  else (
    let n = List.length ins in
    let fst_ins, snd_ins = List.split_n ins (n / 2)
    and fst_ready, snd_ready = List.split_n up_ready_wires (n / 2) in
    let accept_fst = wire 1
    and accept_snd = wire 1 in
    let fst_out =
      arbitrate_connections
        ~clocking
        ~ins:fst_ins
        ~up_ready_wires:fst_ready
        ~dn_ready:accept_fst
    in
    let snd_out =
      arbitrate_connections
        ~clocking
        ~ins:snd_ins
        ~up_ready_wires:snd_ready
        ~dn_ready:accept_snd
    in
    let priority =
      Types.Clocking.reg_fb clocking ~enable:dn_ready ~width:1 ~f:(fun b -> ~:b)
    in
    accept_fst <-- (dn_ready &&: (fst_out.valid &&: (priority ||: ~:(snd_out.valid))));
    accept_snd <-- (dn_ready &&: (snd_out.valid &&: (~:priority ||: ~:(fst_out.valid))));
    (* TODO: value incorrect until [dn_ready] (works but not AXI-compliant) *)
    { value = Connection.Of_signal.mux2 accept_fst fst_out.value snd_out.value
    ; valid = fst_out.valid ||: snd_out.valid
    })
;;
