open! Core
open! Hardcaml
open! Hardcaml_waveterm

module Bench (Uut : Advent_of_fpga_2025.Design.S) = struct
  module Sim = Cyclesim.With_interface (Uut.I) (Uut.O)

  let create waves =
    let scope =
      Scope.create ~flatten_design:true ~auto_label_hierarchical_ports:true ()
    in
    let sim = Sim.create ~config:Cyclesim.Config.trace_all (Uut.hierarchical ~scope) in
    match waves with
    | None -> sim, None
    | Some v ->
      let waves, sim = Waveform.create sim in
      sim, Some (v, waves)
  ;;

  let run (s : Sim.t) input =
    let i = Cyclesim.inputs s in
    let o () = Cyclesim.outputs s |> Uut.O.map ~f:(fun b -> Bits.to_int_trunc !b) in
    let input_cycles = ref 0 in
    let wait_cycles = ref 0 in
    let rec wait_until ~f n =
      if f (o ())
      then ()
      else if n = 0
      then failwith "TIMEOUT"
      else (
        Cyclesim.cycle s;
        Int.incr wait_cycles;
        wait_until ~f (n - 1))
    in
    i.clocking.clear := Bits.vdd;
    Cyclesim.cycle s;
    i.clocking.clear := Bits.gnd;
    String.to_list input
    |> List.iter ~f:(fun byte ->
      i.byte := Char.to_int byte |> Bits.of_int_trunc ~width:8;
      i.byte_valid := Bits.vdd;
      wait_until ~f:(fun o -> o.ready > 0) 5000;
      Cyclesim.cycle s;
      Int.incr input_cycles);
    i.byte_valid := Bits.gnd;
    wait_until ~f:(fun o -> o.result_valid > 0) 100000;
    assert ((o ()).error = 0);
    (o ()).part1, (o ()).part2, !input_cycles + !wait_cycles, !wait_cycles
  ;;
end

(** Read input from file and null-terminate. *)
let get_input path =
  let data = In_channel.read_all path in
  data ^ String.of_char (Char.of_int_exn 0)
;;

let days =
  let open Advent_of_fpga_2025 in
  [ (module Day01 : Design.S)
  ; (module Day02 : Design.S)
  ; (module Day03 : Design.S)
  ; (module Day04 : Design.S)
  ; (module Day05 : Design.S)
  ; (module Day06 : Design.S)
  ; (module Day07 : Design.S)
  ; (module Day08 : Design.S)
  ; (module Day09 : Design.S)
  ]
;;

let command =
  Command.basic
    ~summary:"simulate an advent of FPGA design on an input file"
    (let%map_open.Command day = anon ("DAY" %: int)
     and input_file = anon ("INPUT_FILE" %: string)
     and waves_file = flag "waves" ~doc:"Output waves path" (optional string) in
     fun () ->
       let design = List.nth_exn days (day - 1) in
       let module Design = (val design) in
       let module Bench = Bench (Design) in
       let sim, waves = Bench.create waves_file in
       let input = get_input input_file in
       let part1, part2, cycles, wait_cycles = Bench.run sim input in
       (match waves with
        | Some (waves_file, waves) -> Waveform.Serialize.marshall waves waves_file
        | None -> ());
       print_endline [%string "Part 1: %{part1#Int}"];
       print_endline [%string "Part 2: %{part2#Int}"];
       print_endline [%string "Input size: %{String.length input#Int}"];
       print_endline [%string "Cycles: %{cycles#Int}"];
       print_endline [%string "Cycles not including input bytes: %{wait_cycles#Int}"])
;;

Command_unix.run command
