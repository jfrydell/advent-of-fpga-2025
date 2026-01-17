(lang dune 3.20)

(name advent-of-fpga-2025)

(generate_opam_files true)

(source
 (github jfrydell/advent-of-fpga-2025))

(authors "Fletch Rydell <jfrydell@gmail.com>")

(license LICENSE)

(package
 (name advent-of-fpga-2025)
 (synopsis "Advent of FPGA 2025")
 (description "Solutions to a few problems of advent of code 2025")
 (depends ocaml core core_unix hardcaml hardcaml_circuits hardcaml_waveterm))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
