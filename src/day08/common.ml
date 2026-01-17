include Core
include Hardcaml

let output_width = 32
let part1_circuit_count = 3
let coord_width = 20
let index_width = 12
let calcdist_memory_depth = 32
let calcdist_pipeline_depth = 32
let findmin_memory_depth = 8
let findmin_pipeline_depth = 128
let dist_width = (2 * coord_width) + 2

module Junction = struct
  type 'a t =
    { x : 'a [@bits coord_width]
    ; y : 'a [@bits coord_width]
    ; z : 'a [@bits coord_width]
    ; index : 'a [@bits index_width]
    ; parent : 'a [@bits index_width]
    (** Later-index parent in disjoint-set-like data structure. All ones if invalid, as
        this is the root of the set. *)
    }
  [@@deriving hardcaml]

  let to_dists { x; y; z; _ } = [ x; y; z ]
end

module Connection = struct
  type 'a t =
    { a : 'a [@bits index_width]
    ; b : 'a [@bits index_width]
    ; dist : 'a [@bits dist_width]
    }
  [@@deriving hardcaml]
end

module Junction_with_valid = With_valid.Wrap.Make (Junction)
module Connection_with_valid = With_valid.Wrap.Make (Connection)
