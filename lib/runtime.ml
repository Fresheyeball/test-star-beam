(** OCaml shim around [Fstar_extracted.Runtime].

    The F-star source exposes [builtin_map] as a plain association list
    (verifiable by F-star); this shim indexes it into [Map.Make]-backed
    [PathMap] once at module init so translator lookups are O(log n)
    instead of O(n). The shim also re-exports [is_list_nil], [is_list_cons],
    [is_option_none], [is_option_some], and [is_short_circuit_op]
    verbatim since they're already constant-time. *)

module R = Fstar_extracted.Runtime

(* Re-export the extracted record type directly. [arity] is [Prims.int]
   (Zarith [Z.t]) coming out of F-star; translator call sites use
   [Z.to_int] when they need a native [int]. *)
type builtin = R.builtin = {
  erl_mod : string;
  erl_fun : string;
  arity : Prims.int;
}

module PathMap = Map.Make(struct
  type t = string list * string
  let compare = compare
end)

let builtin_index : builtin PathMap.t =
  List.fold_left (fun m (k, v) -> PathMap.add k v m)
    PathMap.empty
    R.builtin_map

let lookup (path : string list * string) : builtin option =
  PathMap.find_opt path builtin_index

let is_list_nil = R.is_list_nil
let is_list_cons = R.is_list_cons
let is_option_none = R.is_option_none
let is_option_some = R.is_option_some
let is_short_circuit_op = R.is_short_circuit_op
