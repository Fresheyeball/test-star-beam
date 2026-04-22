(** Re-export of the F*-extracted [CoreErlang] module.

    One adaptation: F*'s [int] extracts to Zarith's [Z.t], so [fname.fn_arity]
    is a [Z.t] in the extracted OCaml. Hand-written callers throughout
    [lib/] and tests use native [int]. The [fname] helper here accepts
    native [int] and performs the one required [Z.of_int]; [fn_arity]
    as a field still carries [Z.t], so pattern-matching or field access
    on the extracted type requires [Z.to_int] at the boundary (see the
    emitter and tests). *)

include Fstar_extracted.CoreErlang

(** Construct an [fname] from a native OCaml [int] arity. *)
let make_fname ~name ~arity : fname =
  { fn_name = name; fn_arity = Z.of_int arity }

(** Extract [fn_arity] as a native OCaml [int]. *)
let fname_arity (f : fname) : int = Z.to_int f.fn_arity

(** Build a [Z.t] from a native [int] for use in record literals where
    the field expects the extracted [Prims.int] shape. *)
let zint = Z.of_int
