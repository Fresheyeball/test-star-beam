(** Re-export of the F*-extracted [FstarAst] module so existing callers
    ([lib/ingest.ml], [lib/translate.ml], tests) continue to reference
    [Fstar_ast.X] without qualifying through [Fstar_extracted].

    One deliberate adaptation: F*'s [Prims.nat] extracts to Zarith's
    [Z.t] (arbitrary-precision integer). Our OCaml callers use native
    [int] everywhere arities show up — arity is bounded by the module's
    function count, so [Z.t] is overkill and just introduces [Z.to_int]
    churn at every call site. The [arity_of_ty] wrapper here converts
    once at the boundary. *)

include Fstar_extracted.FstarAst

let arity_of_ty (t : ty) : int = Z.to_int (Fstar_extracted.FstarAst.arity_of_ty t)
