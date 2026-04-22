(** Re-export of the F-star-extracted [Translate] module.

    The F-star source is canonical. This shim adapts the Z.t arities that
    the extractor produces so that hand-written callers (tests, bin/main)
    can continue to work with native OCaml [int] where convenient, and
    otherwise re-exports the types, exception, and module-level API. *)

include Fstar_extracted.Translate
