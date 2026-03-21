(** F* AST deserialization — the ONLY module that will depend on fstar.compiler.
    Currently a stub. When wired up, this reads .ast files produced by
    fstar.exe --codegen Extension and converts them to our Fstar_ast types.

    The real implementation will:
    1. FStarC_Util.load_value_from_file path
    2. Extract (deps, _bindings, body) tuple
    3. Translate FStarC_Extraction_ML_Syntax types → Fstar_ast types
    4. Return clean fstar_module *)

(** Load an F* .ast file and return our clean AST representation.
    TODO: Link against fstar.compiler and implement real deserialization. *)
let load_ast (_path : string) : Fstar_ast.fstar_module =
  failwith "ingest: not yet implemented — requires fstar.compiler linkage"

(** Placeholder: parse a module name from a .ast filename *)
let module_name_of_path path =
  let base = Filename.remove_extension (Filename.basename path) in
  String.split_on_char '.' base
