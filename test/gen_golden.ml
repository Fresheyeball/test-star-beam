(** Generate golden .core files for all BEAM test cases.
    Run: dune exec test/gen_golden.exe *)

let () =
  List.iter (fun (name, m) ->
    let cerl = Fstar_beam.Translate.translate_module m in
    let text = Fstar_extracted.Emit.emit_module cerl in
    let path = Filename.concat "test/golden" (name ^ ".core") in
    let oc = open_out path in
    output_string oc text;
    close_out oc;
    Printf.printf "Generated %s\n" path
  ) Beam_cases.all
