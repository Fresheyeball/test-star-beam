(** End-to-end golden tests for the full pipeline.
    Each test case has:
    - A .fst file in test/golden/ (F* source fixture — human-readable input)
    - A .core file in test/golden/ (golden Core Erlang — translator correctness)
    - A .expected file in test/golden/ (golden BEAM stdout — runtime correctness)

    The test translates the F* AST, compares against .core golden,
    then compiles and runs on BEAM and compares against .expected golden. *)

module CE = Fstar_beam.Core_erlang

let golden_dir = "golden"

let read_file path =
  let ic = open_in path in
  let n = in_channel_length ic in
  let s = Bytes.create n in
  really_input ic s 0 n;
  close_in ic;
  Bytes.to_string s

let erlc_available =
  lazy (Sys.command "erlc -version 2>/dev/null" = 0)

let run_on_beam core_text mod_name =
  let dir = Filename.get_temp_dir_name () in
  let core_path = Filename.concat dir (mod_name ^ ".core") in
  let beam_path = Filename.concat dir (mod_name ^ ".beam") in
  let oc = open_out core_path in
  output_string oc core_text;
  close_out oc;
  let rc = Sys.command (Printf.sprintf "erlc -o %s %s 2>/dev/null"
    (Filename.quote dir) (Filename.quote core_path)) in
  if rc <> 0 then begin
    Sys.remove core_path;
    failwith (Printf.sprintf "erlc rejected %s.core" mod_name)
  end;
  let out_path = Filename.temp_file "beam_out_" ".txt" in
  let _ = Sys.command (Printf.sprintf
    "erl -noshell -pa %s -eval \"%s:main(ok)\" -s init stop > %s 2>&1"
    (Filename.quote dir) mod_name (Filename.quote out_path)) in
  let result = read_file out_path in
  Sys.remove core_path;
  (try Sys.remove beam_path with Sys_error _ -> ());
  Sys.remove out_path;
  result

let golden_test name m () =
  let cerl = Fstar_beam.Translate.translate_module m in
  let actual_core = Fstar_extracted.Emit.emit_module cerl in
  let mod_name = cerl.CE.mod_name in
  (* 1. Golden .core comparison *)
  let golden_core = read_file (Filename.concat golden_dir (name ^ ".core")) in
  Alcotest.(check string) (name ^ " .core") golden_core actual_core;
  (* 2. BEAM execution *)
  if Lazy.force erlc_available then begin
    let actual_stdout = run_on_beam actual_core mod_name in
    let expected_stdout = read_file (Filename.concat golden_dir (name ^ ".expected")) in
    Alcotest.(check string) (name ^ " stdout") expected_stdout actual_stdout
  end

let () =
  Alcotest.run "beam"
    (List.map (fun (name, m) ->
       name, [Alcotest.test_case "golden + BEAM" `Quick (golden_test name m)]
     ) Beam_cases.all)
