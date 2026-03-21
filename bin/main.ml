(** FStarBeam CLI — thin wrapper around the library.
    Subcommands: compile, emit, check, build *)

open Cmdliner

(* ── Helpers ─────────────────────────────────────────────────── *)

let read_file path =
  let ic = open_in path in
  let n = in_channel_length ic in
  let s = Bytes.create n in
  really_input ic s 0 n;
  close_in ic;
  Bytes.to_string s

let write_file path contents =
  let oc = open_out path in
  output_string oc contents;
  close_out oc

(* ── Commands ────────────────────────────────────────────────── *)

let compile input output_path =
  let m = Fstar_beam.Ingest.load_ast input in
  let cerl = Fstar_beam.Translate.translate_module m in
  let text = Fstar_beam.Emit.emit_module cerl in
  let out = match output_path with
    | Some p -> p
    | None -> Filename.remove_extension input ^ ".core"
  in
  write_file out text;
  Printf.printf "Wrote %s\n" out;
  `Ok ()

let emit input =
  let m = Fstar_beam.Ingest.load_ast input in
  let cerl = Fstar_beam.Translate.translate_module m in
  let text = Fstar_beam.Emit.emit_module cerl in
  print_string text;
  `Ok ()

let check input =
  let m = Fstar_beam.Ingest.load_ast input in
  let cerl = Fstar_beam.Translate.translate_module m in
  let text = Fstar_beam.Emit.emit_module cerl in
  let tmp = Filename.temp_file "fstar_beam_" ".core" in
  write_file tmp text;
  let rc = Sys.command (Printf.sprintf "erlc %s" (Filename.quote tmp)) in
  Sys.remove tmp;
  if rc = 0 then begin
    Printf.printf "OK: %s compiles successfully\n" input;
    `Ok ()
  end else begin
    Printf.eprintf "FAIL: erlc rejected output for %s\n" input;
    `Error (false, "erlc compilation failed")
  end

let build input output_dir =
  ignore (read_file input);
  let base = Filename.remove_extension (Filename.basename input) in
  let ast_file = Filename.concat output_dir (base ^ ".ast") in
  (* Step 1: extract F* to .ast *)
  let rc = Sys.command
    (Printf.sprintf "fstar.exe --codegen Extension --odir %s %s"
       (Filename.quote output_dir) (Filename.quote input)) in
  if rc <> 0 then begin
    Printf.eprintf "F* extraction failed for %s\n" input;
    `Error (false, "fstar extraction failed")
  end else begin
    (* Step 2-4: translate and emit *)
    let m = Fstar_beam.Ingest.load_ast ast_file in
    let cerl = Fstar_beam.Translate.translate_module m in
    let text = Fstar_beam.Emit.emit_module cerl in
    let core_file = Filename.concat output_dir (base ^ ".core") in
    write_file core_file text;
    (* Step 5: compile with erlc *)
    let rc = Sys.command
      (Printf.sprintf "erlc -o %s %s"
         (Filename.quote output_dir) (Filename.quote core_file)) in
    if rc = 0 then begin
      Printf.printf "Built %s.beam\n" base;
      `Ok ()
    end else begin
      Printf.eprintf "erlc failed for %s\n" core_file;
      `Error (false, "erlc compilation failed")
    end
  end

(* ── Cmdliner setup ──────────────────────────────────────────── *)

let input_arg =
  let doc = "Input file (.ast or .fst)" in
  Arg.(required & pos 0 (some file) None & info [] ~docv:"INPUT" ~doc)

let output_arg =
  let doc = "Output file path" in
  Arg.(value & opt (some string) None & info ["o"; "output"] ~docv:"OUTPUT" ~doc)

let output_dir_arg =
  let doc = "Output directory" in
  Arg.(value & opt string "_build" & info ["output-dir"] ~docv:"DIR" ~doc)

let compile_cmd =
  let doc = "Compile .ast to .core" in
  let info = Cmd.info "compile" ~doc in
  Cmd.v info Term.(ret (const compile $ input_arg $ output_arg))

let emit_cmd =
  let doc = "Emit .core to stdout" in
  let info = Cmd.info "emit" ~doc in
  Cmd.v info Term.(ret (const emit $ input_arg))

let check_cmd =
  let doc = "Translate and validate with erlc" in
  let info = Cmd.info "check" ~doc in
  Cmd.v info Term.(ret (const check $ input_arg))

let build_cmd =
  let doc = "Full pipeline: .fst → .ast → .core → .beam" in
  let info = Cmd.info "build" ~doc in
  Cmd.v info Term.(ret (const build $ input_arg $ output_dir_arg))

let main_cmd =
  let doc = "FStarBeam — F* to Core Erlang compiler for the BEAM VM" in
  let info = Cmd.info "fstar-beam" ~version:"0.1.0" ~doc in
  Cmd.group info [compile_cmd; emit_cmd; check_cmd; build_cmd]

let () = exit (Cmd.eval main_cmd)
