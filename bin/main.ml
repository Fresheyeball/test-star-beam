(** FStarBeam CLI — thin wrapper around the library.
    Subcommands: compile, emit, check, build *)

open Cmdliner

(* ── Helpers ─────────────────────────────────────────────────── *)

let write_file path contents =
  try
    let oc = open_out path in
    Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
      output_string oc contents);
    Ok ()
  with
  | Sys_error msg -> Error (Printf.sprintf "Cannot write %s: %s" path msg)

(** Load an .ast or .ml file, translate to Core Erlang, and emit as text.
    Dispatches based on file extension: .ml uses OCaml parser, .ast uses Marshal. *)
let with_compiled input f =
  let loader = if Filename.check_suffix input ".ml"
    then Fstar_beam.Ingest.load_ml
    else Fstar_beam.Ingest.load_ast in
  match (try Ok (loader input) with e -> Error (Printexc.to_string e)) with
  | Error msg ->
    Printf.eprintf "Error loading %s: %s\n" input msg;
    `Error (false, "failed to load AST")
  | Ok m ->
    let cerl = Fstar_beam.Translate.translate_module m in
    let text = Fstar_beam.Emit.emit_module cerl in
    f text

(* ── Commands ────────────────────────────────────────────────── *)

let compile input output_path =
  with_compiled input (fun text ->
    let out = match output_path with
      | Some p -> p
      | None -> Filename.remove_extension input ^ ".core"
    in
    match write_file out text with
    | Ok () -> Printf.printf "Wrote %s\n" out; `Ok ()
    | Error msg -> Printf.eprintf "%s\n" msg; `Error (false, "write failed"))

let emit input =
  with_compiled input (fun text ->
    print_string text; `Ok ())

let check input =
  with_compiled input (fun text ->
    let tmp = Filename.temp_file "fstar_beam_" ".core" in
    match write_file tmp text with
    | Error msg -> Printf.eprintf "%s\n" msg; `Error (false, "write failed")
    | Ok () ->
      (* +no_ssa_opt: OTP 27 beam_ssa_type crashes on Core Erlang with empty
         parameter_info maps. Disabling SSA optimization works around this. *)
      let rc = Sys.command (Printf.sprintf "erlc +no_ssa_opt -o %s %s"
        (Filename.quote (Filename.dirname tmp)) (Filename.quote tmp)) in
      let beam = Filename.remove_extension tmp ^ ".beam" in
      Sys.remove tmp;
      (try Sys.remove beam with Sys_error _ -> ());
      if rc = 0 then begin
        Printf.printf "OK: %s compiles successfully\n" input; `Ok ()
      end else begin
        Printf.eprintf "FAIL: erlc rejected output for %s\n" input;
        `Error (false, "erlc compilation failed")
      end)

let build input output_dir =
  if not (Sys.file_exists input) then begin
    Printf.eprintf "File not found: %s\n" input;
    `Error (false, "file not found")
  end else begin
    let base = Filename.remove_extension (Filename.basename input) in
    let ml_file = Filename.concat output_dir (base ^ ".ml") in
    (try Unix.mkdir output_dir 0o755 with Unix.Unix_error _ -> ());
    let rc = Sys.command
      (Printf.sprintf "fstar.exe --codegen OCaml --odir %s %s"
         (Filename.quote output_dir) (Filename.quote input)) in
    if rc <> 0 then begin
      Printf.eprintf "F* extraction failed for %s\n" input;
      `Error (false, "fstar extraction failed")
    end else begin
      try
        let m = Fstar_beam.Ingest.load_ml ml_file in
        let cerl = Fstar_beam.Translate.translate_module m in
        let text = Fstar_beam.Emit.emit_module cerl in
        let mod_name = cerl.Fstar_beam.Core_erlang.mod_name in
        let core_file = Filename.concat output_dir (mod_name ^ ".core") in
        match write_file core_file text with
        | Error msg -> Printf.eprintf "%s\n" msg; `Error (false, "write failed")
        | Ok () ->
          let rc = Sys.command
            (Printf.sprintf "erlc +no_ssa_opt -o %s %s"
               (Filename.quote output_dir) (Filename.quote core_file)) in
          if rc = 0 then begin
            Printf.printf "Built %s.beam\n" mod_name; `Ok ()
          end else begin
            Printf.eprintf "erlc failed for %s\n" core_file;
            `Error (false, "erlc compilation failed")
          end
      with e ->
        Printf.eprintf "Translation failed for %s: %s\n" input (Printexc.to_string e);
        `Error (false, "translation failed")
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
