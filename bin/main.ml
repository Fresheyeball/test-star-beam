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
  | exn -> Error (Printf.sprintf "Cannot write %s: %s" path (Printexc.to_string exn))

(* ── Commands ────────────────────────────────────────────────── *)

let compile input output_path =
  match (try Ok (Fstar_beam.Ingest.load_ast input) with e -> Error (Printexc.to_string e)) with
  | Error msg ->
    Printf.eprintf "Error loading %s: %s\n" input msg;
    `Error (false, "failed to load AST")
  | Ok m ->
    let cerl = Fstar_beam.Translate.translate_module m in
    let text = Fstar_beam.Emit.emit_module cerl in
    let out = match output_path with
      | Some p -> p
      | None -> Filename.remove_extension input ^ ".core"
    in
    begin match write_file out text with
    | Ok () -> Printf.printf "Wrote %s\n" out; `Ok ()
    | Error msg -> Printf.eprintf "%s\n" msg; `Error (false, "write failed")
    end

let emit input =
  match (try Ok (Fstar_beam.Ingest.load_ast input) with e -> Error (Printexc.to_string e)) with
  | Error msg ->
    Printf.eprintf "Error loading %s: %s\n" input msg;
    `Error (false, "failed to load AST")
  | Ok m ->
    let cerl = Fstar_beam.Translate.translate_module m in
    let text = Fstar_beam.Emit.emit_module cerl in
    print_string text;
    `Ok ()

let check input =
  match (try Ok (Fstar_beam.Ingest.load_ast input) with e -> Error (Printexc.to_string e)) with
  | Error msg ->
    Printf.eprintf "Error loading %s: %s\n" input msg;
    `Error (false, "failed to load AST")
  | Ok m ->
    let cerl = Fstar_beam.Translate.translate_module m in
    let text = Fstar_beam.Emit.emit_module cerl in
    let tmp = Filename.temp_file "fstar_beam_" ".core" in
    begin match write_file tmp text with
    | Error msg -> Printf.eprintf "%s\n" msg; `Error (false, "write failed")
    | Ok () ->
      let rc = Sys.command (Printf.sprintf "erlc -o %s %s"
        (Filename.quote (Filename.dirname tmp)) (Filename.quote tmp)) in
      let beam = Filename.remove_extension tmp ^ ".beam" in
      Sys.remove tmp;
      (try Sys.remove beam with Sys_error _ -> ());
      if rc = 0 then begin
        Printf.printf "OK: %s compiles successfully\n" input;
        `Ok ()
      end else begin
        Printf.eprintf "FAIL: erlc rejected output for %s\n" input;
        `Error (false, "erlc compilation failed")
      end
    end

let build input output_dir =
  if not (Sys.file_exists input) then begin
    Printf.eprintf "File not found: %s\n" input;
    `Error (false, "file not found")
  end else begin
    let base = Filename.remove_extension (Filename.basename input) in
    let ast_file = Filename.concat output_dir (base ^ ".ast") in
    (try Unix.mkdir output_dir 0o755 with Unix.Unix_error _ -> ());
    (* Step 1: extract F* to .ast *)
    let rc = Sys.command
      (Printf.sprintf "fstar.exe --codegen Extension --odir %s %s"
         (Filename.quote output_dir) (Filename.quote input)) in
    if rc <> 0 then begin
      Printf.eprintf "F* extraction failed for %s\n" input;
      `Error (false, "fstar extraction failed")
    end else begin
      match (try Ok (Fstar_beam.Ingest.load_ast ast_file) with e -> Error (Printexc.to_string e)) with
      | Error msg ->
        Printf.eprintf "Error loading %s: %s\n" ast_file msg;
        `Error (false, "failed to load AST")
      | Ok m ->
        let cerl = Fstar_beam.Translate.translate_module m in
        let text = Fstar_beam.Emit.emit_module cerl in
        let core_file = Filename.concat output_dir (base ^ ".core") in
        begin match write_file core_file text with
        | Error msg -> Printf.eprintf "%s\n" msg; `Error (false, "write failed")
        | Ok () ->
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
