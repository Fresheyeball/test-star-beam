(* Regression: bin/main.ml's [with_compiled] used to wrap loader failures in
   a generic "failed to load AST" message, swallowing the real exception.
   The fix surfaces [Printexc.to_string e] verbatim — e.g. the [Sys_error]
   from [open_in] — so the CLI tells you *why* loading failed and *which*
   path was at fault.

   Black-box test: drive the installed [fstar-beam] binary with a path
   that's acceptable to cmdliner's [Arg.file] validator (so our handler
   actually runs) but which [open_in] cannot read. A symlink to a
   directory fits: [Sys.file_exists] returns true, but [open_in] raises
   [Sys_error "...: Is a directory"]. If anyone reverts to a generic
   error string, the path/reason substring assertions below fail. *)

let fstar_beam_bin () =
  (* Dune sets cwd = _build/default/test when running tests; the CLI
     executable sits one dir up. *)
  let candidate =
    Filename.concat (Filename.dirname Sys.executable_name)
      "../bin/main.exe"
  in
  if Sys.file_exists candidate then candidate
  else Alcotest.failf "fstar-beam binary not found at %s" candidate

let read_file path =
  let ic = open_in path in
  let n = in_channel_length ic in
  let buf = Bytes.create n in
  really_input ic buf 0 n;
  close_in ic;
  Bytes.to_string buf

let contains ~needle haystack =
  let nlen = String.length needle and hlen = String.length haystack in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.sub haystack i nlen = needle then true
    else loop (i + 1)
  in
  nlen = 0 || loop 0

let with_unreadable_ml_path f =
  (* Build a .ml path that exists (symlink -> dir) so cmdliner accepts it,
     but that [open_in] rejects. *)
  let dir = Filename.temp_file "fstar_beam_cli_dir_" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let ml_link = dir ^ ".ml" in
  Unix.symlink dir ml_link;
  Fun.protect
    ~finally:(fun () ->
      (try Sys.remove ml_link with Sys_error _ -> ());
      (try Unix.rmdir dir with Unix.Unix_error _ -> ()))
    (fun () -> f ml_link)

let test_loader_error_preserves_exception_detail () =
  let bin = fstar_beam_bin () in
  let stderr_file = Filename.temp_file "fstar_beam_cli_stderr_" ".log" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove stderr_file with Sys_error _ -> ())
    (fun () ->
      with_unreadable_ml_path (fun ml_path ->
        let cmd =
          Printf.sprintf "%s compile %s 2>%s"
            (Filename.quote bin)
            (Filename.quote ml_path)
            (Filename.quote stderr_file)
        in
        let rc = Sys.command cmd in
        let stderr_contents = read_file stderr_file in
        Alcotest.(check bool)
          "CLI exits non-zero on loader failure"
          true (rc <> 0);
        Alcotest.(check bool)
          (Printf.sprintf "stderr names the offending path (stderr=%S)"
             stderr_contents)
          true (contains ~needle:ml_path stderr_contents);
        Alcotest.(check bool)
          (Printf.sprintf "stderr carries exception detail, not a generic \
                           'failed to load' string (stderr=%S)"
             stderr_contents)
          true
          (contains ~needle:"Sys_error" stderr_contents
           || contains ~needle:"Is a directory" stderr_contents)))

let () =
  Alcotest.run "cli"
    [ ( "error reporting",
        [ Alcotest.test_case
            "loader failure surfaces exception detail (path + reason)"
            `Quick
            test_loader_error_preserves_exception_detail ] ) ]
