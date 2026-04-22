(** Tests for the Core Erlang emitter.
    Strategy: hand-build ASTs, emit, compare against golden strings.
    Tests that require erlc FAIL if erlc is available and rejects the output. *)

open Fstar_beam.Core_erlang
open Fstar_beam.Emit

(* ── Helpers ─────────────────────────────────────────────────── *)

let check_string = Alcotest.check Alcotest.string

let erlc_available =
  lazy (Sys.command "erlc -version 2>/dev/null" = 0)

let try_erlc core_text =
  let tmp = Filename.temp_file "test_emit_" ".core" in
  let oc = open_out tmp in
  output_string oc core_text;
  close_out oc;
  let rc = Sys.command (Printf.sprintf "erlc -o %s %s 2>/dev/null"
    (Filename.quote (Filename.dirname tmp)) (Filename.quote tmp)) in
  Sys.remove tmp;
  let beam = Filename.remove_extension tmp ^ ".beam" in
  (try Sys.remove beam with Sys_error _ -> ());
  rc = 0

let assert_erlc_accepts msg core_text =
  if Lazy.force erlc_available then
    Alcotest.(check bool) msg true (try_erlc core_text)

let contains haystack needle =
  let nlen = String.length needle in
  let hlen = String.length haystack in
  if nlen > hlen then false
  else
    let rec find i =
      if i > hlen - nlen then false
      else if String.sub haystack i nlen = needle then true
      else find (i + 1)
    in find 0

(* ── Test modules ────────────────────────────────────────────── *)

let hello_module =
  { mod_name = "hello"
  ; mod_exports = [{ fn_name = "world"; fn_arity = 0 }]
  ; mod_attrs = []
  ; mod_defs =
      [ { fd_name = { fn_name = "world"; fn_arity = 0 }
        ; fd_body = E_fun ([],
            E_call
              (E_lit (Lit_atom "io"), E_lit (Lit_atom "put_chars"),
               [E_lit (Lit_string "hello, world!")]))
        }
      ]
  }

let factorial_module =
  { mod_name = "factorial"
  ; mod_exports = [{ fn_name = "fac"; fn_arity = 1 }]
  ; mod_attrs = []
  ; mod_defs =
      [ { fd_name = { fn_name = "fac"; fn_arity = 1 }
        ; fd_body = E_fun (["N"],
            E_case (E_var "N",
              [ { cl_pats = [Pat_lit (Lit_integer "0")]
                ; cl_guard = true_guard
                ; cl_body = E_lit (Lit_integer "1")
                }
              ; { cl_pats = [Pat_var "N"]
                ; cl_guard = true_guard
                ; cl_body =
                    E_call (E_lit (Lit_atom "erlang"), E_lit (Lit_atom "*"),
                      [ E_var "N"
                      ; E_apply (E_fname { fn_name = "fac"; fn_arity = 1 },
                          [E_call (E_lit (Lit_atom "erlang"), E_lit (Lit_atom "-"),
                             [E_var "N"; E_lit (Lit_integer "1")])])
                      ])
                }
              ]))
        }
      ]
  }

let id_module =
  { mod_name = "identity"
  ; mod_exports = [{ fn_name = "id"; fn_arity = 1 }]
  ; mod_attrs = []
  ; mod_defs =
      [ { fd_name = { fn_name = "id"; fn_arity = 1 }
        ; fd_body = E_fun (["X"], E_var "X")
        }
      ]
  }

let letrec_module =
  { mod_name = "letrec_test"
  ; mod_exports = [{ fn_name = "go"; fn_arity = 1 }]
  ; mod_attrs = []
  ; mod_defs =
      [ { fd_name = { fn_name = "go"; fn_arity = 1 }
        ; fd_body = E_fun (["N"],
            E_letrec (
              [ { fd_name = { fn_name = "loop"; fn_arity = 1 }
                ; fd_body = E_fun (["X"],
                    E_case (E_var "X",
                      [ { cl_pats = [Pat_lit (Lit_integer "0")]
                        ; cl_guard = true_guard
                        ; cl_body = E_lit (Lit_atom "done")
                        }
                      ; { cl_pats = [Pat_var "X"]
                        ; cl_guard = true_guard
                        ; cl_body = E_apply (E_fname { fn_name = "loop"; fn_arity = 1 },
                            [E_call (E_lit (Lit_atom "erlang"), E_lit (Lit_atom "-"),
                               [E_var "X"; E_lit (Lit_integer "1")])])
                        }
                      ]))
                }
              ],
              E_apply (E_fname { fn_name = "loop"; fn_arity = 1 }, [E_var "N"])))
        }
      ]
  }

let seq_module =
  { mod_name = "seq_test"
  ; mod_exports = [{ fn_name = "main"; fn_arity = 0 }]
  ; mod_attrs = []
  ; mod_defs =
      [ { fd_name = { fn_name = "main"; fn_arity = 0 }
        ; fd_body = E_fun ([],
            E_seq (
              E_call (E_lit (Lit_atom "io"), E_lit (Lit_atom "put_chars"),
                [E_lit (Lit_string "hello")]),
              E_lit (Lit_atom "ok")))
        }
      ]
  }

let try_module =
  { mod_name = "try_test"
  ; mod_exports = [{ fn_name = "safe_div"; fn_arity = 2 }]
  ; mod_attrs = []
  ; mod_defs =
      [ { fd_name = { fn_name = "safe_div"; fn_arity = 2 }
        ; fd_body = E_fun (["A"; "B"],
            E_try (
              E_call (E_lit (Lit_atom "erlang"), E_lit (Lit_atom "div"),
                [E_var "A"; E_var "B"]),
              ["R"],
              E_tuple [E_lit (Lit_atom "ok"); E_var "R"],
              ["_Class"; "_Reason"; "_Stack"],
              E_tuple [E_lit (Lit_atom "error"); E_lit (Lit_atom "division_by_zero")]))
        }
      ]
  }

(* ── Literal tests ───────────────────────────────────────────── *)

let test_emit_atom () =
  check_string "atom" "'hello'" (emit_literal (Lit_atom "hello"))

let test_emit_atom_with_quote () =
  check_string "escaped quote" "'it\\'s'" (emit_literal (Lit_atom "it's"))

let test_emit_integer () =
  check_string "integer" "42" (emit_literal (Lit_integer "42"))

let test_emit_negative_integer () =
  check_string "negative" "-7" (emit_literal (Lit_integer "-7"))

let test_emit_big_integer () =
  check_string "big int" "99999999999999999999" (emit_literal (Lit_integer "99999999999999999999"))

let test_emit_string () =
  check_string "string" "\"hello\"" (emit_literal (Lit_string "hello"))

let test_emit_string_escape () =
  check_string "escape" "\"line1\\nline2\"" (emit_literal (Lit_string "line1\nline2"))

let test_emit_nil () =
  check_string "nil" "[]" (emit_literal Lit_nil)

let test_emit_fname () =
  check_string "fname" "'fac'/1" (fname_str { fn_name = "fac"; fn_arity = 1 })

(* ── Pattern tests ───────────────────────────────────────────── *)

let test_emit_pat_var () =
  check_string "pat var" "X" (emit_pat (Pat_var "X"))

let test_emit_pat_tuple () =
  check_string "pat tuple" "{X, Y}"
    (emit_pat (Pat_tuple [Pat_var "X"; Pat_var "Y"]))

let test_emit_pat_cons () =
  check_string "pat cons" "[H | T]"
    (emit_pat (Pat_cons (Pat_var "H", Pat_var "T")))

let test_emit_pat_wildcard () =
  check_string "pat wildcard" "_" (emit_pat Pat_wildcard)

(** Control bytes in atoms/strings must be octal-escaped — otherwise erlc
    rejects the source. The test pairs both the exact escape output and a
    round-trip through erlc for a module whose name contains a null byte
    (exercising the mangler) is out of scope; we settle for checking the
    emission shape and an erlc round-trip on an atom literal whose content
    contains a tab and high byte. *)
let test_escape_control_byte_atom () =
  check_string "null byte escaped" "\\000"
    (escape_atom_char '\x00');
  check_string "DEL escaped" "\\177"
    (escape_atom_char '\x7f');
  check_string "high byte escaped" "\\200"
    (escape_atom_char '\x80')

let test_escape_control_byte_string () =
  let got = escape_string "\x00\x7f\x80" in
  check_string "all three escaped" "\\000\\177\\200" got

(** Round-trip an atom literal with a tab through erlc: if escape_atom_char
    passes the tab through raw, erlc rejects "'foo\tbar'" with a parse
    error. This regression-guards the fix. *)
let escaped_atom_module =
  { mod_name = "esc_atom_test"
  ; mod_exports = [{ fn_name = "get"; fn_arity = 0 }]
  ; mod_attrs = []
  ; mod_defs =
      [ { fd_name = { fn_name = "get"; fn_arity = 0 }
        ; fd_body = E_fun ([], E_lit (Lit_atom "tab\there")) } ]
  }

let test_emit_escaped_atom_erlc () =
  let text = emit_module escaped_atom_module in
  assert_erlc_accepts "erlc accepts atom with control byte" text

let test_emit_pat_alias () =
  check_string "pat alias" "Scrut = _"
    (emit_pat (Pat_alias ("Scrut", Pat_wildcard)))

(** A function that pattern-matches via [Pat_alias] and calls [maps:get] on
    the aliased name. erlc must accept this — this is how record patterns
    reach the BEAM. *)
let alias_module =
  { mod_name = "alias_test"
  ; mod_exports = [{ fn_name = "get_x"; fn_arity = 1 }]
  ; mod_attrs = []
  ; mod_defs =
      [ { fd_name = { fn_name = "get_x"; fn_arity = 1 }
        ; fd_body = E_fun (["M"],
            E_case (E_var "M",
              [ { cl_pats = [Pat_alias ("R", Pat_wildcard)]
                ; cl_guard = true_guard
                ; cl_body = E_call
                    (E_lit (Lit_atom "maps"), E_lit (Lit_atom "get"),
                     [E_lit (Lit_atom "x"); E_var "R"]) } ]))
        }
      ]
  }

let test_emit_pat_alias_erlc () =
  let text = emit_module alias_module in
  assert_erlc_accepts "erlc accepts pat_alias module" text

(* ── Expression tests ────────────────────────────────────────── *)

let test_emit_seq () =
  let text = emit_expr (E_seq (E_lit (Lit_atom "a"), E_lit (Lit_atom "b"))) in
  Alcotest.(check bool) "contains do" true (contains text "do")

let test_emit_primop () =
  let text = emit_expr (E_primop ("match_fail", [E_lit (Lit_atom "badmatch")])) in
  Alcotest.(check bool) "contains primop" true (contains text "primop")

let test_emit_catch () =
  let text = emit_expr (E_catch (E_lit (Lit_atom "ok"))) in
  check_string "catch" "catch 'ok'" text

(* ── Module tests ────────────────────────────────────────────── *)

let test_emit_hello_module () =
  let text = emit_module hello_module in
  Alcotest.(check bool) "starts with module" true (String.sub text 0 6 = "module");
  Alcotest.(check bool) "contains hello" true (contains text "'hello'");
  Alcotest.(check bool) "ends with end" true (contains text "\nend\n")

let test_emit_hello_erlc () =
  let text = emit_module hello_module in
  assert_erlc_accepts "erlc accepts hello module" text

let test_emit_factorial_erlc () =
  let text = emit_module factorial_module in
  assert_erlc_accepts "erlc accepts factorial module" text

let test_emit_id_erlc () =
  let text = emit_module id_module in
  assert_erlc_accepts "erlc accepts id module" text

let test_emit_letrec_erlc () =
  let text = emit_module letrec_module in
  Alcotest.(check bool) "contains letrec" true (contains text "letrec");
  assert_erlc_accepts "erlc accepts letrec module" text

let test_emit_seq_erlc () =
  let text = emit_module seq_module in
  Alcotest.(check bool) "contains do" true (contains text "do");
  assert_erlc_accepts "erlc accepts seq module" text

let test_emit_try_erlc () =
  let text = emit_module try_module in
  Alcotest.(check bool) "contains try" true (contains text "try");
  assert_erlc_accepts "erlc accepts try module" text

(** Verify E_try with single success var emits without angle brackets *)
let test_emit_try_single_var () =
  let text = emit_expr
    (E_try (E_lit (Lit_atom "ok"), ["R"], E_var "R",
            ["_C"; "_R"; "_S"], E_lit (Lit_atom "error"))) in
  (* Single var should NOT have <R>, just R *)
  Alcotest.(check bool) "no angle brackets on single var"
    false (contains text "<R>");
  Alcotest.(check bool) "has bare R" true (contains text "of R ->")

(** Verify E_let with single var emits without angle brackets *)
let test_emit_let_single_var () =
  let text = emit_expr
    (E_let (["X"], E_lit (Lit_integer "1"), E_var "X")) in
  Alcotest.(check bool) "no angle brackets" false (contains text "<X>");
  Alcotest.(check bool) "has let X" true (contains text "let X =")

(** Verify E_let with multiple vars uses angle brackets *)
let test_emit_let_multi_var () =
  let text = emit_expr
    (E_let (["X"; "Y"], E_tuple [E_lit (Lit_integer "1"); E_lit (Lit_integer "2")],
            E_var "X")) in
  Alcotest.(check bool) "has angle brackets" true (contains text "<X, Y>")

let test_emit_empty_module () =
  let m = { mod_name = "empty"; mod_exports = []; mod_attrs = []; mod_defs = [] } in
  let text = emit_module m in
  Alcotest.(check bool) "valid empty module" true (contains text "module 'empty' []");
  assert_erlc_accepts "erlc accepts empty module" text

let test_emit_string_special_escapes () =
  check_string "tab" "\"a\\tb\"" (emit_literal (Lit_string "a\tb"));
  check_string "cr" "\"a\\rb\"" (emit_literal (Lit_string "a\rb"));
  check_string "backslash" "\"a\\\\b\"" (emit_literal (Lit_string "a\\b"));
  check_string "quote" "\"a\\\"b\"" (emit_literal (Lit_string "a\"b"));
  check_string "control" "\"a\\001b\"" (emit_literal (Lit_string "a\001b"))

let test_emit_atom_backslash () =
  check_string "backslash in atom" "'a\\\\b'" (emit_literal (Lit_atom "a\\b"))

let test_emit_multi_pat_clause () =
  let text = emit_expr
    (E_case (E_tuple [E_var "X"; E_var "Y"],
       [{ cl_pats = [Pat_var "A"; Pat_var "B"]; cl_guard = true_guard; cl_body = E_var "A" }])) in
  Alcotest.(check bool) "has angle bracket pats" true (contains text "<A, B>")

let test_emit_receive () =
  let text = emit_expr
    (E_receive (
       [{ cl_pats = [Pat_var "Msg"]; cl_guard = true_guard; cl_body = E_var "Msg" }],
       E_lit (Lit_integer "5000"),
       E_lit (Lit_atom "timeout"))) in
  Alcotest.(check bool) "has receive" true (contains text "receive");
  Alcotest.(check bool) "has after" true (contains text "after");
  Alcotest.(check bool) "has timeout" true (contains text "5000")

let test_emit_constants_and_attrs () =
  check_string "const tuple" "{1, 'a'}"
    (emit_constant (Const_tuple [Const_lit (Lit_integer "1"); Const_lit (Lit_atom "a")]));
  check_string "const cons" "[1 | []]"
    (emit_constant (Const_cons (Const_lit (Lit_integer "1"), Const_lit Lit_nil)));
  let m = { mod_name = "vsn_mod"; mod_exports = []; mod_attrs = [("vsn", Const_lit (Lit_integer "1"))]; mod_defs = [] } in
  let text = emit_module m in
  Alcotest.(check bool) "attr in module" true (contains text "'vsn' = 1");
  assert_erlc_accepts "erlc accepts module with attrs" text

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "emit"
    [ "literals",
        [ Alcotest.test_case "atom" `Quick test_emit_atom
        ; Alcotest.test_case "atom with quote" `Quick test_emit_atom_with_quote
        ; Alcotest.test_case "integer" `Quick test_emit_integer
        ; Alcotest.test_case "negative integer" `Quick test_emit_negative_integer
        ; Alcotest.test_case "big integer" `Quick test_emit_big_integer
        ; Alcotest.test_case "string" `Quick test_emit_string
        ; Alcotest.test_case "string escape" `Quick test_emit_string_escape
        ; Alcotest.test_case "nil" `Quick test_emit_nil
        ]
    ; "fname",
        [ Alcotest.test_case "fname" `Quick test_emit_fname ]
    ; "patterns",
        [ Alcotest.test_case "var" `Quick test_emit_pat_var
        ; Alcotest.test_case "tuple" `Quick test_emit_pat_tuple
        ; Alcotest.test_case "cons" `Quick test_emit_pat_cons
        ; Alcotest.test_case "wildcard" `Quick test_emit_pat_wildcard
        ; Alcotest.test_case "alias" `Quick test_emit_pat_alias
        ]
    ; "expressions",
        [ Alcotest.test_case "seq" `Quick test_emit_seq
        ; Alcotest.test_case "primop" `Quick test_emit_primop
        ; Alcotest.test_case "catch" `Quick test_emit_catch
        ; Alcotest.test_case "try single var" `Quick test_emit_try_single_var
        ; Alcotest.test_case "let single var" `Quick test_emit_let_single_var
        ; Alcotest.test_case "let multi var" `Quick test_emit_let_multi_var
        ; Alcotest.test_case "multi-pattern clause" `Quick test_emit_multi_pat_clause
        ; Alcotest.test_case "receive" `Quick test_emit_receive
        ; Alcotest.test_case "string special escapes" `Quick test_emit_string_special_escapes
        ; Alcotest.test_case "atom backslash" `Quick test_emit_atom_backslash
        ; Alcotest.test_case "escape control byte atom" `Quick test_escape_control_byte_atom
        ; Alcotest.test_case "escape control byte string" `Quick test_escape_control_byte_string
        ]
    ; "modules",
        [ Alcotest.test_case "hello structure" `Quick test_emit_hello_module
        ; Alcotest.test_case "hello erlc" `Quick test_emit_hello_erlc
        ; Alcotest.test_case "factorial erlc" `Quick test_emit_factorial_erlc
        ; Alcotest.test_case "id erlc" `Quick test_emit_id_erlc
        ; Alcotest.test_case "letrec erlc" `Quick test_emit_letrec_erlc
        ; Alcotest.test_case "seq erlc" `Quick test_emit_seq_erlc
        ; Alcotest.test_case "try erlc" `Quick test_emit_try_erlc
        ; Alcotest.test_case "empty module" `Quick test_emit_empty_module
        ; Alcotest.test_case "pat_alias erlc" `Quick test_emit_pat_alias_erlc
        ; Alcotest.test_case "escaped atom erlc" `Quick test_emit_escaped_atom_erlc
        ; Alcotest.test_case "constants and attrs" `Quick test_emit_constants_and_attrs
        ]
    ]
