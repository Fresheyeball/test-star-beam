(** Application and builtin tests: app edges, bare builtin eta, partial &&,
    bare local/remote refs, short-circuit && and ||, || bare ref, remote
    call. Split from [test_translate.ml]. *)

open Fstar_beam.Fstar_ast
open Fstar_beam.Translate
open Test_translate_helpers

module CE = Fstar_beam.Core_erlang

(* ── Test F* modules ─────────────────────────────────────────── *)

let bool_module : fstar_module =
  { m_name = ["Test"; "Bool"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "both"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "bool")),
                                    Ty_fun (Ty_named ([], (["Prims"], "bool")),
                                      Ty_named ([], (["Prims"], "bool")))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "a"; b_ty = Ty_named ([], (["Prims"], "bool")) }
                ; { b_name = "b"; b_ty = Ty_named ([], (["Prims"], "bool")) }
                ],
                E_app (E_name (["Prims"], "op_AmpAmp"), [E_var "a"; E_var "b"]))
            }
          ])
      ]
  }

let or_module : fstar_module =
  { m_name = ["Test"; "Or"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "either"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "bool")),
                                    Ty_fun (Ty_named ([], (["Prims"], "bool")),
                                      Ty_named ([], (["Prims"], "bool")))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "a"; b_ty = Ty_named ([], (["Prims"], "bool")) }
                ; { b_name = "b"; b_ty = Ty_named ([], (["Prims"], "bool")) }
                ],
                E_app (E_name (["Prims"], "op_BarBar"), [E_var "a"; E_var "b"]))
            }
          ])
      ]
  }

(** Test || as a bare reference (not applied) — should eta-expand with correct semantics *)
let or_ref_module : fstar_module =
  { m_name = ["Test"; "OrRef"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "get_or"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")),
                                    Ty_fun (Ty_named ([], (["Prims"], "bool")),
                                      Ty_fun (Ty_named ([], (["Prims"], "bool")),
                                        Ty_named ([], (["Prims"], "bool"))))))
            ; ld_add_unit = true
            ; ld_body = E_name (["Prims"], "op_BarBar")
            }
          ])
      ]
  }

let app_edges_module : fstar_module =
  let int_ty = Ty_named ([], (["Prims"], "int")) in
  let bool_ty = Ty_named ([], (["Prims"], "bool")) in
  { m_name = ["Test"; "AppEdges"]; m_deps = []; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "incr"; ld_tysc = Some ([], Ty_fun (int_ty, int_ty)); ld_add_unit = false
            ; ld_body = E_app (E_name (["Prims"], "op_Addition"), [E_const (C_int "1")]) }
          ; { ld_name = "over_neg"; ld_tysc = Some ([], Ty_fun (bool_ty, Ty_fun (int_ty, int_ty))); ld_add_unit = false
            ; ld_body = E_fun ([{ b_name = "b"; b_ty = bool_ty }; { b_name = "x"; b_ty = int_ty }],
                E_app (E_name (["Prims"], "op_Negation"), [E_var "b"; E_var "x"])) }
          ; { ld_name = "apply_f"; ld_tysc = Some ([], Ty_fun (Ty_fun (int_ty, int_ty), Ty_fun (int_ty, int_ty))); ld_add_unit = false
            ; ld_body = E_fun ([{ b_name = "f"; b_ty = Ty_fun (int_ty, int_ty) }; { b_name = "x"; b_ty = int_ty }],
                E_app (E_var "f", [E_var "x"])) }
          ]) ] }

let rec is_fun_wrapping_call = function CE.E_fun (_, body) -> is_fun_wrapping_call body | CE.E_call _ -> true | _ -> false
let rec is_apply_wrapping_call = function CE.E_fun (_, body) -> is_apply_wrapping_call body | CE.E_apply (CE.E_call _, _) -> true | _ -> false
let rec has_var_apply = function CE.E_apply (CE.E_var _, _) -> true | CE.E_fun (_, body) -> has_var_apply body | _ -> false

let bare_builtin_module : fstar_module =
  { m_name = ["Test"; "BareBuiltin"]; m_deps = []; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "get_add"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")),
                Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int"))))))
            ; ld_add_unit = true; ld_body = E_name (["Prims"], "op_Addition") } ]) ] }

(* ── Tests ───────────────────────────────────────────────────── *)

let test_bool_short_circuit_and () =
  let cerl = translate_module bool_module in
  let def = List.hd cerl.CE.mod_defs in
  Alcotest.(check bool) "has case" true (has_case def.CE.fd_body);
  (* Inspect AST: true branch should evaluate B (a variable), false branch should be 'false' *)
  match find_case def.CE.fd_body with
  | Some [true_cl; false_cl] ->
    (* true clause body should be a variable (the second arg, B) *)
    (match true_cl.CE.cl_body with
     | CE.E_var _ -> ()
     | _ -> Alcotest.fail "&& true branch should evaluate second arg (variable)");
    (* false clause body should be the atom 'false' *)
    (match false_cl.CE.cl_body with
     | CE.E_lit (Lit_atom "false") -> ()
     | _ -> Alcotest.fail "&& false branch should return 'false'")
  | _ -> Alcotest.fail "expected case with exactly two clauses"

let test_bool_short_circuit_or () =
  let cerl = translate_module or_module in
  let def = List.hd cerl.CE.mod_defs in
  Alcotest.(check bool) "has case" true (has_case def.CE.fd_body);
  (* Inspect AST: true branch should be 'true', false branch should evaluate B (variable) *)
  match find_case def.CE.fd_body with
  | Some [true_cl; false_cl] ->
    (match true_cl.CE.cl_body with
     | CE.E_lit (Lit_atom "true") -> ()
     | _ -> Alcotest.fail "|| true branch should return 'true'");
    (match false_cl.CE.cl_body with
     | CE.E_var _ -> ()
     | _ -> Alcotest.fail "|| false branch should evaluate second arg (variable)")
  | _ -> Alcotest.fail "expected case with exactly two clauses"

let test_or_bare_ref () =
  let cerl = translate_module or_ref_module in
  let def = List.hd cerl.CE.mod_defs in
  (* Should be fun(_unit) -> fun(A, B) -> case A of 'true' -> 'true'; 'false' -> B end *)
  (* Inspect AST: dig through the fun wrappers to find the case *)
  match find_case def.CE.fd_body with
  | Some [true_cl; false_cl] ->
    (* || bare ref: true branch must be atom 'true', not a variable *)
    (match true_cl.CE.cl_body with
     | CE.E_lit (Lit_atom "true") -> ()
     | _ -> Alcotest.fail "|| bare ref true branch should return 'true'");
    (* false branch must be a variable (the B param) *)
    (match false_cl.CE.cl_body with
     | CE.E_var _ -> ()
     | _ -> Alcotest.fail "|| bare ref false branch should be a variable")
  | _ -> Alcotest.fail "expected case with exactly two clauses in || bare ref"

let test_app_edges () =
  let cerl = translate_module app_edges_module in
  Alcotest.(check bool) "partial -> fun(call)" true (is_fun_wrapping_call (List.nth cerl.CE.mod_defs 0).CE.fd_body);
  Alcotest.(check bool) "over -> apply(call)" true (is_apply_wrapping_call (List.nth cerl.CE.mod_defs 1).CE.fd_body);
  Alcotest.(check bool) "var callee -> apply" true (has_var_apply (List.nth cerl.CE.mod_defs 2).CE.fd_body)

let test_bare_builtin_eta () =
  let cerl = translate_module bare_builtin_module in
  let def = List.hd cerl.CE.mod_defs in
  match def.CE.fd_body with
  | CE.E_fun ([_unit], CE.E_fun ([a; b], CE.E_call (
      CE.E_lit (Lit_atom m), CE.E_lit (Lit_atom f), [CE.E_var a'; CE.E_var b']))) ->
    check_string "mod" "erlang" m; check_string "fun" "+" f;
    check_string "a" a a'; check_string "b" b b'
  | _ -> Alcotest.fail "expected fun(_) -> fun(A,B) -> call erlang:+(A,B)"

let test_remote_call () =
  let m : fstar_module = { m_name = ["Test";"Remote"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "call_other"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_app (E_name (["Other";"Module"], "foo"), [E_var "x"])) }]) ] } in
  let cerl = translate_module m in
  let text = emit cerl in
  Alcotest.(check bool) "remote module" true (contains text "'other_module'");
  Alcotest.(check bool) "remote fun" true (contains text "'foo'")

(* Covers L107-111: translate_name for local non-builtin bare reference *)
let test_bare_local_ref () =
  let m : fstar_module = { m_name = ["Test";"BareLocal"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "f"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }], E_var "x") }])
    ; MI_let (NonRec, [{ ld_name = "g"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")),
        Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int"))))); ld_add_unit = true
      ; ld_body = E_name (["Test";"BareLocal"], "f") }]) ] } in
  let cerl = translate_module m in
  let g_def = List.nth cerl.CE.mod_defs 1 in
  (* Bare local ref should produce E_fname *)
  let rec has_fname = function CE.E_fname _ -> true | CE.E_fun (_, b) -> has_fname b | _ -> false in
  Alcotest.(check bool) "has fname" true (has_fname g_def.CE.fd_body)

(* Covers L113-122: translate_name for remote non-builtin bare reference.
   Uses a module where the remote function's arity is known (registered via
   a prior call in the same module) to exercise the fresh_vars + E_fun path. *)
let test_bare_remote_ref () =
  let m : fstar_module = { m_name = ["Test";"BareRemote"]; m_deps = []; m_body =
    [ (* First, a function that calls Other.Mod.foo so its arity gets inferred *)
      MI_let (NonRec, [{ ld_name = "use_foo"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
        ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
            E_app (E_name (["Other";"Mod"], "foo"), [E_var "x"])) }])
    ; MI_let (NonRec, [{ ld_name = "get_foo"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")),
        Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int"))))); ld_add_unit = true
      ; ld_body = E_name (["Other";"Mod"], "foo") }]) ] } in
  let cerl = translate_module m in
  let text = emit cerl in
  (* Remote bare ref should eta-expand with E_fun wrapping E_call *)
  Alcotest.(check bool) "has other_mod" true (contains text "'other_mod'");
  Alcotest.(check bool) "has foo" true (contains text "'foo'")

(* Covers L251-254: partial application of && *)
let test_partial_and () =
  let m : fstar_module = { m_name = ["Test";"PartAnd"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "and_true"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "bool")), Ty_named ([], (["Prims"], "bool")))); ld_add_unit = false
      ; ld_body = E_app (E_name (["Prims"], "op_AmpAmp"), [E_const (C_bool true)]) }]) ] } in
  let cerl = translate_module m in
  let def = List.hd cerl.CE.mod_defs in
  (* Partial && with one arg should produce a closure *)
  let rec has_fun_case = function CE.E_fun (_, CE.E_case _) -> true | CE.E_fun (_, b) -> has_fun_case b | _ -> false in
  Alcotest.(check bool) "partial && -> closure" true (has_fun_case def.CE.fd_body)

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "translate_application"
    [ "boolean",
        [ Alcotest.test_case "short-circuit &&" `Quick test_bool_short_circuit_and
        ; Alcotest.test_case "short-circuit ||" `Quick test_bool_short_circuit_or
        ; Alcotest.test_case "|| bare reference" `Quick test_or_bare_ref ]
    ; "application", [ Alcotest.test_case "partial/over/var callee" `Quick test_app_edges ]
    ; "builtins", [ Alcotest.test_case "bare builtin eta" `Quick test_bare_builtin_eta ]
    ; "remote_call", [ Alcotest.test_case "cross-module function call" `Quick test_remote_call ]
    ; "edge_cases",
        [ Alcotest.test_case "bare local function ref" `Quick test_bare_local_ref
        ; Alcotest.test_case "bare remote function ref" `Quick test_bare_remote_ref
        ; Alcotest.test_case "partial && application" `Quick test_partial_and
        ]
    ]
