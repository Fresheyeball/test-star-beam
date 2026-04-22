(** Basic translator tests: const, add, factorial, constants/booleans,
    control (if), coerce, seq. Split from [test_translate.ml]. *)

open Fstar_beam.Fstar_ast
open Fstar_beam.Translate
open Test_translate_helpers

module CE = Fstar_beam.Core_erlang

(* ── Test F* modules ─────────────────────────────────────────── *)

let const_42_module : fstar_module =
  { m_name = ["Test"; "Const"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "forty_two"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "int"))))
            ; ld_add_unit = true
            ; ld_body = E_const (C_int "42")
            }
          ])
      ]
  }

let add_module : fstar_module =
  { m_name = ["Test"; "Add"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "add"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")),
                                    Ty_fun (Ty_named ([], (["Prims"], "int")),
                                      Ty_named ([], (["Prims"], "int")))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }
                ; { b_name = "y"; b_ty = Ty_named ([], (["Prims"], "int")) }
                ],
                E_app (E_name (["Prims"], "op_Addition"), [E_var "x"; E_var "y"]))
            }
          ])
      ]
  }

let factorial_module : fstar_module =
  { m_name = ["Test"; "Factorial"]
  ; m_deps = []
  ; m_body =
      [ MI_let (Rec,
          [ { ld_name = "fac"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")),
                                    Ty_named ([], (["Prims"], "int"))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "n"; b_ty = Ty_named ([], (["Prims"], "int")) } ],
                E_if (
                  E_app (E_name (["Prims"], "op_Equality"), [E_var "n"; E_const (C_int "0")]),
                  E_const (C_int "1"),
                  Some (E_app (E_name (["Prims"], "op_Multiply"),
                    [ E_var "n"
                    ; E_app (E_name (["Test";"Factorial"], "fac"),
                        [E_app (E_name (["Prims"], "op_Subtraction"),
                           [E_var "n"; E_const (C_int "1")])])
                    ]))))
            }
          ])
      ]
  }

let if_no_else_module : fstar_module =
  { m_name = ["Test"; "IfNoElse"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "maybe_print"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "bool")),
                                    Ty_named ([], (["Prims"], "unit"))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "flag"; b_ty = Ty_named ([], (["Prims"], "bool")) } ],
                E_if (E_var "flag",
                  E_app (E_name (["FStar";"IO"], "print_string"), [E_const (C_string "yes")]),
                  None))
            }
          ])
      ]
  }

let coerce_module : fstar_module =
  { m_name = ["Test"; "Coerce"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "id"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")),
                                    Ty_named ([], (["Prims"], "int"))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) } ],
                E_coerce (E_var "x"))
            }
          ])
      ]
  }

let const_misc_module : fstar_module =
  { m_name = ["Test"; "ConstMisc"]; m_deps = []; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "get_unit"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "unit")))); ld_add_unit = true; ld_body = E_const C_unit }
          ; { ld_name = "get_true"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "bool")))); ld_add_unit = true; ld_body = E_const (C_bool true) }
          ; { ld_name = "get_false"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "bool")))); ld_add_unit = true; ld_body = E_const (C_bool false) }
          ; { ld_name = "get_char"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = true; ld_body = E_const (C_char (Char.code 'A')) }
          ]) ] }

(* ── Tests ───────────────────────────────────────────────────── *)

let test_const_42 () =
  let cerl = translate_module const_42_module in
  check_string "module name" "test_const" cerl.CE.mod_name;
  Alcotest.(check int) "one def" 1 (List.length cerl.CE.mod_defs);
  let def = List.hd cerl.CE.mod_defs in
  check_string "fun name" "forty_two" def.CE.fd_name.fn_name;
  Alcotest.(check int) "arity" 1 (Z.to_int def.CE.fd_name.fn_arity)

let test_add () =
  let cerl = translate_module add_module in
  check_string "module name" "test_add" cerl.CE.mod_name;
  let def = List.hd cerl.CE.mod_defs in
  check_string "fun name" "add" def.CE.fd_name.fn_name;
  Alcotest.(check int) "arity" 2 (Z.to_int def.CE.fd_name.fn_arity);
  match def.CE.fd_body with
  | CE.E_fun (args, _body) ->
    Alcotest.(check int) "fun args" 2 (List.length args)
  | _ -> Alcotest.fail "expected E_fun"

let test_add_emits_call () =
  let cerl = translate_module add_module in
  let text = emit cerl in
  Alcotest.(check bool) "contains erlang:+" true (contains text "'+'")

let test_add_erlc () =
  let cerl = translate_module add_module in
  let text = emit cerl in
  Alcotest.(check bool) "starts with module" true (String.sub text 0 6 = "module")

let test_factorial_structure () =
  let cerl = translate_module factorial_module in
  check_string "module name" "test_factorial" cerl.CE.mod_name;
  Alcotest.(check int) "one def" 1 (List.length cerl.CE.mod_defs);
  let def = List.hd cerl.CE.mod_defs in
  (* Factorial body should contain case (from if-then-else desugaring) *)
  Alcotest.(check bool) "has case" true (has_case def.CE.fd_body);
  (* Verify the case has true/false clauses *)
  match find_case_pats def.CE.fd_body with
  | Some pats ->
    Alcotest.(check int) "two clauses" 2 (List.length pats)
  | None -> Alcotest.fail "expected case in factorial body"

let test_factorial_emits_valid () =
  let cerl = translate_module factorial_module in
  let text = emit cerl in
  Alcotest.(check bool) "has module decl" true (String.sub text 0 6 = "module");
  Alcotest.(check bool) "contains fac" true (contains text "'fac'");
  Alcotest.(check bool) "contains case" true (contains text "case");
  Alcotest.(check bool) "contains multiply" true (contains text "'*'")

let test_if_no_else () =
  let cerl = translate_module if_no_else_module in
  let def = List.hd cerl.CE.mod_defs in
  Alcotest.(check bool) "has case" true (has_case def.CE.fd_body);
  (* The false branch should produce 'ok' *)
  let text = emit cerl in
  Alcotest.(check bool) "contains ok default" true (contains text "'ok'")

let test_coerce_identity () =
  let cerl = translate_module coerce_module in
  let def = List.hd cerl.CE.mod_defs in
  match def.CE.fd_body with
  | CE.E_fun ([_], CE.E_var _) -> () (* coerce should be stripped *)
  | _ -> Alcotest.fail "expected coerce to be identity (fun(X) -> X)"

let test_const_misc () =
  let cerl = translate_module const_misc_module in
  Alcotest.(check int) "four defs" 4 (List.length cerl.CE.mod_defs);
  let body_of n = match (List.nth cerl.CE.mod_defs n).CE.fd_body with CE.E_fun (_, inner) -> inner | other -> other in
  (match body_of 0 with CE.E_lit (Lit_atom "ok") -> () | _ -> Alcotest.fail "C_unit -> ok");
  (match body_of 1 with CE.E_lit (Lit_atom "true") -> () | _ -> Alcotest.fail "C_bool true -> true");
  (match body_of 2 with CE.E_lit (Lit_atom "false") -> () | _ -> Alcotest.fail "C_bool false -> false");
  (match body_of 3 with CE.E_lit (Lit_integer "65") -> () | _ -> Alcotest.fail "C_char (Char.code 'A') -> 65")

let test_seq () =
  let m : fstar_module = { m_name = ["Test";"Seq"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "go"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "unit")))); ld_add_unit = true
      ; ld_body = E_seq (E_app (E_name (["FStar";"IO"], "print_string"), [E_const (C_string "a")]), E_const C_unit) }]) ] } in
  let cerl = translate_module m in
  let rec has_seq = function CE.E_seq _ -> true | CE.E_fun (_, b) -> has_seq b | _ -> false in
  Alcotest.(check bool) "has E_seq" true (has_seq (List.hd cerl.CE.mod_defs).CE.fd_body)

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "translate_basic"
    [ "basic",
        [ Alcotest.test_case "const 42" `Quick test_const_42
        ; Alcotest.test_case "add function" `Quick test_add
        ; Alcotest.test_case "add emits call" `Quick test_add_emits_call
        ; Alcotest.test_case "add module valid" `Quick test_add_erlc ]
    ; "recursion",
        [ Alcotest.test_case "factorial structure" `Quick test_factorial_structure
        ; Alcotest.test_case "factorial emits" `Quick test_factorial_emits_valid ]
    ; "control", [ Alcotest.test_case "if without else" `Quick test_if_no_else ]
    ; "coerce", [ Alcotest.test_case "coerce is identity" `Quick test_coerce_identity ]
    ; "constants", [ Alcotest.test_case "unit, bool, char" `Quick test_const_misc ]
    ; "seq", [ Alcotest.test_case "E_seq translation" `Quick test_seq ]
    ]
