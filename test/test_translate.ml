(** Tests for the F* AST → Core Erlang translator.
    Strategy: construct Fstar_ast values, translate, check structure. *)

open Fstar_beam.Fstar_ast
open Fstar_beam.Translate

module CE = Fstar_beam.Core_erlang

(* ── Helpers ─────────────────────────────────────────────────── *)

let check_string = Alcotest.check Alcotest.string

let emit m = Fstar_beam.Emit.emit_module m

(* ── Test F* modules ─────────────────────────────────────────── *)

(** Simple: module with a constant function returning 42 *)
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

(** Arithmetic: add function *)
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

(** Pattern matching with ADT *)
let option_module : fstar_module =
  { m_name = ["Test"; "Option"]
  ; m_deps = []
  ; m_body =
      [ MI_type
          [ ("option", ["a"],
             Some (TD_variant
               [ ("None", [])
               ; ("Some", [Ty_var "a"])
               ]))
          ]
      ; MI_let (NonRec,
          [ { ld_name = "get_or_default"
            ; ld_tysc = Some (["a"],
                Ty_fun (Ty_named ([Ty_var "a"], (["Test";"Option"], "option")),
                  Ty_fun (Ty_var "a", Ty_var "a")))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "opt"; b_ty = Ty_named ([Ty_var "a"], (["Test";"Option"], "option")) }
                ; { b_name = "def"; b_ty = Ty_var "a" }
                ],
                E_match (E_var "opt",
                  [ (P_ctor ((["Test";"Option"], "Some"), [P_var "x"]), None, E_var "x")
                  ; (P_ctor ((["Test";"Option"], "None"), []), None, E_var "def")
                  ]))
            }
          ])
      ]
  }

(** Recursive function: factorial *)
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

(* ── Tests ───────────────────────────────────────────────────── *)

let test_const_42 () =
  let cerl = translate_module const_42_module in
  check_string "module name" "test_const" cerl.CE.mod_name;
  Alcotest.(check int) "one def" 1 (List.length cerl.CE.mod_defs);
  let def = List.hd cerl.CE.mod_defs in
  check_string "fun name" "forty_two" def.CE.fd_name.fn_name;
  Alcotest.(check int) "arity" 1 def.CE.fd_name.fn_arity

let test_add () =
  let cerl = translate_module add_module in
  check_string "module name" "test_add" cerl.CE.mod_name;
  let def = List.hd cerl.CE.mod_defs in
  check_string "fun name" "add" def.CE.fd_name.fn_name;
  Alcotest.(check int) "arity" 2 def.CE.fd_name.fn_arity;
  (* The body should be a fun with 2 args *)
  match def.CE.fd_body with
  | CE.E_fun (args, _body) ->
    Alcotest.(check int) "fun args" 2 (List.length args)
  | _ -> Alcotest.fail "expected E_fun"

let test_add_emits_call () =
  let cerl = translate_module add_module in
  let text = emit cerl in
  Alcotest.(check bool) "contains erlang:+"
    true (let rec find i =
            if i > String.length text - 3 then false
            else if String.sub text i 3 = "'+'" then true
            else find (i + 1) in find 0)

let test_option_pattern () =
  let cerl = translate_module option_module in
  let def = List.hd cerl.CE.mod_defs in
  check_string "fun name" "get_or_default" def.CE.fd_name.fn_name;
  (* Body should contain a case expression *)
  let rec has_case = function
    | CE.E_case _ -> true
    | CE.E_fun (_, body) -> has_case body
    | CE.E_let (_, _, body) -> has_case body
    | _ -> false
  in
  Alcotest.(check bool) "has case" true (has_case def.CE.fd_body)

let test_factorial_letrec () =
  let cerl = translate_module factorial_module in
  check_string "module name" "test_factorial" cerl.CE.mod_name;
  Alcotest.(check int) "one def" 1 (List.length cerl.CE.mod_defs)

let test_factorial_emits_valid () =
  let cerl = translate_module factorial_module in
  let text = emit cerl in
  Alcotest.(check bool) "non-empty output" true (String.length text > 0);
  Alcotest.(check bool) "has module decl"
    true (String.sub text 0 6 = "module")

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "translate"
    [ "basic",
        [ Alcotest.test_case "const 42" `Quick test_const_42
        ; Alcotest.test_case "add function" `Quick test_add
        ; Alcotest.test_case "add emits call" `Quick test_add_emits_call
        ]
    ; "adt",
        [ Alcotest.test_case "option pattern" `Quick test_option_pattern ]
    ; "recursion",
        [ Alcotest.test_case "factorial structure" `Quick test_factorial_letrec
        ; Alcotest.test_case "factorial emits" `Quick test_factorial_emits_valid
        ]
    ]
