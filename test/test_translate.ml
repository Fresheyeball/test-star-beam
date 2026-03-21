(** Tests for the F* AST → Core Erlang translator.
    Strategy: construct Fstar_ast values, translate, check structure. *)

open Fstar_beam.Fstar_ast
open Fstar_beam.Translate

module CE = Fstar_beam.Core_erlang

(* ── Helpers ─────────────────────────────────────────────────── *)

let check_string = Alcotest.check Alcotest.string

let emit m = Fstar_beam.Emit.emit_module m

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

(** Recursively search for a case expression in the AST *)
let rec has_case = function
  | CE.E_case _ -> true
  | CE.E_fun (_, body) -> has_case body
  | CE.E_let (_, _, body) -> has_case body
  | CE.E_letrec (_, body) -> has_case body
  | CE.E_seq (_, body) -> has_case body
  | _ -> false

(** Extract clauses from the first case expression found *)
let rec find_case = function
  | CE.E_case (_, clauses) -> Some clauses
  | CE.E_fun (_, body) -> find_case body
  | CE.E_let (_, _, body) -> find_case body
  | CE.E_letrec (_, body) -> find_case body
  | _ -> None

let find_case_pats expr =
  match find_case expr with
  | Some clauses -> Some (List.map (fun c -> c.CE.cl_pats) clauses)
  | None -> None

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

let record_module : fstar_module =
  { m_name = ["Test"; "Record"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "make_point"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")),
                                    Ty_fun (Ty_named ([], (["Prims"], "int")),
                                      Ty_named ([], (["Test";"Record"], "point")))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }
                ; { b_name = "y"; b_ty = Ty_named ([], (["Prims"], "int")) }
                ],
                E_record [("x", E_var "x"); ("y", E_var "y")])
            }
          ; { ld_name = "get_x"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Test";"Record"], "point")),
                                    Ty_named ([], (["Prims"], "int"))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "p"; b_ty = Ty_named ([], (["Test";"Record"], "point")) } ],
                E_proj (E_var "p", "x"))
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

let test_option_pattern () =
  let cerl = translate_module option_module in
  let def = List.hd cerl.CE.mod_defs in
  check_string "fun name" "get_or_default" def.CE.fd_name.fn_name;
  Alcotest.(check bool) "has case" true (has_case def.CE.fd_body);
  (* Verify the case has correct pattern structure *)
  match find_case_pats def.CE.fd_body with
  | Some pats ->
    Alcotest.(check int) "two clauses" 2 (List.length pats);
    (* First clause should match {some, X} tuple pattern *)
    begin match List.hd pats with
    | [CE.Pat_tuple (CE.Pat_lit (Lit_atom tag) :: _)] ->
      check_string "Some tag" "Some" tag
    | _ -> Alcotest.fail "expected tuple pattern with atom tag for Some"
    end
  | None -> Alcotest.fail "expected case expression in body"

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

let test_if_no_else () =
  let cerl = translate_module if_no_else_module in
  let def = List.hd cerl.CE.mod_defs in
  Alcotest.(check bool) "has case" true (has_case def.CE.fd_body);
  (* The false branch should produce 'ok' *)
  let text = emit cerl in
  Alcotest.(check bool) "contains ok default" true (contains text "'ok'")

let test_record_construction () =
  let cerl = translate_module record_module in
  let text = emit cerl in
  (* Record construction should call maps:from_list *)
  Alcotest.(check bool) "maps:from_list" true (contains text "'maps'");
  (* Projection should call maps:get *)
  Alcotest.(check bool) "maps:get" true (contains text "'get'")

let test_coerce_identity () =
  let cerl = translate_module coerce_module in
  let def = List.hd cerl.CE.mod_defs in
  match def.CE.fd_body with
  | CE.E_fun ([_], CE.E_var _) -> () (* coerce should be stripped *)
  | _ -> Alcotest.fail "expected coerce to be identity (fun(X) -> X)"

(** Module that constructs and pattern-matches on lists *)
let list_module : fstar_module =
  { m_name = ["Test"; "Lists"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "head_or_zero"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "list")),
                                    Ty_named ([], (["Prims"], "int"))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "xs"; b_ty = Ty_named ([], (["Prims"], "list")) } ],
                E_match (E_var "xs",
                  [ (P_ctor ((["Prims"], "Cons"), [P_var "h"; P_wild]), None, E_var "h")
                  ; (P_ctor ((["Prims"], "Nil"), []), None, E_const (C_int "0"))
                  ]))
            }
          ])
      ; MI_let (NonRec,
          [ { ld_name = "singleton"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")),
                                    Ty_named ([], (["Prims"], "list"))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) } ],
                E_ctor ((["Prims"], "Cons"),
                  [E_var "x"; E_ctor ((["Prims"], "Nil"), [])]))
            }
          ])
      ]
  }

let test_list_constructor () =
  let cerl = translate_module list_module in
  Alcotest.(check int) "two defs" 2 (List.length cerl.CE.mod_defs);
  let head_def = List.hd cerl.CE.mod_defs in
  let singleton_def = List.nth cerl.CE.mod_defs 1 in
  (* head_or_zero should have a case with Cons pattern = [H | _] *)
  (match find_case head_def.CE.fd_body with
   | Some [cons_cl; nil_cl] ->
     (* Cons pattern should be Pat_cons *)
     (match cons_cl.CE.cl_pats with
      | [CE.Pat_cons (CE.Pat_var _, CE.Pat_wildcard)] -> ()
      | _ -> Alcotest.fail "Cons pattern should be [H | _]");
     (* Nil pattern should be Lit_nil *)
     (match nil_cl.CE.cl_pats with
      | [CE.Pat_lit Lit_nil] -> ()
      | _ -> Alcotest.fail "Nil pattern should be []")
   | _ -> Alcotest.fail "expected case with two clauses");
  (* singleton should construct [X | []] via E_cons *)
  let rec find_cons = function
    | CE.E_cons _ -> true
    | CE.E_fun (_, body) -> find_cons body
    | CE.E_let (_, _, body) -> find_cons body
    | _ -> false
  in
  Alcotest.(check bool) "singleton has cons" true (find_cons singleton_def.CE.fd_body)

(** Module exercising C_unit, C_bool true, C_bool false, C_char 'A' *)
let const_misc_module : fstar_module =
  { m_name = ["Test"; "ConstMisc"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "get_unit"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "unit"))))
            ; ld_add_unit = true
            ; ld_body = E_const C_unit
            }
          ; { ld_name = "get_true"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "bool"))))
            ; ld_add_unit = true
            ; ld_body = E_const (C_bool true)
            }
          ; { ld_name = "get_false"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "bool"))))
            ; ld_add_unit = true
            ; ld_body = E_const (C_bool false)
            }
          ; { ld_name = "get_char"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "int"))))
            ; ld_add_unit = true
            ; ld_body = E_const (C_char 'A')
            }
          ])
      ]
  }

let test_const_misc () =
  let cerl = translate_module const_misc_module in
  Alcotest.(check int) "four defs" 4 (List.length cerl.CE.mod_defs);
  let body_of n = match (List.nth cerl.CE.mod_defs n).CE.fd_body with
    | CE.E_fun (_, inner) -> inner
    | other -> other
  in
  (* C_unit → E_lit (Lit_atom "ok") *)
  (match body_of 0 with
   | CE.E_lit (Lit_atom "ok") -> ()
   | _ -> Alcotest.fail "C_unit should translate to E_lit (Lit_atom \"ok\")");
  (* C_bool true → E_lit (Lit_atom "true") *)
  (match body_of 1 with
   | CE.E_lit (Lit_atom "true") -> ()
   | _ -> Alcotest.fail "C_bool true should translate to E_lit (Lit_atom \"true\")");
  (* C_bool false → E_lit (Lit_atom "false") *)
  (match body_of 2 with
   | CE.E_lit (Lit_atom "false") -> ()
   | _ -> Alcotest.fail "C_bool false should translate to E_lit (Lit_atom \"false\")");
  (* C_char 'A' → E_lit (Lit_integer "65") *)
  (match body_of 3 with
   | CE.E_lit (Lit_integer "65") -> ()
   | _ -> Alcotest.fail "C_char 'A' should translate to E_lit (Lit_integer \"65\")")

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "translate"
    [ "basic",
        [ Alcotest.test_case "const 42" `Quick test_const_42
        ; Alcotest.test_case "add function" `Quick test_add
        ; Alcotest.test_case "add emits call" `Quick test_add_emits_call
        ; Alcotest.test_case "add module valid" `Quick test_add_erlc
        ]
    ; "adt",
        [ Alcotest.test_case "option patterns" `Quick test_option_pattern ]
    ; "recursion",
        [ Alcotest.test_case "factorial structure" `Quick test_factorial_structure
        ; Alcotest.test_case "factorial emits" `Quick test_factorial_emits_valid
        ]
    ; "boolean",
        [ Alcotest.test_case "short-circuit &&" `Quick test_bool_short_circuit_and
        ; Alcotest.test_case "short-circuit ||" `Quick test_bool_short_circuit_or
        ; Alcotest.test_case "|| bare reference" `Quick test_or_bare_ref
        ]
    ; "control",
        [ Alcotest.test_case "if without else" `Quick test_if_no_else ]
    ; "records",
        [ Alcotest.test_case "record construction and projection" `Quick test_record_construction ]
    ; "coerce",
        [ Alcotest.test_case "coerce is identity" `Quick test_coerce_identity ]
    ; "lists",
        [ Alcotest.test_case "list constructors and patterns" `Quick test_list_constructor ]
    ; "constants",
        [ Alcotest.test_case "unit, bool, char constants" `Quick test_const_misc ]
    ]
