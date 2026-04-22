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

let const_misc_module : fstar_module =
  { m_name = ["Test"; "ConstMisc"]; m_deps = []; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "get_unit"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "unit")))); ld_add_unit = true; ld_body = E_const C_unit }
          ; { ld_name = "get_true"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "bool")))); ld_add_unit = true; ld_body = E_const (C_bool true) }
          ; { ld_name = "get_false"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "bool")))); ld_add_unit = true; ld_body = E_const (C_bool false) }
          ; { ld_name = "get_char"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = true; ld_body = E_const (C_char 'A') }
          ]) ] }

let test_const_misc () =
  let cerl = translate_module const_misc_module in
  Alcotest.(check int) "four defs" 4 (List.length cerl.CE.mod_defs);
  let body_of n = match (List.nth cerl.CE.mod_defs n).CE.fd_body with CE.E_fun (_, inner) -> inner | other -> other in
  (match body_of 0 with CE.E_lit (Lit_atom "ok") -> () | _ -> Alcotest.fail "C_unit -> ok");
  (match body_of 1 with CE.E_lit (Lit_atom "true") -> () | _ -> Alcotest.fail "C_bool true -> true");
  (match body_of 2 with CE.E_lit (Lit_atom "false") -> () | _ -> Alcotest.fail "C_bool false -> false");
  (match body_of 3 with CE.E_lit (Lit_integer "65") -> () | _ -> Alcotest.fail "C_char 'A' -> 65")

let local_let_module : fstar_module =
  { m_name = ["Test"; "LocalLet"]; m_deps = []; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "use_nonrec"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = true
            ; ld_body = E_let ((NonRec, [{ ld_name = "x"; ld_tysc = None; ld_add_unit = false; ld_body = E_const (C_int "42") }]), E_var "x") } ])
      ; MI_let (NonRec,
          [ { ld_name = "use_rec"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
            ; ld_body = E_fun ([{ b_name = "n"; b_ty = Ty_named ([], (["Prims"], "int")) }],
                E_let ((Rec, [{ ld_name = "loop"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
                  ; ld_body = E_fun ([{ b_name = "m"; b_ty = Ty_named ([], (["Prims"], "int")) }],
                      E_if (E_app (E_name (["Prims"], "op_Equality"), [E_var "m"; E_const (C_int "0")]), E_const (C_int "0"),
                        Some (E_app (E_name (["Test";"LocalLet"], "loop"), [E_app (E_name (["Prims"], "op_Subtraction"), [E_var "m"; E_const (C_int "1")])])))) }]),
                  E_app (E_name (["Test";"LocalLet"], "loop"), [E_var "n"]))) } ]) ] }

let rec find_local_let = function
  | CE.E_let (names, rhs, body) -> Some (names, rhs, body)
  | CE.E_fun (_, body) -> find_local_let body
  | CE.E_letrec (_, body) -> find_local_let body
  | CE.E_case (_, clauses) -> List.fold_left (fun acc cl -> match acc with Some _ -> acc | None -> find_local_let cl.CE.cl_body) None clauses
  | _ -> None

let rec find_local_letrec = function
  | CE.E_letrec _ -> true | CE.E_fun (_, body) -> find_local_letrec body
  | CE.E_let (_, _, body) -> find_local_letrec body | _ -> false

let test_local_let () =
  let cerl = translate_module local_let_module in
  let nonrec_def = List.hd cerl.CE.mod_defs in
  let rec_def = List.nth cerl.CE.mod_defs 1 in
  (match find_local_let nonrec_def.CE.fd_body with
   | Some ([_], _, _) -> () | _ -> Alcotest.fail "NonRec should produce CE.E_let");
  Alcotest.(check bool) "Rec produces letrec" true (find_local_letrec rec_def.CE.fd_body)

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

let test_app_edges () =
  let cerl = translate_module app_edges_module in
  Alcotest.(check bool) "partial -> fun(call)" true (is_fun_wrapping_call (List.nth cerl.CE.mod_defs 0).CE.fd_body);
  Alcotest.(check bool) "over -> apply(call)" true (is_apply_wrapping_call (List.nth cerl.CE.mod_defs 1).CE.fd_body);
  Alcotest.(check bool) "var callee -> apply" true (has_var_apply (List.nth cerl.CE.mod_defs 2).CE.fd_body)

let bare_builtin_module : fstar_module =
  { m_name = ["Test"; "BareBuiltin"]; m_deps = []; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "get_add"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")),
                Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int"))))))
            ; ld_add_unit = true; ld_body = E_name (["Prims"], "op_Addition") } ]) ] }

let test_bare_builtin_eta () =
  let cerl = translate_module bare_builtin_module in
  let def = List.hd cerl.CE.mod_defs in
  match def.CE.fd_body with
  | CE.E_fun ([_unit], CE.E_fun ([a; b], CE.E_call (
      CE.E_lit (Lit_atom m), CE.E_lit (Lit_atom f), [CE.E_var a'; CE.E_var b']))) ->
    check_string "mod" "erlang" m; check_string "fun" "+" f;
    check_string "a" a a'; check_string "b" b b'
  | _ -> Alcotest.fail "expected fun(_) -> fun(A,B) -> call erlang:+(A,B)"

let color_module : fstar_module =
  let cp = (["Test"; "Color"], "color") in let it = Ty_named ([], (["Prims"], "int")) in
  { m_name = ["Test"; "Color"]; m_deps = []; m_body =
      [ MI_type [("color", [], Some (TD_variant [("Red",[]); ("Green",[]); ("Blue",[]); ("Rgb",[it;it;it])]))]
      ; MI_let (NonRec, [{ ld_name = "color_code"; ld_tysc = Some ([], Ty_fun (Ty_named ([], cp), Ty_fun (it, it))); ld_add_unit = false
          ; ld_body = E_fun ([{ b_name = "c"; b_ty = Ty_named ([], cp) }; { b_name = "default"; b_ty = it }],
              E_match (E_tuple [E_var "c"; E_var "default"],
                [ (P_tuple [P_ctor ((["Test";"Color"], "Red"), []); P_wild], None, E_const (C_int "0"))
                ; (P_tuple [P_ctor ((["Test";"Color"], "Green"), []); P_const (C_int "0")], None, E_const (C_int "1"))
                ; (P_tuple [P_ctor ((["Test";"Color"], "Rgb"), [P_var "r"; P_wild; P_wild]); P_wild], None, E_var "r")
                ; (P_tuple [P_wild; P_var "d"], None, E_var "d") ])) }])
      ; MI_let (NonRec, [{ ld_name = "make_red"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], cp))); ld_add_unit = true
          ; ld_body = E_ctor ((["Test";"Color"], "Red"), []) }])
      ; MI_let (NonRec, [{ ld_name = "make_rgb"; ld_tysc = Some ([], Ty_fun (it, Ty_fun (it, Ty_fun (it, Ty_named ([], cp))))); ld_add_unit = false
          ; ld_body = E_fun ([{ b_name = "r"; b_ty = it }; { b_name = "g"; b_ty = it }; { b_name = "b"; b_ty = it }],
              E_ctor ((["Test";"Color"], "Rgb"), [E_var "r"; E_var "g"; E_var "b"])) }]) ] }

let test_custom_adt () =
  let cerl = translate_module color_module in
  let code_def = List.hd cerl.CE.mod_defs in
  let red_def = List.nth cerl.CE.mod_defs 1 in
  let rgb_def = List.nth cerl.CE.mod_defs 2 in
  (match find_case code_def.CE.fd_body with
   | Some clauses ->
     Alcotest.(check int) "four clauses" 4 (List.length clauses);
     (match (List.hd clauses).CE.cl_pats with [CE.Pat_tuple (CE.Pat_lit (Lit_atom "Red") :: _)] -> () | _ -> Alcotest.fail "Red -> atom pat");
     (* Rgb pattern is nested: {{'Rgb', R, _, _}, _} — the ctor becomes a tuple inside the outer tuple *)
     (match (List.nth clauses 2).CE.cl_pats with
      | [CE.Pat_tuple [CE.Pat_tuple (CE.Pat_lit (Lit_atom "Rgb") :: args); _]] ->
        Alcotest.(check int) "Rgb 3 sub-pats" 3 (List.length args)
      | _ -> Alcotest.fail "Rgb -> nested tuple pat")
   | None -> Alcotest.fail "expected case");
  let rec find_atom = function CE.E_lit (Lit_atom "Red") -> true | CE.E_fun (_, b) -> find_atom b | _ -> false in
  Alcotest.(check bool) "Red -> atom" true (find_atom red_def.CE.fd_body);
  let rec find_tup = function CE.E_tuple (CE.E_lit (Lit_atom "Rgb") :: a) -> List.length a = 3 | CE.E_fun (_, b) -> find_tup b | _ -> false in
  Alcotest.(check bool) "Rgb -> tagged tuple" true (find_tup rgb_def.CE.fd_body)

let test_seq () =
  let m : fstar_module = { m_name = ["Test";"Seq"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "go"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "unit")))); ld_add_unit = true
      ; ld_body = E_seq (E_app (E_name (["FStar";"IO"], "print_string"), [E_const (C_string "a")]), E_const C_unit) }]) ] } in
  let cerl = translate_module m in
  let rec has_seq = function CE.E_seq _ -> true | CE.E_fun (_, b) -> has_seq b | _ -> false in
  Alcotest.(check bool) "has E_seq" true (has_seq (List.hd cerl.CE.mod_defs).CE.fd_body)

let test_option_native () =
  let m : fstar_module = { m_name = ["Test";"Opt"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "wrap"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "option")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_ctor ((["FStar";"Pervasives";"Native"], "Some"), [E_var "x"])) }])
    ; MI_let (NonRec, [{ ld_name = "none_val"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "option")))); ld_add_unit = true
      ; ld_body = E_ctor ((["FStar";"Pervasives";"Native"], "None"), []) }])
    ; MI_let (NonRec, [{ ld_name = "unwrap"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "option")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "o"; b_ty = Ty_named ([], (["Prims"], "option")) }],
          E_match (E_var "o",
            [ (P_ctor ((["FStar";"Pervasives";"Native"], "Some"), [P_var "x"]), None, E_var "x")
            ; (P_ctor ((["FStar";"Pervasives";"Native"], "None"), []), None, E_const (C_int "0"))
            ])) }]) ] } in
  let cerl = translate_module m in
  let text = emit cerl in
  Alcotest.(check bool) "has some" true (contains text "'some'");
  Alcotest.(check bool) "has none" true (contains text "'none'")

let test_list_native () =
  let m : fstar_module = { m_name = ["Test";"LN"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "mk"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "list")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_ctor ((["FStar";"Pervasives";"Native"], "Cons"),
            [E_var "x"; E_ctor ((["FStar";"Pervasives";"Native"], "Nil"), [])])) }]) ] } in
  let cerl = translate_module m in
  let text = emit cerl in
  (* Should produce [X | []] — same as Prims.Cons/Nil *)
  Alcotest.(check bool) "has cons" true (contains text "[");
  Alcotest.(check bool) "has nil" true (contains text "[]")

let test_remote_call () =
  let m : fstar_module = { m_name = ["Test";"Remote"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "call_other"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_app (E_name (["Other";"Module"], "foo"), [E_var "x"])) }]) ] } in
  let cerl = translate_module m in
  let text = emit cerl in
  Alcotest.(check bool) "remote module" true (contains text "'other_module'");
  Alcotest.(check bool) "remote fun" true (contains text "'foo'")

let test_const_patterns () =
  let m : fstar_module = { m_name = ["Test";"ConstPat"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "classify"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "string")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_match (E_var "x",
            [ (P_const (C_bool true), None, E_const (C_string "yes"))
            ; (P_const C_unit, None, E_const (C_string "unit"))
            ; (P_const (C_string "hello"), None, E_const (C_string "greeting"))
            ; (P_const (C_char 'Z'), None, E_const (C_string "z"))
            ; (P_wild, None, E_const (C_string "other"))
            ])) }]) ] } in
  let cerl = translate_module m in
  match find_case (List.hd cerl.CE.mod_defs).CE.fd_body with
  | Some clauses ->
    Alcotest.(check int) "five clauses" 5 (List.length clauses);
    (match (List.hd clauses).CE.cl_pats with [CE.Pat_lit (Lit_atom "true")] -> () | _ -> Alcotest.fail "bool pat");
    (match (List.nth clauses 1).CE.cl_pats with [CE.Pat_lit (Lit_atom "ok")] -> () | _ -> Alcotest.fail "unit pat");
    (match (List.nth clauses 2).CE.cl_pats with [CE.Pat_lit (Lit_string "hello")] -> () | _ -> Alcotest.fail "string pat");
    (match (List.nth clauses 3).CE.cl_pats with [CE.Pat_lit (Lit_integer "90")] -> () | _ -> Alcotest.fail "char pat")
  | None -> Alcotest.fail "expected case"

let test_match_guard () =
  let m : fstar_module = { m_name = ["Test";"Guard"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "guarded"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_match (E_var "x",
            [ (P_var "n", Some (E_app (E_name (["Prims"], "op_GreaterThan"), [E_var "n"; E_const (C_int "0")])), E_var "n")
            ; (P_wild, None, E_const (C_int "0"))
            ])) }]) ] } in
  let cerl = translate_module m in
  match find_case (List.hd cerl.CE.mod_defs).CE.fd_body with
  | Some clauses ->
    (match (List.hd clauses).CE.cl_guard with
     | CE.E_lit (Lit_atom "true") -> Alcotest.fail "guard should not be trivial 'true'"
     | _ -> ())
  | None -> Alcotest.fail "expected case"

let test_record_pattern () =
  let m : fstar_module = { m_name = ["Test";"RecPat"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "match_rec"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "r"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_match (E_var "r",
            [ (P_record [("x", P_var "v")], None, E_var "v")
            ; (P_wild, None, E_const (C_int "0"))
            ])) }]) ] } in
  let cerl = translate_module m in
  match find_case (List.hd cerl.CE.mod_defs).CE.fd_body with
  | Some clauses ->
    (match (List.hd clauses).CE.cl_pats with
     | [CE.Pat_wildcard] -> ()
     | _ -> Alcotest.fail "P_record should produce Pat_wildcard fallback")
  | None -> Alcotest.fail "expected case"

(* Covers L165,180-181: local letrec where def has no type annotation → count_lambdas *)
let test_letrec_no_tysc () =
  let m : fstar_module = { m_name = ["Test";"NoTyscRec"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "go"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "n"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_let ((Rec, [{ ld_name = "loop"; ld_tysc = None; ld_add_unit = false
            ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
                E_if (E_app (E_name (["Prims"], "op_Equality"), [E_var "x"; E_const (C_int "0")]),
                  E_const (C_int "0"),
                  Some (E_app (E_name (["Test";"NoTyscRec"], "loop"),
                    [E_app (E_name (["Prims"], "op_Subtraction"), [E_var "x"; E_const (C_int "1")])])))) }]),
            E_app (E_name (["Test";"NoTyscRec"], "loop"), [E_var "n"]))) }]) ] } in
  let cerl = translate_module m in
  let def = List.hd cerl.CE.mod_defs in
  (* The letrec def should have arity 1 (inferred from count_lambdas) *)
  Alcotest.(check bool) "has letrec" true (find_local_letrec def.CE.fd_body)

(* Covers L46: register_ctors with TD_record — no variant, should not crash *)
let test_type_record_body () =
  let m : fstar_module = { m_name = ["Test";"Rec"]; m_deps = []; m_body =
    [ MI_type [("point", [], Some (TD_record [("x", Ty_named ([], (["Prims"], "int"))); ("y", Ty_named ([], (["Prims"], "int")))]))]
    ; MI_let (NonRec, [{ ld_name = "origin"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Test";"Rec"], "point")))); ld_add_unit = true
      ; ld_body = E_record [("x", E_const (C_int "0")); ("y", E_const (C_int "0"))] }]) ] } in
  let cerl = translate_module m in
  Alcotest.(check int) "one def" 1 (List.length cerl.CE.mod_defs)

(* Covers L60: register_fun_arity with tysc=None, L391: count_lambdas fallback, L398: non-fun body wrap *)
let test_no_tysc () =
  let m : fstar_module = { m_name = ["Test";"NoTy"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "val42"; ld_tysc = None; ld_add_unit = false
      ; ld_body = E_const (C_int "42") }]) ] } in
  let cerl = translate_module m in
  let def = List.hd cerl.CE.mod_defs in
  (* No type annotation + non-fun body → arity 0, wrapped in fun() *)
  Alcotest.(check int) "arity 0" 0 def.CE.fd_name.fn_arity;
  match def.CE.fd_body with
  | CE.E_fun ([], _) -> ()
  | _ -> Alcotest.fail "bare constant should be wrapped in fun()"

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

(* Covers L264: lambda collapse — nested E_fun flattened *)
let test_nested_lambda () =
  let m : fstar_module = { m_name = ["Test";"Nested"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "add"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")),
        Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int"))))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_fun ([{ b_name = "y"; b_ty = Ty_named ([], (["Prims"], "int")) }],
            E_app (E_name (["Prims"], "op_Addition"), [E_var "x"; E_var "y"]))) }]) ] } in
  let cerl = translate_module m in
  let def = List.hd cerl.CE.mod_defs in
  (* Nested fun(X) -> fun(Y) -> ... should collapse to fun(X, Y) -> ... *)
  match def.CE.fd_body with
  | CE.E_fun (args, CE.E_call _) -> Alcotest.(check int) "collapsed to 2 args" 2 (List.length args)
  | _ -> Alcotest.fail "expected collapsed E_fun with 2 args"

(* Covers L297: C_bool pattern — both true and false *)
let test_bool_pattern () =
  let m : fstar_module = { m_name = ["Test";"BoolPat"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "to_int"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "bool")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "b"; b_ty = Ty_named ([], (["Prims"], "bool")) }],
          E_match (E_var "b",
            [ (P_const (C_bool true), None, E_const (C_int "1"))
            ; (P_const (C_bool false), None, E_const (C_int "0"))
            ])) }]) ] } in
  let cerl = translate_module m in
  match find_case (List.hd cerl.CE.mod_defs).CE.fd_body with
  | Some [t_cl; f_cl] ->
    (match t_cl.CE.cl_pats with [CE.Pat_lit (Lit_atom "true")] -> () | _ -> Alcotest.fail "true pat");
    (match f_cl.CE.cl_pats with [CE.Pat_lit (Lit_atom "false")] -> () | _ -> Alcotest.fail "false pat")
  | _ -> Alcotest.fail "expected 2 clauses"

(* Top-level value binding + a function that references it.
   Regression for: references to top-level values (arity 0, no add_unit)
   were emitted as [E_fname value/0] — a function reference — so calling
   the outer function would return a function value instead of the stored
   data. Correct translation auto-applies the zero-arity fundef. *)
let value_ref_module : fstar_module =
  { m_name = ["Test"; "ValueRef"]
  ; m_deps = []
  ; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "the_answer"
            ; ld_tysc = Some ([], Ty_named ([], (["Prims"], "int")))
            ; ld_add_unit = false
            ; ld_body = E_const (C_int "42")
            }
          ])
      ; MI_let (NonRec,
          [ { ld_name = "get_it"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")),
                                    Ty_named ([], (["Prims"], "int"))))
            ; ld_add_unit = true
            ; ld_body = E_name (["Test"; "ValueRef"], "the_answer")
            }
          ])
      ]
  }

let test_value_binding_auto_apply () =
  let cerl = translate_module value_ref_module in
  Alcotest.(check int) "two defs" 2 (List.length cerl.CE.mod_defs);
  let get_it =
    List.find (fun d -> d.CE.fd_name.fn_name = "get_it") cerl.CE.mod_defs
  in
  let inner = match get_it.CE.fd_body with
    | CE.E_fun (_, inner) -> inner
    | other -> other
  in
  match inner with
  | CE.E_apply (CE.E_fname { fn_name = "the_answer"; fn_arity = 0 }, []) -> ()
  | CE.E_fname { fn_name = "the_answer"; _ } ->
    Alcotest.fail
      "value-binding reference emitted as bare E_fname — would return a \
       function reference at runtime instead of the stored value"
  | _ -> Alcotest.fail "unexpected translation of value-binding reference"

(* Cross-module reference to a top-level value binding must emit a bare
   remote call with no args. Eta-wrapping it in [fun () -> call mod:fn()]
   would reintroduce the thunk bug across module boundaries: callers would
   receive a function value, not the stored constant. *)
let test_value_binding_cross_module () =
  (* Producer declares [the_const : int = 42]. We only translate the
     consumer — the consumer has no visibility into the producer's
     env, so it must rely on [get_arity env path 0] returning 0 and
     treat that as "this is a value binding" for cross-module references. *)
  let consumer : fstar_module =
    { m_name = ["Test"; "ConsumerOfConst"]
    ; m_deps = ["Test.ProducerOfConst"]
    ; m_body =
        [ MI_let (NonRec,
            [ { ld_name = "use_it"
              ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")),
                                      Ty_named ([], (["Prims"], "int"))))
              ; ld_add_unit = true
              ; ld_body = E_name (["Test"; "ProducerOfConst"], "the_const")
              }
            ])
        ]
    }
  in
  let cerl = translate_module consumer in
  let use_it =
    List.find (fun d -> d.CE.fd_name.fn_name = "use_it") cerl.CE.mod_defs
  in
  let inner = match use_it.CE.fd_body with
    | CE.E_fun (_, inner) -> inner
    | other -> other
  in
  match inner with
  | CE.E_call (CE.E_lit (Lit_atom m),
               CE.E_lit (Lit_atom f),
               []) ->
    check_string "producer module" "test_producerofconst" m;
    check_string "value name" "the_const" f
  | CE.E_fun ([], CE.E_call _) ->
    Alcotest.fail
      "cross-module value-binding reference was eta-wrapped in a \
       zero-arg fun — would return a function reference, not the value"
  | CE.E_fun (_ :: _, _) ->
    Alcotest.fail
      "cross-module value-binding reference was eta-wrapped in a fun \
       with binders — should be a bare remote call"
  | _ -> Alcotest.fail "unexpected translation of cross-module value-binding"

(* Tuple return in a top-level def must emit a Core Erlang E_tuple,
   so Erlang callers get a proper {A, B} tuple. Covers the integration
   path used by modules like [CiHealth.accumulate_success]. *)
let test_tuple_return () =
  let int_ty = Ty_named ([], (["Prims"], "int")) in
  let m : fstar_module = { m_name = ["Test";"Tup"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "pair"
      ; ld_tysc = Some ([], Ty_fun (int_ty, Ty_fun (int_ty, Ty_tuple [int_ty; int_ty])))
      ; ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = int_ty }
                         ; { b_name = "y"; b_ty = int_ty }],
          E_tuple [E_var "x"; E_var "y"]) }]) ] } in
  let cerl = translate_module m in
  let def = List.hd cerl.CE.mod_defs in
  Alcotest.(check int) "arity 2" 2 def.CE.fd_name.fn_arity;
  match def.CE.fd_body with
  | CE.E_fun ([x; y], CE.E_tuple [CE.E_var x'; CE.E_var y']) ->
    check_string "x" x x'; check_string "y" y y'
  | _ -> Alcotest.fail "expected fun(X,Y) -> {X, Y}"

(* Covers L422: MI_exn silently dropped *)
let test_mi_exn () =
  let m : fstar_module = { m_name = ["Test";"Exn"]; m_deps = []; m_body =
    [ MI_exn ("MyError", [Ty_named ([], (["Prims"], "string"))])
    ; MI_let (NonRec, [{ ld_name = "f"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "unit")))); ld_add_unit = true
      ; ld_body = E_const C_unit }]) ] } in
  let cerl = translate_module m in
  (* MI_exn should be silently dropped, leaving only the let def *)
  Alcotest.(check int) "one def (exn dropped)" 1 (List.length cerl.CE.mod_defs)

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "translate"
    [ "basic",
        [ Alcotest.test_case "const 42" `Quick test_const_42
        ; Alcotest.test_case "add function" `Quick test_add
        ; Alcotest.test_case "add emits call" `Quick test_add_emits_call
        ; Alcotest.test_case "add module valid" `Quick test_add_erlc ]
    ; "adt", [ Alcotest.test_case "option patterns" `Quick test_option_pattern ]
    ; "recursion",
        [ Alcotest.test_case "factorial structure" `Quick test_factorial_structure
        ; Alcotest.test_case "factorial emits" `Quick test_factorial_emits_valid ]
    ; "boolean",
        [ Alcotest.test_case "short-circuit &&" `Quick test_bool_short_circuit_and
        ; Alcotest.test_case "short-circuit ||" `Quick test_bool_short_circuit_or
        ; Alcotest.test_case "|| bare reference" `Quick test_or_bare_ref ]
    ; "control", [ Alcotest.test_case "if without else" `Quick test_if_no_else ]
    ; "records", [ Alcotest.test_case "record construction and projection" `Quick test_record_construction ]
    ; "coerce", [ Alcotest.test_case "coerce is identity" `Quick test_coerce_identity ]
    ; "lists", [ Alcotest.test_case "list constructors and patterns" `Quick test_list_constructor ]
    ; "constants", [ Alcotest.test_case "unit, bool, char" `Quick test_const_misc ]
    ; "local_let", [ Alcotest.test_case "NonRec and Rec" `Quick test_local_let ]
    ; "application", [ Alcotest.test_case "partial/over/var callee" `Quick test_app_edges ]
    ; "builtins", [ Alcotest.test_case "bare builtin eta" `Quick test_bare_builtin_eta ]
    ; "custom_adt", [ Alcotest.test_case "constructors and patterns" `Quick test_custom_adt ]
    ; "seq", [ Alcotest.test_case "E_seq translation" `Quick test_seq ]
    ; "option_native", [ Alcotest.test_case "Some/None ctors and patterns" `Quick test_option_native ]
    ; "list_native", [ Alcotest.test_case "FStar.Pervasives.Native list ctors" `Quick test_list_native ]
    ; "remote_call", [ Alcotest.test_case "cross-module function call" `Quick test_remote_call ]
    ; "const_patterns", [ Alcotest.test_case "constant patterns" `Quick test_const_patterns ]
    ; "match_guard", [ Alcotest.test_case "match with guard" `Quick test_match_guard ]
    ; "record_pattern", [ Alcotest.test_case "P_record wildcard fallback" `Quick test_record_pattern ]
    ; "letrec_no_tysc", [ Alcotest.test_case "local letrec without type annotation" `Quick test_letrec_no_tysc ]
    ; "edge_cases",
        [ Alcotest.test_case "type with record body" `Quick test_type_record_body
        ; Alcotest.test_case "def without type annotation" `Quick test_no_tysc
        ; Alcotest.test_case "bare local function ref" `Quick test_bare_local_ref
        ; Alcotest.test_case "bare remote function ref" `Quick test_bare_remote_ref
        ; Alcotest.test_case "partial && application" `Quick test_partial_and
        ; Alcotest.test_case "nested lambda collapse" `Quick test_nested_lambda
        ; Alcotest.test_case "bool pattern" `Quick test_bool_pattern
        ; Alcotest.test_case "MI_exn silently dropped" `Quick test_mi_exn
        ; Alcotest.test_case "tuple return" `Quick test_tuple_return
        ]
    ; "value_bindings",
        [ Alcotest.test_case "top-level value reference auto-applies"
            `Quick test_value_binding_auto_apply
        ; Alcotest.test_case "cross-module value reference auto-applies"
            `Quick test_value_binding_cross_module ]
    ]
