(** Shared test case definitions for BEAM golden tests.
    Used by test_beam.ml (runner) and gen_golden.ml (generator). *)

open Fstar_beam.Fstar_ast

let int_ty = Ty_named ([], (["Prims"], "int"))
let unit_ty = Ty_named ([], (["Prims"], "unit"))

let main_thunk body =
  MI_let (NonRec,
    [{ ld_name = "main"
     ; ld_tysc = Some ([], Ty_fun (unit_ty, unit_ty))
     ; ld_add_unit = true
     ; ld_body = body }])

let print_int_expr e =
  E_app (E_name (["FStar";"IO"], "print_string"),
    [E_app (E_name (["Prims"], "string_of_int"), [e])])

let print_str_expr s =
  E_app (E_name (["FStar";"IO"], "print_string"), [E_const (C_string s)])

let print_nl = print_str_expr "\n"

let defn name ty body =
  MI_let (NonRec,
    [{ ld_name = name; ld_tysc = Some ([], ty)
     ; ld_add_unit = false; ld_body = body }])

let defn_rec name ty body =
  MI_let (Rec,
    [{ ld_name = name; ld_tysc = Some ([], ty)
     ; ld_add_unit = false; ld_body = body }])

(* ── Test case modules ───────────────────────────────────────── *)

let arithmetic_module : fstar_module =
  { m_name = ["Beam";"Arithmetic"]; m_deps = []; m_body =
    [ defn "add" (Ty_fun (int_ty, Ty_fun (int_ty, int_ty)))
        (E_fun ([{ b_name = "x"; b_ty = int_ty }; { b_name = "y"; b_ty = int_ty }],
          E_app (E_name (["Prims"], "op_Addition"), [E_var "x"; E_var "y"])))
    ; main_thunk (E_seq (
        print_int_expr (E_app (E_name (["Beam";"Arithmetic"], "add"),
          [E_const (C_int "17"); E_const (C_int "25")])),
        print_nl))
    ] }

let factorial_module : fstar_module =
  { m_name = ["Beam";"Factorial"]; m_deps = []; m_body =
    [ defn_rec "fac" (Ty_fun (int_ty, int_ty))
        (E_fun ([{ b_name = "n"; b_ty = int_ty }],
          E_if (E_app (E_name (["Prims"], "op_Equality"), [E_var "n"; E_const (C_int "0")]),
            E_const (C_int "1"),
            Some (E_app (E_name (["Prims"], "op_Multiply"),
              [E_var "n"; E_app (E_name (["Beam";"Factorial"], "fac"),
                [E_app (E_name (["Prims"], "op_Subtraction"),
                  [E_var "n"; E_const (C_int "1")])])])))))
    ; main_thunk (E_seq (
        print_int_expr (E_app (E_name (["Beam";"Factorial"], "fac"), [E_const (C_int "10")])),
        print_nl))
    ] }

let boolean_module : fstar_module =
  { m_name = ["Beam";"Boolean"]; m_deps = []; m_body =
    [ main_thunk (E_seq (
        E_app (E_name (["FStar";"IO"], "print_string"),
          [E_if (E_app (E_name (["Prims"], "op_AmpAmp"),
              [E_const (C_bool true); E_const (C_bool false)]),
            E_const (C_string "true"), Some (E_const (C_string "false")))]),
        E_seq (print_nl,
        E_seq (
          E_app (E_name (["FStar";"IO"], "print_string"),
            [E_if (E_app (E_name (["Prims"], "op_BarBar"),
                [E_const (C_bool false); E_const (C_bool true)]),
              E_const (C_string "true"), Some (E_const (C_string "false")))]),
          print_nl))))
    ] }

let adt_module : fstar_module =
  let cp = (["Beam";"Adt"], "color") in
  { m_name = ["Beam";"Adt"]; m_deps = []; m_body =
    [ MI_type [("color", [], Some (TD_variant [("Red",[]); ("Green",[]); ("Blue",[])]))]
    ; defn "to_str" (Ty_fun (Ty_named ([], cp), Ty_named ([], (["Prims"], "string"))))
        (E_fun ([{ b_name = "c"; b_ty = Ty_named ([], cp) }],
          E_match (E_var "c",
            [ (P_ctor ((["Beam";"Adt"], "Red"), []), None, E_const (C_string "red"))
            ; (P_ctor ((["Beam";"Adt"], "Green"), []), None, E_const (C_string "green"))
            ; (P_ctor ((["Beam";"Adt"], "Blue"), []), None, E_const (C_string "blue"))
            ])))
    ; main_thunk (E_seq (
        E_app (E_name (["FStar";"IO"], "print_string"),
          [E_app (E_name (["Beam";"Adt"], "to_str"),
            [E_ctor ((["Beam";"Adt"], "Green"), [])])]),
        print_nl))
    ] }

let lists_module : fstar_module =
  { m_name = ["Beam";"Lists"]; m_deps = []; m_body =
    [ defn "hd_or_zero" (Ty_fun (Ty_named ([], (["Prims"], "list")), int_ty))
        (E_fun ([{ b_name = "xs"; b_ty = Ty_named ([], (["Prims"], "list")) }],
          E_match (E_var "xs",
            [ (P_ctor ((["Prims"], "Cons"), [P_var "h"; P_wild]), None, E_var "h")
            ; (P_ctor ((["Prims"], "Nil"), []), None, E_const (C_int "0"))
            ])))
    ; main_thunk (E_seq (
        print_int_expr (E_app (E_name (["Beam";"Lists"], "hd_or_zero"),
          [E_ctor ((["Prims"], "Cons"),
            [E_const (C_int "42"); E_ctor ((["Prims"], "Nil"), [])])])),
        print_nl))
    ] }

let option_module : fstar_module =
  { m_name = ["Beam";"Option"]; m_deps = []; m_body =
    [ defn "get_or_zero" (Ty_fun (Ty_named ([], (["Prims"], "option")), int_ty))
        (E_fun ([{ b_name = "o"; b_ty = Ty_named ([], (["Prims"], "option")) }],
          E_match (E_var "o",
            [ (P_ctor ((["FStar";"Pervasives";"Native"], "Some"), [P_var "x"]), None, E_var "x")
            ; (P_ctor ((["FStar";"Pervasives";"Native"], "None"), []), None, E_const (C_int "0"))
            ])))
    ; main_thunk
        (E_seq (print_int_expr (E_app (E_name (["Beam";"Option"], "get_or_zero"),
            [E_ctor ((["FStar";"Pervasives";"Native"], "Some"), [E_const (C_int "99")])])),
         E_seq (print_nl,
         E_seq (print_int_expr (E_app (E_name (["Beam";"Option"], "get_or_zero"),
            [E_ctor ((["FStar";"Pervasives";"Native"], "None"), [])])),
         print_nl))))
    ] }

let higher_order_module : fstar_module =
  { m_name = ["Beam";"HigherOrder"]; m_deps = []; m_body =
    [ defn "apply_twice" (Ty_fun (Ty_fun (int_ty, int_ty), Ty_fun (int_ty, int_ty)))
        (E_fun (
          [{ b_name = "f"; b_ty = Ty_fun (int_ty, int_ty) }; { b_name = "x"; b_ty = int_ty }],
          E_app (E_var "f", [E_app (E_var "f", [E_var "x"])])))
    ; defn "incr" (Ty_fun (int_ty, int_ty))
        (E_fun ([{ b_name = "n"; b_ty = int_ty }],
          E_app (E_name (["Prims"], "op_Addition"), [E_var "n"; E_const (C_int "1")])))
    ; main_thunk (E_seq (
        print_int_expr (E_app (E_name (["Beam";"HigherOrder"], "apply_twice"),
          [E_name (["Beam";"HigherOrder"], "incr"); E_const (C_int "5")])),
        print_nl))
    ] }

let local_let_module : fstar_module =
  { m_name = ["Beam";"LocalLet"]; m_deps = []; m_body =
    [ main_thunk
        (E_let ((NonRec,
          [{ ld_name = "x"; ld_tysc = None; ld_add_unit = false; ld_body = E_const (C_int "10") }]),
         E_let ((NonRec,
          [{ ld_name = "y"; ld_tysc = None; ld_add_unit = false
           ; ld_body = E_app (E_name (["Prims"], "op_Multiply"), [E_var "x"; E_const (C_int "3")]) }]),
         E_seq (print_int_expr (E_var "y"), print_nl))))
    ] }

let all : (string * fstar_module) list =
  [ "arithmetic",    arithmetic_module
  ; "factorial",     factorial_module
  ; "boolean",       boolean_module
  ; "adt",           adt_module
  ; "lists",         lists_module
  ; "option",        option_module
  ; "higher_order",  higher_order_module
  ; "local_let",     local_let_module
  ]
