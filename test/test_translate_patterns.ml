(** Pattern-focused translator tests: option/list patterns, const patterns,
    match guards, record patterns, bool patterns, and native option/list
    constructors. Split from [test_translate.ml]. *)

open Fstar_beam.Fstar_ast
open Fstar_beam.Translate
open Test_translate_helpers

module CE = Fstar_beam.Core_erlang

(* ── Test F* modules ─────────────────────────────────────────── *)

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

(* ── Tests ───────────────────────────────────────────────────── *)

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

let test_const_patterns () =
  let m : fstar_module = { m_name = ["Test";"ConstPat"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "classify"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "string")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_match (E_var "x",
            [ (P_const (C_bool true), None, E_const (C_string "yes"))
            ; (P_const C_unit, None, E_const (C_string "unit"))
            ; (P_const (C_string "hello"), None, E_const (C_string "greeting"))
            ; (P_const (C_char (Char.code 'Z')), None, E_const (C_string "z"))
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

(** Record patterns alias the matched value to a fresh variable (so the body
    can call maps:get against it) and prepend a let-binding per named field. *)
let test_record_pattern () =
  let m : fstar_module = { m_name = ["Test";"RecPat"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "match_rec"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "r"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_match (E_var "r",
            [ (P_record [("x", P_var "v")], None, E_var "V")
            ; (P_wild, None, E_const (C_int "0"))
            ])) }]) ] } in
  let cerl = translate_module m in
  match find_case (List.hd cerl.CE.mod_defs).CE.fd_body with
  | Some clauses ->
    let first = List.hd clauses in
    (* Pattern must be Pat_alias wrapping Pat_wildcard — binds the matched
       map to a fresh var without constraining its shape further. *)
    let alias_name = match first.CE.cl_pats with
      | [CE.Pat_alias (v, CE.Pat_wildcard)] -> v
      | _ -> Alcotest.fail
        "P_record should produce Pat_alias(fresh, Pat_wildcard)"
    in
    (* Body must be wrapped in [let V = maps:get('x', <alias>) in V]. *)
    (match first.CE.cl_body with
     | CE.E_let ([v_bound],
                 CE.E_call (CE.E_lit (Lit_atom "maps"),
                            CE.E_lit (Lit_atom "get"),
                            [CE.E_lit (Lit_atom field);
                             CE.E_var scrut_ref]),
                 CE.E_var v_ref) ->
       Alcotest.(check string) "field name" "x" field;
       Alcotest.(check string) "scrut is the alias var" alias_name scrut_ref;
       Alcotest.(check string) "let binder is the field target" "V" v_bound;
       Alcotest.(check string) "body references the binder" "V" v_ref
     | _ -> Alcotest.fail
       "body should be [let V = maps:get('x', alias) in V]")
  | None -> Alcotest.fail "expected case"

(** Record fields that aren't simple variable or wildcard binders must fail
    loudly rather than silently discarding the constraint. One test per
    rejected sub-pattern shape so we know each falls through to the raise
    (not just one path masking the others). *)
let assert_rejects_record_field_subpat ~name ~sub_pat =
  let m : fstar_module = { m_name = ["Test";"RecPatBad_" ^ name]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "match_rec"
      ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int"))))
      ; ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "r"; b_ty = Ty_named ([], (["Prims"], "int")) }],
          E_match (E_var "r",
            [ (P_record [("x", sub_pat)], None, E_const (C_int "0")) ])) }]) ] } in
  match translate_module m with
  | exception Fstar_beam.Translate.Translation_error msg ->
    Alcotest.(check bool) (name ^ ": mentions record field")
      true (contains msg "record field")
  | _ ->
    Alcotest.fail (name ^ ": expected Translation_error")

let test_record_pattern_nested_rejects () =
  assert_rejects_record_field_subpat
    ~name:"tuple" ~sub_pat:(P_tuple [P_var "a"; P_var "b"])

let test_record_pattern_ctor_rejects () =
  assert_rejects_record_field_subpat
    ~name:"ctor"
    ~sub_pat:(P_ctor ((["FStar";"Pervasives";"Native"], "Some"), [P_var "a"]))

let test_record_pattern_const_rejects () =
  assert_rejects_record_field_subpat
    ~name:"const" ~sub_pat:(P_const (C_int "0"))

let test_record_pattern_record_rejects () =
  assert_rejects_record_field_subpat
    ~name:"record" ~sub_pat:(P_record [("y", P_var "z")])

(** Regression guard for a real bug that was live until [fresh_counter] was
    changed to a [ref]. Previously every [fresh_var] call returned a new env
    that every call site then discarded, so sibling calls all saw the same
    counter value and produced the same name. In the specific case of two
    record patterns in the same tuple pattern, that meant both got aliased
    to [_Rec_0] in the SAME clause scope — which is either two duplicate
    bindings of the same variable (erlc rejects) or, depending on the
    exact pattern, silently binds the first match value twice and drops
    the second.

    This test asserts the aliases in that tuple pattern are distinct. *)
let test_fresh_counter_sibling_record_patterns () =
  let int_ty = Ty_named ([], (["Prims"], "int")) in
  let pair_ty =
    Ty_named ([], (["Test"; "FreshCtr"], "pair"))
  in
  let m : fstar_module =
    { m_name = ["Test"; "FreshCtr"]; m_deps = []; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "sum"
            ; ld_tysc = Some ([], Ty_fun (pair_ty, int_ty))
            ; ld_add_unit = false
            ; ld_body = E_fun ([{ b_name = "p"; b_ty = pair_ty }],
                E_match (E_var "p",
                  [ ( P_tuple
                        [ P_record [("a", P_var "va")]
                        ; P_record [("b", P_var "vb")]
                        ]
                    , None
                    , E_app (E_name (["Prims"], "op_Addition"),
                             [E_var "va"; E_var "vb"]))
                  ])) } ])
      ] }
  in
  let cerl = translate_module m in
  match find_case (List.hd cerl.CE.mod_defs).CE.fd_body with
  | Some (clause :: _) ->
    (match clause.CE.cl_pats with
     | [CE.Pat_tuple
         [ CE.Pat_alias (v1, CE.Pat_wildcard)
         ; CE.Pat_alias (v2, CE.Pat_wildcard) ]] ->
       Alcotest.(check bool)
         "sibling record aliases must be distinct"
         true (v1 <> v2)
     | _ ->
       Alcotest.fail
         "expected tuple of two Pat_alias wrappers over wildcards")
  | _ -> Alcotest.fail "expected a case with at least one clause"

(** End-to-end sanity check: the sibling-record shape emits Core Erlang
    that erlc accepts. This doesn't uniquely guard against the
    alias-collision bug (erlc happens to accept duplicate [Pat_alias]
    bindings by treating them as equality constraints — the above
    structural test is the real regression guard); it just ensures the
    shape we emit today remains well-formed from erlc's perspective. *)
let test_fresh_counter_sibling_erlc () =
  let int_ty = Ty_named ([], (["Prims"], "int")) in
  let pair_ty = Ty_named ([], (["Test"; "FreshCtr"], "pair")) in
  let m : fstar_module =
    { m_name = ["Test"; "FreshCtrErlc"]; m_deps = []; m_body =
      [ MI_let (NonRec,
          [ { ld_name = "sum"
            ; ld_tysc = Some ([], Ty_fun (pair_ty, int_ty))
            ; ld_add_unit = false
            ; ld_body = E_fun ([{ b_name = "p"; b_ty = pair_ty }],
                E_match (E_var "p",
                  [ ( P_tuple
                        [ P_record [("a", P_var "va")]
                        ; P_record [("b", P_var "vb")]
                        ]
                    , None
                    , E_app (E_name (["Prims"], "op_Addition"),
                             [E_var "va"; E_var "vb"]))
                  ])) } ])
      ] }
  in
  let text = emit (translate_module m) in
  (* The erlc binary lives in the nix-shell PATH at test time. Skip when
     unavailable; we already assert structural distinctness above — this
     just proves the names survive to an erlc-accepted module. *)
  if Sys.command "erlc -version 2>/dev/null" = 0 then begin
    let tmp = Filename.temp_file "test_fresh_counter_" ".core" in
    let oc = open_out tmp in
    output_string oc text;
    close_out oc;
    let rc = Sys.command (Printf.sprintf "erlc -o %s %s 2>/dev/null"
      (Filename.quote (Filename.dirname tmp)) (Filename.quote tmp)) in
    Sys.remove tmp;
    let beam = Filename.remove_extension tmp ^ ".beam" in
    (try Sys.remove beam with Sys_error _ -> ());
    Alcotest.(check int) "erlc accepts the sibling-record module" 0 rc
  end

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

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "translate_patterns"
    [ "adt", [ Alcotest.test_case "option patterns" `Quick test_option_pattern ]
    ; "lists", [ Alcotest.test_case "list constructors and patterns" `Quick test_list_constructor ]
    ; "option_native", [ Alcotest.test_case "Some/None ctors and patterns" `Quick test_option_native ]
    ; "list_native", [ Alcotest.test_case "FStar.Pervasives.Native list ctors" `Quick test_list_native ]
    ; "const_patterns", [ Alcotest.test_case "constant patterns" `Quick test_const_patterns ]
    ; "match_guard", [ Alcotest.test_case "match with guard" `Quick test_match_guard ]
    ; "record_pattern",
        [ Alcotest.test_case "binds fields via alias + maps:get" `Quick test_record_pattern
        ; Alcotest.test_case "rejects tuple sub-pattern" `Quick test_record_pattern_nested_rejects
        ; Alcotest.test_case "rejects ctor sub-pattern" `Quick test_record_pattern_ctor_rejects
        ; Alcotest.test_case "rejects const sub-pattern" `Quick test_record_pattern_const_rejects
        ; Alcotest.test_case "rejects nested record sub-pattern" `Quick test_record_pattern_record_rejects
        ; Alcotest.test_case "fresh_counter: sibling records get distinct aliases"
            `Quick test_fresh_counter_sibling_record_patterns
        ; Alcotest.test_case "fresh_counter: sibling-record module accepted by erlc"
            `Quick test_fresh_counter_sibling_erlc ]
    ; "bool_pattern", [ Alcotest.test_case "bool pattern" `Quick test_bool_pattern ]
    ]
