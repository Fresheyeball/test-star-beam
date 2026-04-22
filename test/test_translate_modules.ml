(** Module-level translator tests: records, custom ADTs, local lets, value
    bindings, MI_exn warnings, and malformed-ctor errors. Split from
    [test_translate.ml]. *)

open Fstar_beam.Fstar_ast
open Fstar_beam.Translate
open Test_translate_helpers

module CE = Fstar_beam.Core_erlang

(* ── Test F* modules ─────────────────────────────────────────── *)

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

(* ── Tests ───────────────────────────────────────────────────── *)

let test_record_construction () =
  let cerl = translate_module record_module in
  let text = emit cerl in
  (* Record construction should call maps:from_list *)
  Alcotest.(check bool) "maps:from_list" true (contains text "'maps'");
  (* Projection should call maps:get *)
  Alcotest.(check bool) "maps:get" true (contains text "'get'")

let test_local_let () =
  let cerl = translate_module local_let_module in
  let nonrec_def = List.hd cerl.CE.mod_defs in
  let rec_def = List.nth cerl.CE.mod_defs 1 in
  (match find_local_let nonrec_def.CE.fd_body with
   | Some ([_], _, _) -> () | _ -> Alcotest.fail "NonRec should produce CE.E_let");
  Alcotest.(check bool) "Rec produces letrec" true (find_local_letrec rec_def.CE.fd_body)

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
  Alcotest.(check int) "arity 0" 0 (Z.to_int def.CE.fd_name.fn_arity);
  match def.CE.fd_body with
  | CE.E_fun ([], _) -> ()
  | _ -> Alcotest.fail "bare constant should be wrapped in fun()"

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
  | CE.E_apply (CE.E_fname { fn_name = "the_answer"; fn_arity }, [])
    when Z.equal fn_arity Z.zero -> ()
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
  Alcotest.(check int) "arity 2" 2 (Z.to_int def.CE.fd_name.fn_arity);
  match def.CE.fd_body with
  | CE.E_fun ([x; y], CE.E_tuple [CE.E_var x'; CE.E_var y']) ->
    check_string "x" x x'; check_string "y" y y'
  | _ -> Alcotest.fail "expected fun(X,Y) -> {X, Y}"

(** A malformed [Cons] or [Some] from ingest should produce a structured
    [Translation_error] rather than an unrecoverable [assert false]. This
    matters because the ingest parser isn't type-checked against the AST's
    invariants; if it ever gets Cons/Some arity wrong, users should see a
    real error instead of a compiler abort. *)
let test_malformed_cons_raises () =
  let m : fstar_module = { m_name = ["Test";"Bad"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "bad"; ld_tysc = None; ld_add_unit = true
      ; ld_body = E_ctor ((["Prims"], "Cons"),
                          [E_const (C_int "1")]) (* missing tail *) }]) ] } in
  match translate_module m with
  | exception Fstar_beam.Translate.Translation_error msg ->
    Alcotest.(check bool) "mentions Cons and arity"
      true (contains msg "Cons" && contains msg "2")
  | _ -> Alcotest.fail "expected Translation_error for malformed Cons"

let test_malformed_some_pat_raises () =
  let m : fstar_module = { m_name = ["Test";"Bad2"]; m_deps = []; m_body =
    [ MI_let (NonRec, [{ ld_name = "bad"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")), Ty_named ([], (["Prims"], "int")))); ld_add_unit = false
      ; ld_body = E_fun ([{ b_name = "x"; b_ty = Ty_top }],
          E_match (E_var "x",
            [ (P_ctor ((["FStar";"Pervasives";"Native"], "Some"),
                       [P_var "a"; P_var "b"]), (* Some has 2 — wrong *)
               None, E_var "A") ])) }]) ] } in
  match translate_module m with
  | exception Fstar_beam.Translate.Translation_error msg ->
    Alcotest.(check bool) "mentions Some and arity"
      true (contains msg "Some" && contains msg "1")
  | _ -> Alcotest.fail "expected Translation_error for malformed Some pattern"

(** MI_exn declarations produce a [Warn_exception_dropped] warning and are
    excluded from mod_defs. Previously they were silently dropped — now the
    warning surfaces via [translate_module_warnings] so callers (and users)
    know exception handling isn't supported yet. *)
let test_mi_exn_warning () =
  let m : fstar_module = { m_name = ["Test";"Exn"]; m_deps = []; m_body =
    [ MI_exn ("MyError", [Ty_named ([], (["Prims"], "string"))])
    ; MI_let (NonRec, [{ ld_name = "f"; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")), Ty_named ([], (["Prims"], "unit")))); ld_add_unit = true
      ; ld_body = E_const C_unit }]) ] } in
  let (cerl, warnings) = Fstar_beam.Translate.translate_module_warnings m in
  Alcotest.(check int) "only the let def emitted" 1 (List.length cerl.CE.mod_defs);
  match warnings with
  | [Fstar_beam.Translate.Warn_exception_dropped name] ->
    Alcotest.(check string) "warning names the exception" "MyError" name
  | _ ->
    Alcotest.fail
      "expected exactly one Warn_exception_dropped warning"

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "translate_modules"
    [ "records", [ Alcotest.test_case "record construction and projection" `Quick test_record_construction ]
    ; "local_let", [ Alcotest.test_case "NonRec and Rec" `Quick test_local_let ]
    ; "custom_adt", [ Alcotest.test_case "constructors and patterns" `Quick test_custom_adt ]
    ; "letrec_no_tysc", [ Alcotest.test_case "local letrec without type annotation" `Quick test_letrec_no_tysc ]
    ; "edge_cases",
        [ Alcotest.test_case "type with record body" `Quick test_type_record_body
        ; Alcotest.test_case "def without type annotation" `Quick test_no_tysc
        ; Alcotest.test_case "nested lambda collapse" `Quick test_nested_lambda
        ; Alcotest.test_case "MI_exn surfaces warning" `Quick test_mi_exn_warning
        ; Alcotest.test_case "malformed Cons raises" `Quick test_malformed_cons_raises
        ; Alcotest.test_case "malformed Some pattern raises" `Quick test_malformed_some_pat_raises
        ; Alcotest.test_case "tuple return" `Quick test_tuple_return
        ]
    ; "value_bindings",
        [ Alcotest.test_case "top-level value reference auto-applies"
            `Quick test_value_binding_auto_apply
        ; Alcotest.test_case "cross-module value reference auto-applies"
            `Quick test_value_binding_cross_module ]
    ]
