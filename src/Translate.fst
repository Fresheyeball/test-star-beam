module Translate

(** The core translation engine: FstarAst.fstar_module → CoreErlang.cerl_module
    This is where the magic happens. Every F* construct gets mapped to its
    Core Erlang equivalent. *)

open FstarAst
open CoreErlang
open FStar.List.Tot

type env = {
  current_module : list string;
  fresh_counter : nat;
  fun_arities : list (FstarAst.path & nat);
}

let empty_env (mod_name : list string) : env = {
  current_module = mod_name;
  fresh_counter = 0;
  fun_arities = [];
}

(** Sentinel pattern/expr used when a translation invariant is violated.
    F* lacks native exceptions in pure code, so we emit a recognizable atom
    instead of crashing. The OCaml version raises a structured error here;
    once this module grows a proper error-return type, these sentinels should
    be replaced with real Result/Either values. *)
let translation_error (tag : string) : CoreErlang.pat =
  Pat_lit (Lit_atom ("translation_error_" ^ tag))

let translation_error_expr (tag : string) : CoreErlang.expr =
  E_lit (Lit_atom ("translation_error_" ^ tag))

(** Generate a fresh variable name *)
let fresh_var (env : env) (prefix : string) : string & env =
  let name = "_" ^ prefix ^ "_" ^ string_of_int env.fresh_counter in
  (name, { env with fresh_counter = env.fresh_counter + 1 })

let rec fresh_vars (env : env) (n : nat) (prefix : string) : Tot (list string & env) (decreases n) =
  if n = 0 then ([], env)
  else
    let (v, env') = fresh_var env prefix in
    let (vs, env'') = fresh_vars env' (n - 1) prefix in
    (v :: vs, env'')

(** Translate a constant *)
let translate_const (c : FstarAst.constant) : CoreErlang.expr =
  match c with
  | C_unit -> E_lit (Lit_atom "ok")
  | C_bool b -> E_lit (Lit_atom (if b then "true" else "false"))
  | C_int s -> E_lit (Lit_integer (int_of_string s))
  | C_string s ->
    E_call (E_lit (Lit_atom "erlang"))
           (E_lit (Lit_atom "list_to_binary"))
           [E_lit (Lit_string s)]
  | C_char _ -> E_lit (Lit_integer 0) (* TODO: proper char translation *)

(** Count nested lambdas to determine arity *)
let rec count_lambdas (e : FstarAst.expr) : Dv nat =
  match e with
  | FstarAst.E_fun binders body -> List.length binders + count_lambdas body
  | _ -> 0

(** Register function arity from type annotation *)
let register_fun_arity (env : env) (name : string) (tysc : option (list ident & ty)) : env =
  match tysc with
  | Some (_, t) ->
    let arity = FstarAst.arity_of_ty t in
    let path = (env.current_module, name) in
    { env with fun_arities = (path, arity) :: env.fun_arities }
  | None -> env

let lookup_arity (env : env) (path : FstarAst.path) : option nat =
  match List.Tot.find (fun (p, _) -> p = path) env.fun_arities with
  | Some (_, a) -> Some a
  | None -> None

(** Translate expression — the core recursive function.
    Uses Dv effect because mutual recursion with list traversal
    makes termination proof non-trivial. *)
val translate_expr : env -> FstarAst.expr -> Dv CoreErlang.expr

(** Translate pattern *)
let rec translate_pat (env : env) (p : FstarAst.pattern) : Dv CoreErlang.pat =
  match p with
  | P_wild -> Pat_wildcard
  | P_const c -> translate_const_pat c
  | P_var id -> Pat_var (NameMangling.mangle_var id)
  | P_ctor path pats -> translate_ctor_pat env path pats
  | P_tuple pats -> Pat_tuple (List.map (translate_pat env) pats)
  | P_record _ -> Pat_wildcard

and translate_const_pat (c : FstarAst.constant) : CoreErlang.pat =
  match c with
  | C_unit -> Pat_lit (Lit_atom "ok")
  | C_bool b -> Pat_lit (Lit_atom (if b then "true" else "false"))
  | C_int s -> Pat_lit (Lit_integer (int_of_string s))
  | C_string s -> Pat_lit (Lit_string s)
  | C_char _ -> Pat_lit (Lit_integer 0)

and translate_ctor_pat (env : env) (path : FstarAst.path) (pats : list FstarAst.pattern) : Dv CoreErlang.pat =
  let pats' = List.map (translate_pat env) pats in
  if Runtime.is_list_nil path then Pat_lit Lit_nil
  else if Runtime.is_list_cons path then
    match pats' with
    | [h; t] -> Pat_cons h t
    | _ -> translation_error "cons_arity"
  else if Runtime.is_option_none path then Pat_lit (Lit_atom "none")
  else if Runtime.is_option_some path then
    match pats' with
    | [x] -> Pat_tuple [Pat_lit (Lit_atom "some"); x]
    | _ -> translation_error "some_arity"
  else match pats' with
    | [] -> Pat_lit (Lit_atom (NameMangling.mangle_ctor path))
    | _ -> Pat_tuple (Pat_lit (Lit_atom (NameMangling.mangle_ctor path)) :: pats')

let rec translate_expr_impl (env : env) (e : FstarAst.expr) : Dv CoreErlang.expr =
  match e with
  | FstarAst.E_const c -> translate_const c
  | FstarAst.E_var id -> E_var (NameMangling.mangle_var id)
  | FstarAst.E_name path -> translate_name env path
  | FstarAst.E_let binding body -> translate_let env binding body
  | FstarAst.E_app f args -> translate_app env f args
  | FstarAst.E_fun binders body -> translate_fun env binders body
  | FstarAst.E_match scrut branches -> translate_match env scrut branches
  | FstarAst.E_ctor path args -> translate_ctor env path args
  | FstarAst.E_tuple es -> E_tuple (List.map (translate_expr_impl env) es)
  | FstarAst.E_record fields -> translate_record env fields
  | FstarAst.E_proj e field -> translate_proj env e field
  | FstarAst.E_if c t e_opt -> translate_if env c t e_opt
  | FstarAst.E_seq a b -> E_seq (translate_expr_impl env a) (translate_expr_impl env b)
  | FstarAst.E_coerce e -> translate_expr_impl env e

and translate_name (env : env) (path : FstarAst.path) : Dv CoreErlang.expr =
  let (mod_path, name) = path in
  match Runtime.lookup path with
  | Some b ->
    let (vars, _) = fresh_vars env b.arity "A" in
    E_fun (vars,
      E_call (E_lit (Lit_atom b.erl_mod))
             (E_lit (Lit_atom b.erl_fun))
             (List.map (fun v -> E_var v) vars))
  | None ->
    let fn = NameMangling.mangle_fun_name name in
    if mod_path = env.current_module then
      let arity = match lookup_arity env path with Some a -> a | None -> 0 in
      E_fname { fn_name = fn; fn_arity = arity }
    else
      let erl_mod = NameMangling.mangle_module mod_path in
      let arity = match lookup_arity env path with Some a -> a | None -> 0 in
      let (vars, _) = fresh_vars env arity "A" in
      E_fun (vars,
        E_call (E_lit (Lit_atom erl_mod))
               (E_lit (Lit_atom fn))
               (List.map (fun v -> E_var v) vars))

and translate_let (env : env) (binding : FstarAst.let_binding) (body : FstarAst.expr) : Dv CoreErlang.expr =
  let (flavor, defs) = binding in
  let body' = translate_expr_impl env body in
  match flavor with
  | NonRec ->
    List.fold_right (fun (def : FstarAst.let_def) acc ->
      let name = NameMangling.mangle_var def.ld_name in
      let rhs = translate_def env def in
      E_let [name] rhs acc
    ) defs body'
  | Rec ->
    let fundefs = List.map (fun (def : FstarAst.let_def) ->
      let name = NameMangling.mangle_fun_name def.ld_name in
      let arity = match def.ld_tysc with
        | Some (_, t) -> FstarAst.arity_of_ty t
        | None -> count_lambdas def.ld_body
      in
      { fd_name = { fn_name = name; fn_arity = arity };
        fd_body = translate_def env def }
    ) defs in
    E_letrec fundefs body'

and translate_def (env : env) (def : FstarAst.let_def) : Dv CoreErlang.expr =
  let body = translate_expr_impl env def.ld_body in
  if def.ld_add_unit then E_fun ["_unit"] body
  else body

and translate_app (env : env) (f : FstarAst.expr) (args : list FstarAst.expr) : Dv CoreErlang.expr =
  let translated_args = List.map (translate_expr_impl env) args in
  match f with
  | FstarAst.E_name path ->
    begin match Runtime.lookup path with
    | Some b ->
      let applied = List.length args in
      if applied = b.arity then
        E_call (E_lit (Lit_atom b.erl_mod))
               (E_lit (Lit_atom b.erl_fun))
               translated_args
      else if applied < b.arity then
        let remaining = b.arity - applied in
        let (vars, _) = fresh_vars env remaining "P" in
        let all_args = translated_args @ List.map (fun v -> E_var v) vars in
        E_fun (vars,
          E_call (E_lit (Lit_atom b.erl_mod))
                 (E_lit (Lit_atom b.erl_fun))
                 all_args)
      else
        let first_args = List.Tot.firstn b.arity translated_args in
        let rest_args = List.Tot.skipn b.arity translated_args in
        E_apply
          (E_call (E_lit (Lit_atom b.erl_mod))
                  (E_lit (Lit_atom b.erl_fun))
                  first_args)
          rest_args
    | None ->
      let (mod_path, name) = path in
      let fn = NameMangling.mangle_fun_name name in
      if mod_path = env.current_module then
        let arity = match lookup_arity env path with
          | Some a -> a | None -> List.length args in
        E_apply (E_fname { fn_name = fn; fn_arity = arity }) translated_args
      else
        let erl_mod = NameMangling.mangle_module mod_path in
        E_call (E_lit (Lit_atom erl_mod))
               (E_lit (Lit_atom fn))
               translated_args
    end
  | _ ->
    E_apply (translate_expr_impl env f) translated_args

and translate_fun (env : env) (binders : list FstarAst.binder) (body : FstarAst.expr) : Dv CoreErlang.expr =
  let vars = List.map (fun (b : FstarAst.binder) -> NameMangling.mangle_var b.b_name) binders in
  let body' = translate_expr_impl env body in
  let rec collapse vs e =
    match e with
    | E_fun more_vars inner -> collapse (vs @ more_vars) inner
    | _ -> E_fun vs e
  in
  collapse vars body'

and translate_match (env : env) (scrut : FstarAst.expr) (branches : list FstarAst.branch) : Dv CoreErlang.expr =
  let scrut' = translate_expr_impl env scrut in
  let clauses = List.map (translate_branch env) branches in
  E_case scrut' clauses

and translate_branch (env : env) (br : FstarAst.branch) : Dv CoreErlang.clause =
  let (pat, guard_opt, body) = br in
  let pat' = translate_pat env pat in
  let guard' = match guard_opt with
    | Some g -> translate_expr_impl env g
    | None -> true_guard
  in
  let body' = translate_expr_impl env body in
  { cl_pats = [pat']; cl_guard = guard'; cl_body = body' }

and translate_ctor (env : env) (path : FstarAst.path) (args : list FstarAst.expr) : Dv CoreErlang.expr =
  let args' = List.map (translate_expr_impl env) args in
  if Runtime.is_list_nil path then E_lit Lit_nil
  else if Runtime.is_list_cons path then
    match args' with
    | [h; t] -> E_cons h t
    | _ -> translation_error_expr "cons_arity"
  else if Runtime.is_option_none path then E_lit (Lit_atom "none")
  else if Runtime.is_option_some path then
    match args' with
    | [x] -> E_tuple [E_lit (Lit_atom "some"); x]
    | _ -> translation_error_expr "some_arity"
  else match args' with
    | [] -> E_lit (Lit_atom (NameMangling.mangle_ctor path))
    | _ -> E_tuple (E_lit (Lit_atom (NameMangling.mangle_ctor path)) :: args')

and translate_record (env : env) (fields : list (string & FstarAst.expr)) : Dv CoreErlang.expr =
  let pairs = List.map (fun (k, v) ->
    E_tuple [E_lit (Lit_atom k); translate_expr_impl env v]
  ) fields in
  let list_expr = List.fold_right (fun p acc -> E_cons p acc) pairs (E_lit Lit_nil) in
  E_call (E_lit (Lit_atom "maps"))
         (E_lit (Lit_atom "from_list"))
         [list_expr]

and translate_proj (env : env) (e : FstarAst.expr) (field : string) : Dv CoreErlang.expr =
  E_call (E_lit (Lit_atom "maps"))
         (E_lit (Lit_atom "get"))
         [E_lit (Lit_atom field); translate_expr_impl env e]

and translate_if (env : env) (cond : FstarAst.expr) (then_e : FstarAst.expr) (else_opt : option FstarAst.expr) : Dv CoreErlang.expr =
  let cond' = translate_expr_impl env cond in
  let then' = translate_expr_impl env then_e in
  let else' = match else_opt with
    | Some e -> translate_expr_impl env e
    | None -> E_lit (Lit_atom "ok")
  in
  E_case cond'
    [ { cl_pats = [Pat_lit (Lit_atom "true")]; cl_guard = true_guard; cl_body = then' }
    ; { cl_pats = [Pat_lit (Lit_atom "false")]; cl_guard = true_guard; cl_body = else' }
    ]

let translate_expr = translate_expr_impl

(** Translate a top-level let binding to function definitions *)
let translate_top_let (env : env) (binding : FstarAst.let_binding) : Dv (list CoreErlang.fundef) =
  let (_, defs) = binding in
  List.Tot.concatMap (fun (def : FstarAst.let_def) ->
    let name = NameMangling.mangle_fun_name def.ld_name in
    let arity = match def.ld_tysc with
      | Some (_, t) -> FstarAst.arity_of_ty t
      | None -> count_lambdas def.ld_body
    in
    let arity = if def.ld_add_unit then (if arity > 1 then arity else 1) else arity in
    let body = translate_def env def in
    let body = match body with
      | E_fun _ _ -> body
      | _ -> if arity = 0 then E_fun [] body else body
    in
    [{ fd_name = { fn_name = name; fn_arity = arity }; fd_body = body }]
  ) defs

(** Translate an entire F* module to Core Erlang *)
let translate_module (m : FstarAst.fstar_module) : Dv CoreErlang.cerl_module =
  let env = empty_env m.m_name in
  (* First pass: collect function arities *)
  let env = List.fold_left (fun env item ->
    match item with
    | MI_let (_, defs) ->
      List.fold_left (fun env (def : FstarAst.let_def) ->
        register_fun_arity env def.ld_name def.ld_tysc
      ) env defs
    | _ -> env
  ) env m.m_body in
  (* Second pass: translate *)
  let defs = List.Tot.concatMap (fun item ->
    match item with
    | MI_let binding -> translate_top_let env binding
    | MI_type _ -> []
    (* TODO: the OCaml backend surfaces Warn_exception_dropped here.
       This F* version silently drops MI_exn items because pure Tot/Dv
       can't emit warnings. Once translate_module grows a warnings-return
       type (or an effect) we should mirror the OCaml warning emission. *)
    | MI_exn _ _ -> []
  ) m.m_body in
  let exports = List.map (fun (d : CoreErlang.fundef) -> d.fd_name) defs in
  { mod_name = NameMangling.mangle_module m.m_name;
    mod_exports = exports;
    mod_attrs = [];
    mod_defs = defs;
  }
