module Translate

(** The core translation engine: FstarAst.fstar_module -> CoreErlang.cerl_module.

    This module uses the [ML] effect throughout because it both raises
    ([Translation_error] on malformed input) and mutates a fresh-variable
    counter through a reference. Extraction maps [ML] straight to OCaml
    idioms, so the generated [.ml] behaves identically to the hand-written
    predecessor. *)

open FStar.All
open FStar.List
open FstarAst
open CoreErlang

(* ── Non-fatal issues surfaced during translation ─────────────────── *)

type warning =
  | Warn_exception_dropped : string -> warning

let pp_warning (w : warning) : string =
  match w with
  | Warn_exception_dropped name ->
    "exception declaration '" ^ name
    ^ "' dropped: exception handling is not yet supported"

(* ── Fatal translation errors ─────────────────────────────────────── *)

exception Translation_error of string

(* ── Environment ──────────────────────────────────────────────────── *)

noeq
type env = {
  current_module : list string;
  (* [fresh_counter] is a [ref] so [fresh_var] can mutate it in place.
     A previous pure-functional version threaded a new env through every
     caller, but every call site discarded the returned env, so the
     counter reset between sibling calls and produced colliding names
     (e.g. two record patterns in the same tuple both aliased to
     [_Rec_0], which erlc rejected). *)
  fresh_counter : ref int;
  fun_arities : list (FstarAst.path & int);
  (* Top-level value bindings (arity 0, no explicit unit arg). Core Erlang
     modules only export functions, so these get emitted as zero-arity
     fundefs -- [translate_name] auto-applies references to them. *)
  value_bindings : list FstarAst.path;
}

let empty_env (mod_name : list string) : ML env = {
  current_module = mod_name;
  fresh_counter = FStar.ST.alloc 0;
  fun_arities = [];
  value_bindings = [];
}

let fresh_var (env : env) (prefix : string) : ML string =
  let n = FStar.ST.read env.fresh_counter in
  FStar.ST.write env.fresh_counter (n + 1);
  "_" ^ prefix ^ "_" ^ string_of_int n

let rec fresh_vars (env : env) (n : int) (prefix : string) : ML (list string) =
  if n <= 0 then []
  else fresh_var env prefix :: fresh_vars env (n - 1) prefix

(* ── Arity bookkeeping ────────────────────────────────────────────── *)

let rec count_lambdas (e : FstarAst.expr) : ML int =
  match e with
  | FstarAst.E_fun binders body ->
    List.length binders + count_lambdas body
  | _ -> 0

let arity_of_let_def (def : FstarAst.let_def) : ML int =
  let base =
    match def.ld_tysc with
    | Some (_, ty) -> FstarAst.arity_of_ty ty
    | None -> count_lambdas def.ld_body
  in
  if def.ld_add_unit then (if base < 1 then 1 else base) else base

let register_let_def (e0 : env) (def : FstarAst.let_def) : ML env =
  let arity = arity_of_let_def def in
  let path = (e0.current_module, def.ld_name) in
  let e1 = { e0 with fun_arities = (path, arity) :: e0.fun_arities } in
  if (not def.ld_add_unit) && arity = 0
  then { e1 with value_bindings = path :: e1.value_bindings }
  else e1

let rec assoc_path_int (path : FstarAst.path) (xs : list (FstarAst.path & int))
  : option int =
  match xs with
  | [] -> None
  | (p, a) :: rest ->
    if p = path then Some a else assoc_path_int path rest

let lookup_arity (env : env) (path : FstarAst.path) : option int =
  assoc_path_int path env.fun_arities

let get_arity (env : env) (path : FstarAst.path) (default_v : int) : int =
  match lookup_arity env path with
  | Some a -> a
  | None -> default_v

let rec mem_path (path : FstarAst.path) (xs : list FstarAst.path) : bool =
  match xs with
  | [] -> false
  | p :: rest -> p = path || mem_path path rest

(* ── Shared helpers ───────────────────────────────────────────────── *)

let remote_call (erl_mod : string) (erl_fun : string) (args : list CoreErlang.expr)
  : CoreErlang.expr =
  E_call (E_lit (Lit_atom erl_mod)) (E_lit (Lit_atom erl_fun)) args

let make_bool_case (scrut : CoreErlang.expr) (true_body : CoreErlang.expr)
                   (false_body : CoreErlang.expr) : CoreErlang.expr =
  E_case scrut
    [ { cl_pats = [Pat_lit (Lit_atom "true")]
      ; cl_guard = true_guard
      ; cl_body = true_body }
    ; { cl_pats = [Pat_lit (Lit_atom "false")]
      ; cl_guard = true_guard
      ; cl_body = false_body } ]

let make_short_circuit_case (is_and : bool) (scrut : CoreErlang.expr)
                            (eval_branch : CoreErlang.expr) : CoreErlang.expr =
  if is_and then make_bool_case scrut eval_branch (E_lit (Lit_atom "false"))
  else make_bool_case scrut (E_lit (Lit_atom "true")) eval_branch

(* Discriminator predicates: F* extracts `Nil?`, `Cons?`, `None?`, `Some?`
   to functions named `uu___is_<Ctor>`. The translator emits them as
   inline case expressions instead of remote calls to a non-existent
   `prims:uu___is_nil`/etc. module. *)
let make_discriminator_case (scrut : CoreErlang.expr) (match_pat : CoreErlang.pat)
  : CoreErlang.expr =
  E_case scrut
    [ { cl_pats = [match_pat]
      ; cl_guard = true_guard
      ; cl_body = E_lit (Lit_atom "true") }
    ; { cl_pats = [Pat_wildcard]
      ; cl_guard = true_guard
      ; cl_body = E_lit (Lit_atom "false") } ]

let list_disc_pat (d : Runtime.list_disc) : CoreErlang.pat =
  match d with
  | Runtime.LD_nil -> Pat_lit Lit_nil
  | Runtime.LD_cons -> Pat_cons Pat_wildcard Pat_wildcard

let option_disc_pat (d : Runtime.option_disc) : CoreErlang.pat =
  match d with
  | Runtime.OD_none -> Pat_lit (Lit_atom "none")
  | Runtime.OD_some -> Pat_tuple [Pat_lit (Lit_atom "some"); Pat_wildcard]

let make_discriminator_thunk (env : env) (match_pat : CoreErlang.pat)
  : ML CoreErlang.expr =
  let v = fresh_var env "X" in
  E_fun [v] (make_discriminator_case (E_var v) match_pat)

let rec split_at_aux (acc : list 'a) (i : int) (xs : list 'a)
  : Tot (list 'a & list 'a) (decreases xs) =
  if i = 0 then (List.rev acc, xs)
  else match xs with
  | [] -> (List.rev acc, [])
  | x :: rest -> split_at_aux (x :: acc) (i - 1) rest

let split_at (n : int) (xs : list 'a) : list 'a & list 'a = split_at_aux [] n xs

(* ── Expression translation ───────────────────────────────────────── *)

let translate_const (c : FstarAst.constant) : CoreErlang.expr =
  match c with
  | C_unit -> E_lit (Lit_atom "ok")
  | C_bool b -> E_lit (Lit_atom (if b then "true" else "false"))
  | C_int s -> E_lit (Lit_integer s)
  | C_string s ->
    remote_call "erlang" "list_to_binary" [E_lit (Lit_string s)]
  | C_char c ->
    E_lit (Lit_integer (string_of_int (FStar.UInt32.v (FStar.Char.u32_of_char c))))

let translate_const_pat (c : FstarAst.constant) : CoreErlang.pat =
  match c with
  | C_unit -> Pat_lit (Lit_atom "ok")
  | C_bool b -> Pat_lit (Lit_atom (if b then "true" else "false"))
  | C_int s -> Pat_lit (Lit_integer s)
  | C_string s -> Pat_lit (Lit_string s)
  | C_char c ->
    Pat_lit (Lit_integer (string_of_int (FStar.UInt32.v (FStar.Char.u32_of_char c))))

let path_to_string (p : FstarAst.path) : string =
  let (mods, name) = p in
  String.concat "." (mods @ [name])

let rec translate_expr (env : env) (e : FstarAst.expr) : ML CoreErlang.expr =
  match e with
  | FstarAst.E_const c -> translate_const c
  | FstarAst.E_var id -> E_var (NameMangling.mangle_var id)
  | FstarAst.E_name path -> translate_name env path
  | FstarAst.E_let binding body -> translate_let env binding body
  | FstarAst.E_app f args -> translate_app env f args
  | FstarAst.E_fun binders body -> translate_fun env binders body
  | FstarAst.E_match scrut branches -> translate_match env scrut branches
  | FstarAst.E_ctor path args -> translate_ctor env path args
  | FstarAst.E_tuple es -> E_tuple (List.map (translate_expr env) es)
  | FstarAst.E_record fields -> translate_record env fields
  | FstarAst.E_proj e field -> translate_proj env e field
  | FstarAst.E_if c t e_opt -> translate_if env c t e_opt
  | FstarAst.E_seq a b -> E_seq (translate_expr env a) (translate_expr env b)
  | FstarAst.E_coerce e -> translate_expr env e

and translate_name (env : env) (path : FstarAst.path) : ML CoreErlang.expr =
  let (mod_path, name) = path in
  match Runtime.is_list_discriminator path with
  | Some d -> make_discriminator_thunk env (list_disc_pat d)
  | None ->
  match Runtime.is_option_discriminator path with
  | Some d -> make_discriminator_thunk env (option_disc_pat d)
  | None ->
  match Runtime.lookup path with
  | Some b ->
    let vars = fresh_vars env b.arity "A" in
    E_fun vars (remote_call b.erl_mod b.erl_fun
      (List.map (fun v -> E_var v) vars))
  | None ->
    match Runtime.is_short_circuit_op path with
    | Some is_and -> translate_short_circuit_ref env is_and
    | None ->
      let fn = NameMangling.mangle_fun_name name in
      let arity = get_arity env path 0 in
      if mod_path = env.current_module then
        if mem_path path env.value_bindings then
          E_apply (E_fname { fn_name = fn; fn_arity = 0 }) []
        else
          E_fname { fn_name = fn; fn_arity = arity }
      else
        let erl_mod = NameMangling.mangle_module mod_path in
        if arity = 0 then remote_call erl_mod fn []
        else
          let vars = fresh_vars env arity "A" in
          E_fun vars (remote_call erl_mod fn
            (List.map (fun v -> E_var v) vars))

and translate_short_circuit_ref (env : env) (is_and : bool) : ML CoreErlang.expr =
  let va = fresh_var env "A" in
  let vb = fresh_var env "B" in
  E_fun [va; vb] (make_short_circuit_case is_and (E_var va) (E_var vb))

and translate_let (env : env) (binding : FstarAst.let_binding) (body : FstarAst.expr)
  : ML CoreErlang.expr =
  let (flavor, defs) = binding in
  let body' = translate_expr env body in
  match flavor with
  | NonRec ->
    List.fold_right (fun def acc ->
      let name = NameMangling.mangle_var def.ld_name in
      let rhs = translate_def env def in
      E_let [name] rhs acc
    ) defs body'
  | Rec ->
    let fundefs = List.map (fun def ->
      let name = NameMangling.mangle_fun_name def.ld_name in
      let arity =
        match def.ld_tysc with
        | Some (_, ty) -> FstarAst.arity_of_ty ty
        | None -> count_lambdas def.ld_body
      in
      { fd_name = { fn_name = name; fn_arity = arity }
      ; fd_body = translate_def env def }
    ) defs in
    E_letrec fundefs body'

and translate_def (env : env) (def : FstarAst.let_def) : ML CoreErlang.expr =
  let body = translate_expr env def.ld_body in
  if def.ld_add_unit then E_fun ["_unit"] body else body

and translate_app (env : env) (f : FstarAst.expr) (args : list FstarAst.expr)
  : ML CoreErlang.expr =
  match f with
  | FstarAst.E_name path ->
    (match Runtime.is_short_circuit_op path with
     | Some is_and -> translate_short_circuit env is_and args
     | None ->
       let translated_args = List.map (translate_expr env) args in
       match Runtime.is_list_discriminator path, translated_args with
       | Some d, [a] -> make_discriminator_case a (list_disc_pat d)
       | _, _ ->
       match Runtime.is_option_discriminator path, translated_args with
       | Some d, [a] -> make_discriminator_case a (option_disc_pat d)
       | _, _ ->
       match Runtime.lookup path with
       | Some b ->
         let applied = List.length args in
         if applied = b.arity then
           remote_call b.erl_mod b.erl_fun translated_args
         else if applied < b.arity then
           let remaining = b.arity - applied in
           let vars = fresh_vars env remaining "P" in
           let all_args = translated_args @ List.map (fun v -> E_var v) vars in
           E_fun vars (remote_call b.erl_mod b.erl_fun all_args)
         else
           let (first_args, rest_args) = split_at b.arity translated_args in
           E_apply (remote_call b.erl_mod b.erl_fun first_args) rest_args
       | None ->
         let (mod_path, name) = path in
         let fn = NameMangling.mangle_fun_name name in
         let applied = List.length args in
         if mod_path = env.current_module then
           let arity = get_arity env path applied in
           if applied = arity then
             E_apply (E_fname { fn_name = fn; fn_arity = arity })
                     translated_args
           else if applied < arity then
             let remaining = arity - applied in
             let vars = fresh_vars env remaining "P" in
             let all_args = translated_args @ List.map (fun v -> E_var v) vars in
             E_fun vars (E_apply (E_fname { fn_name = fn; fn_arity = arity })
                                 all_args)
           else
             let (first_args, rest_args) = split_at arity translated_args in
             E_apply (E_apply (E_fname { fn_name = fn; fn_arity = arity })
                              first_args)
                     rest_args
         else
           let erl_mod = NameMangling.mangle_module mod_path in
           let arity = get_arity env path applied in
           if arity = 0 || applied = arity then
             remote_call erl_mod fn translated_args
           else if applied < arity then
             let remaining = arity - applied in
             let vars = fresh_vars env remaining "P" in
             let all_args = translated_args @ List.map (fun v -> E_var v) vars in
             E_fun vars (remote_call erl_mod fn all_args)
           else
             let (first_args, rest_args) = split_at arity translated_args in
             E_apply (remote_call erl_mod fn first_args) rest_args)
  | _ ->
    let translated_args = List.map (translate_expr env) args in
    E_apply (translate_expr env f) translated_args

and translate_short_circuit (env : env) (is_and : bool) (args : list FstarAst.expr)
  : ML CoreErlang.expr =
  let op_name = if is_and then "&&" else "||" in
  match args with
  | [a; b] ->
    make_short_circuit_case is_and (translate_expr env a) (translate_expr env b)
  | [a] ->
    let vb = fresh_var env "B" in
    E_fun [vb] (make_short_circuit_case is_and (translate_expr env a) (E_var vb))
  | [] ->
    raise (Translation_error (op_name ^ " applied with no arguments"))
  | _ ->
    raise (Translation_error
      (op_name ^ " is binary but received "
       ^ string_of_int (List.length args) ^ " arguments"))

and translate_fun (env : env) (binders : list FstarAst.binder) (body : FstarAst.expr)
  : ML CoreErlang.expr =
  let vars = List.map (fun (b : FstarAst.binder) ->
    NameMangling.mangle_var b.b_name) binders in
  let body' = translate_expr env body in
  let rec collapse (acc : list string) (e : CoreErlang.expr) : ML CoreErlang.expr =
    match e with
    | E_fun more_vars inner ->
      (* List.rev_append in FStar.List.Tot is a lemma; use explicit
         reverse + prepend via fold. *)
      collapse (List.fold_left (fun a x -> x :: a) acc more_vars) inner
    | _ -> E_fun (List.rev acc) e
  in
  collapse (List.rev vars) body'

and translate_match (env : env) (scrut : FstarAst.expr)
                    (branches : list FstarAst.branch) : ML CoreErlang.expr =
  let scrut' = translate_expr env scrut in
  let clauses = List.map (translate_branch env) branches in
  E_case scrut' clauses

and translate_branch (env : env) (b : FstarAst.branch) : ML CoreErlang.clause =
  let (pat, guard_opt, body) = b in
  let (pat', field_lets) = translate_pat env pat in
  let guard' =
    match guard_opt with
    | Some g -> translate_expr env g
    | None -> true_guard
  in
  let body' = translate_expr env body in
  let body_with_lets =
    List.fold_right
      (fun (nv : string & CoreErlang.expr) (acc : CoreErlang.expr) ->
         let (name, get_expr) = nv in
         E_let [name] get_expr acc)
      field_lets body'
  in
  { cl_pats = [pat']; cl_guard = guard'; cl_body = body_with_lets }

and translate_pat (env : env) (p : FstarAst.pattern)
  : ML (CoreErlang.pat & list (string & CoreErlang.expr)) =
  match p with
  | P_wild -> (Pat_wildcard, [])
  | P_const c -> (translate_const_pat c, [])
  | P_var id -> (Pat_var (NameMangling.mangle_var id), [])
  | P_ctor path pats -> translate_ctor_pat env path pats
  | P_tuple pats ->
    let (pats', lets) = translate_pat_list env pats in
    (Pat_tuple pats', lets)
  | P_record fields -> translate_record_pat env fields

and translate_pat_list (env : env) (pats : list FstarAst.pattern)
  : ML (list CoreErlang.pat & list (string & CoreErlang.expr)) =
  match pats with
  | [] -> ([], [])
  | p :: rest ->
    let (p', lets_p) = translate_pat env p in
    let (rest', lets_rest) = translate_pat_list env rest in
    (p' :: rest', lets_p @ lets_rest)

and translate_ctor_pat (env : env) (path : FstarAst.path)
                       (pats : list FstarAst.pattern)
  : ML (CoreErlang.pat & list (string & CoreErlang.expr)) =
  let (pats', lets) = translate_pat_list env pats in
  let pat =
    if Runtime.is_list_nil path then Pat_lit Lit_nil
    else if Runtime.is_list_cons path then
      (match pats' with
       | [h; t] -> Pat_cons h t
       | _ -> raise (Translation_error
           ("Cons pattern for " ^ path_to_string path
            ^ " must have exactly 2 arguments, got "
            ^ string_of_int (List.length pats'))))
    else if Runtime.is_option_none path then Pat_lit (Lit_atom "none")
    else if Runtime.is_option_some path then
      (match pats' with
       | [x] -> Pat_tuple [Pat_lit (Lit_atom "some"); x]
       | _ -> raise (Translation_error
           ("Some pattern for " ^ path_to_string path
            ^ " must have exactly 1 argument, got "
            ^ string_of_int (List.length pats'))))
    else match pats' with
      | [] -> Pat_lit (Lit_atom (NameMangling.mangle_ctor path))
      | _ -> Pat_tuple
        (Pat_lit (Lit_atom (NameMangling.mangle_ctor path)) :: pats')
  in
  (pat, lets)

and translate_record_pat (env : env) (fields : list (string & FstarAst.pattern))
  : ML (CoreErlang.pat & list (string & CoreErlang.expr)) =
  let rec_var = fresh_var env "Rec" in
  let rec collect (fs : list (string & FstarAst.pattern))
    : ML (list (string & CoreErlang.expr)) =
    match fs with
    | [] -> []
    | (field, p) :: rest ->
      match p with
      | P_wild -> collect rest
      | P_var id ->
        let name = NameMangling.mangle_var id in
        let get_expr =
          remote_call "maps" "get"
            [E_lit (Lit_atom field); E_var rec_var]
        in
        (name, get_expr) :: collect rest
      | _ ->
        raise (Translation_error
          ("record field '" ^ field
           ^ "': only variable and wildcard sub-patterns are supported"))
  in
  let lets = collect fields in
  (Pat_alias rec_var Pat_wildcard, lets)

and translate_ctor (env : env) (path : FstarAst.path)
                   (args : list FstarAst.expr) : ML CoreErlang.expr =
  let args' = List.map (translate_expr env) args in
  if Runtime.is_list_nil path then E_lit Lit_nil
  else if Runtime.is_list_cons path then
    match args' with
    | [h; t] -> E_cons h t
    | _ -> raise (Translation_error
        ("Cons expression for " ^ path_to_string path
         ^ " must have exactly 2 arguments, got "
         ^ string_of_int (List.length args')))
  else if Runtime.is_option_none path then E_lit (Lit_atom "none")
  else if Runtime.is_option_some path then
    (match args' with
     | [x] -> E_tuple [E_lit (Lit_atom "some"); x]
     | _ -> raise (Translation_error
         ("Some expression for " ^ path_to_string path
          ^ " must have exactly 1 argument, got "
          ^ string_of_int (List.length args'))))
  else match args' with
    | [] -> E_lit (Lit_atom (NameMangling.mangle_ctor path))
    | _ -> E_tuple
      (E_lit (Lit_atom (NameMangling.mangle_ctor path)) :: args')

and translate_record (env : env) (fields : list (string & FstarAst.expr))
  : ML CoreErlang.expr =
  let pairs = List.map (fun (kv : string & FstarAst.expr) ->
    let (k, v) = kv in
    E_tuple [E_lit (Lit_atom k); translate_expr env v]
  ) fields in
  let list_expr = List.fold_right
    (fun (p : CoreErlang.expr) (acc : CoreErlang.expr) -> E_cons p acc)
    pairs (E_lit Lit_nil) in
  remote_call "maps" "from_list" [list_expr]

and translate_proj (env : env) (e : FstarAst.expr) (field : string)
  : ML CoreErlang.expr =
  remote_call "maps" "get" [E_lit (Lit_atom field); translate_expr env e]

and translate_if (env : env) (cond : FstarAst.expr) (then_e : FstarAst.expr)
                 (else_opt : option FstarAst.expr) : ML CoreErlang.expr =
  let cond' = translate_expr env cond in
  let then_val = translate_expr env then_e in
  let else_val =
    match else_opt with
    | Some e -> translate_expr env e
    | None -> E_lit (Lit_atom "ok")
  in
  make_bool_case cond' then_val else_val

(* ── Module-level translation ─────────────────────────────────────── *)

let translate_top_let (env : env) (binding : FstarAst.let_binding)
  : ML (list CoreErlang.fundef) =
  let (_flavor, defs) = binding in
  List.map (fun (def : FstarAst.let_def) ->
    let name = NameMangling.mangle_fun_name def.ld_name in
    let arity = arity_of_let_def def in
    let body = translate_def env def in
    let wrapped =
      match body with
      | E_fun _ _ -> body
      | _ -> E_fun [] body
    in
    { fd_name = { fn_name = name; fn_arity = arity }; fd_body = wrapped }
  ) defs

let translate_module_warnings (m : FstarAst.fstar_module)
  : ML (CoreErlang.cerl_module & list warning) =
  let env0 = empty_env m.m_name in
  let env =
    List.fold_left (fun env item ->
      match item with
      | MI_let (_, defs) -> List.fold_left register_let_def env defs
      | _ -> env
    ) env0 m.m_body
  in
  let warnings =
    List.collect (fun item ->
      match item with
      | MI_exn name _ -> [Warn_exception_dropped name]
      | _ -> []
    ) m.m_body
  in
  let defs =
    List.collect (fun item ->
      match item with
      | MI_let binding -> translate_top_let env binding
      | MI_type _ -> []
      | MI_exn _ _ -> []
    ) m.m_body
  in
  let exports = List.map (fun (d : CoreErlang.fundef) -> d.fd_name) defs in
  let cerl = {
    mod_name = NameMangling.mangle_module m.m_name;
    mod_exports = exports;
    mod_defs = defs;
  } in
  (cerl, warnings)

let translate_module (m : FstarAst.fstar_module) : ML CoreErlang.cerl_module =
  let (cerl, warnings) = translate_module_warnings m in
  List.iter (fun w ->
    FStar.IO.print_string ("warning: " ^ pp_warning w ^ "\n")
  ) warnings;
  cerl
