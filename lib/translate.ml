(** The core translation engine: Fstar_ast.fstar_module → Core_erlang.cerl_module *)

module FA = Fstar_ast
module CE = Core_erlang

type env = {
  current_module : string list;
  fresh_counter : int;
  ctor_arities : (FA.path * int) list;
  fun_arities : (FA.path * int) list;
  (* Top-level value bindings (arity 0, no explicit unit arg). Core Erlang
     modules only export functions, so these get emitted as zero-arity
     fundefs — [translate_name] auto-applies references to them so callers
     receive the stored value rather than a function reference. *)
  value_bindings : FA.path list;
}

let empty_env mod_name = {
  current_module = mod_name;
  fresh_counter = 0;
  ctor_arities = [];
  fun_arities = [];
  value_bindings = [];
}

let fresh_var env prefix =
  let name = Printf.sprintf "_%s_%d" prefix env.fresh_counter in
  (name, { env with fresh_counter = env.fresh_counter + 1 })

let fresh_vars env n prefix =
  let rec go acc env_acc = function
    | 0 -> (List.rev acc, env_acc)
    | k ->
      let (v, env') = fresh_var env_acc prefix in
      go (v :: acc) env' (k - 1)
  in
  go [] env n

(** Register constructor arities from type declarations *)
let register_ctors env items =
  let collect_item env = function
    | FA.MI_type decls ->
      List.fold_left (fun env (_name, _params, body_opt) ->
        match body_opt with
        | Some (FA.TD_variant ctors) ->
          List.fold_left (fun env (cname, args) ->
            let path = (env.current_module, cname) in
            { env with ctor_arities = (path, List.length args) :: env.ctor_arities }
          ) env ctors
        | _ -> env
      ) env decls
    | _ -> env
  in
  List.fold_left collect_item env items

(** Count leading lambdas in an expression — arity fallback when the type
    annotation is missing. *)
let rec count_lambdas_top = function
  | FA.E_fun (binders, body) -> List.length binders + count_lambdas_top body
  | _ -> 0

(** Compute the declared arity of a top-level let binding: from the type
    if present, otherwise count leading lambdas. [ld_add_unit] forces ≥ 1. *)
let arity_of_let_def (def : FA.let_def) =
  let base = match def.FA.ld_tysc with
    | Some (_tvars, ty) -> FA.arity_of_ty ty
    | None -> count_lambdas_top def.FA.ld_body
  in
  if def.FA.ld_add_unit then max 1 base else base

(** Register a top-level let binding: record its arity and (if it is a
    nullary value binding) its path so references auto-apply. *)
let register_let_def env (def : FA.let_def) =
  let arity = arity_of_let_def def in
  let path = (env.current_module, def.FA.ld_name) in
  let fun_arities = (path, arity) :: env.fun_arities in
  let value_bindings =
    if (not def.FA.ld_add_unit) && arity = 0
    then path :: env.value_bindings
    else env.value_bindings
  in
  { env with fun_arities; value_bindings }

(** Register function arities from type annotations — arity-only shim
    retained for any callers that don't carry the full let_def. *)
let register_fun_arity env name tysc add_unit =
  match tysc with
  | Some (_tvars, ty) ->
    let arity = FA.arity_of_ty ty in
    let arity = if add_unit then max 1 arity else arity in
    let path = (env.current_module, name) in
    let fun_arities = (path, arity) :: env.fun_arities in
    let value_bindings =
      if (not add_unit) && arity = 0
      then path :: env.value_bindings
      else env.value_bindings
    in
    { env with fun_arities; value_bindings }
  | None -> env

let lookup_arity env path =
  List.assoc_opt path env.fun_arities

let get_arity env path default =
  match lookup_arity env path with Some a -> a | None -> default

(* ── Shared helpers ────────────────────────────────────────────── *)

(** Build a Core Erlang remote call: call 'mod':'fun'(args) *)
let remote_call erl_mod erl_fun args =
  CE.E_call (CE.E_lit (Lit_atom erl_mod), CE.E_lit (Lit_atom erl_fun), args)

(** Build a case expression dispatching on a boolean: true → t, false → f *)
let make_bool_case scrut true_body false_body =
  CE.E_case (scrut,
    [ CE.{ cl_pats = [Pat_lit (Lit_atom "true")];
           cl_guard = true_guard; cl_body = true_body }
    ; CE.{ cl_pats = [Pat_lit (Lit_atom "false")];
           cl_guard = true_guard; cl_body = false_body }
    ])

(** Build a short-circuit boolean case.
    is_and=true  : case scrut of 'true' -> eval_branch; 'false' -> 'false' end
    is_and=false : case scrut of 'true' -> 'true'; 'false' -> eval_branch end *)
let make_short_circuit_case is_and scrut eval_branch =
  if is_and then
    make_bool_case scrut eval_branch (CE.E_lit (Lit_atom "false"))
  else
    make_bool_case scrut (CE.E_lit (Lit_atom "true")) eval_branch

(** Split a list at position n — single pass *)
let split_at n xs =
  let rec go acc i = function
    | [] -> (List.rev acc, [])
    | _ as rest when i = 0 -> (List.rev acc, rest)
    | x :: xs -> go (x :: acc) (i - 1) xs
  in
  go [] n xs

(* ── Expression translation ────────────────────────────────────── *)

let translate_const = function
  | FA.C_unit   -> CE.E_lit (Lit_atom "ok")
  | FA.C_bool b -> CE.E_lit (Lit_atom (if b then "true" else "false"))
  | FA.C_int s  -> CE.E_lit (Lit_integer s)
  | FA.C_string s ->
    remote_call "erlang" "list_to_binary" [CE.E_lit (Lit_string s)]
  | FA.C_char c -> CE.E_lit (Lit_integer (string_of_int (Char.code c)))

let rec translate_expr env = function
  | FA.E_const c -> translate_const c
  | FA.E_var id -> CE.E_var (Name_mangling.mangle_var id)
  | FA.E_name path -> translate_name env path
  | FA.E_let (binding, body) -> translate_let env binding body
  | FA.E_app (f, args) -> translate_app env f args
  | FA.E_fun (binders, body) -> translate_fun env binders body
  | FA.E_match (scrut, branches) -> translate_match env scrut branches
  | FA.E_ctor (path, args) -> translate_ctor env path args
  | FA.E_tuple es -> CE.E_tuple (List.map (translate_expr env) es)
  | FA.E_record fields -> translate_record env fields
  | FA.E_proj (e, field) -> translate_proj env e field
  | FA.E_if (c, t, e_opt) -> translate_if env c t e_opt
  | FA.E_seq (a, b) -> CE.E_seq (translate_expr env a, translate_expr env b)
  | FA.E_coerce e -> translate_expr env e

(** Named reference — either a builtin, local, or remote function *)
and translate_name env ((mod_path, name) as path) =
  match Runtime.lookup path with
  | Some b ->
    let (vars, _env') = fresh_vars env b.arity "A" in
    CE.E_fun (vars, remote_call b.erl_mod b.erl_fun
      (List.map (fun v -> CE.E_var v) vars))
  | None ->
    begin match Runtime.is_short_circuit_op path with
    | Some _ -> translate_short_circuit_ref env path
    | None ->
      let fn = Name_mangling.mangle_fun_name name in
      let arity = get_arity env path 0 in
      if mod_path = env.current_module then
        (* Top-level value bindings (arity 0, no add_unit) are emitted as
           zero-arity fundefs; referencing them bare should yield the
           stored value, not a function reference — so auto-apply. *)
        if List.mem path env.value_bindings then
          CE.E_apply (CE.E_fname { fn_name = fn; fn_arity = 0 }, [])
        else
          CE.E_fname { fn_name = fn; fn_arity = arity }
      else
        let erl_mod = Name_mangling.mangle_module mod_path in
        (* Cross-module: in F*, a nullary [unit -> T] function always has
           [add_unit = true] and arity ≥ 1, so an arity-0 remote path is
           necessarily a value binding. Emit the bare remote call — no
           eta-wrap — otherwise we'd recreate the thunk bug across module
           boundaries. *)
        if arity = 0 then
          remote_call erl_mod fn []
        else
          let (vars, _env') = fresh_vars env arity "A" in
          CE.E_fun (vars, remote_call erl_mod fn
            (List.map (fun v -> CE.E_var v) vars))
    end

(** Eta-expand a short-circuit operator when referenced without application *)
and translate_short_circuit_ref env path =
  let is_and = match Runtime.is_short_circuit_op path with
    | Some b -> b
    | None -> assert false (* only called when is_short_circuit_op matched *)
  in
  let (va, env') = fresh_var env "A" in
  let (vb, _env'') = fresh_var env' "B" in
  CE.E_fun ([va; vb], make_short_circuit_case is_and (CE.E_var va) (CE.E_var vb))

(** Let binding — non-recursive becomes E_let, recursive becomes E_letrec *)
and translate_let env (flavor, defs) body =
  let body' = translate_expr env body in
  match flavor with
  | FA.NonRec ->
    List.fold_right (fun def acc ->
      let name = Name_mangling.mangle_var def.FA.ld_name in
      let rhs = translate_def env def in
      CE.E_let ([name], rhs, acc)
    ) defs body'
  | FA.Rec ->
    let fundefs = List.map (fun def ->
      let name = Name_mangling.mangle_fun_name def.FA.ld_name in
      let arity = match def.FA.ld_tysc with
        | Some (_tvars, ty) -> FA.arity_of_ty ty
        | None -> count_lambdas def.FA.ld_body
      in
      let body_expr = translate_def env def in
      CE.{ fd_name = { fn_name = name; fn_arity = arity }; fd_body = body_expr }
    ) defs in
    CE.E_letrec (fundefs, body')

and translate_def env (def : FA.let_def) =
  let body = translate_expr env def.ld_body in
  if def.ld_add_unit then
    CE.E_fun (["_unit"], body)
  else
    body

(** Count nested lambdas to determine arity when type annotation is missing *)
and count_lambdas = function
  | FA.E_fun (binders, body) -> List.length binders + count_lambdas body
  | _ -> 0

(** Function application — handle builtins, short-circuit ops, saturated/partial/over *)
and translate_app env f args =
  match f with
  | FA.E_name path ->
    begin match Runtime.is_short_circuit_op path with
    | Some is_and ->
      translate_short_circuit env is_and args
    | None ->
      let translated_args = List.map (translate_expr env) args in
      begin match Runtime.lookup path with
      | Some b ->
        let applied = List.length args in
        if applied = b.arity then
          remote_call b.erl_mod b.erl_fun translated_args
        else if applied < b.arity then
          let remaining = b.arity - applied in
          let (vars, _env') = fresh_vars env remaining "P" in
          let all_args = translated_args @ List.map (fun v -> CE.E_var v) vars in
          CE.E_fun (vars, remote_call b.erl_mod b.erl_fun all_args)
        else
          let (first_args, rest_args) = split_at b.arity translated_args in
          CE.E_apply (remote_call b.erl_mod b.erl_fun first_args, rest_args)
      | None ->
        let (mod_path, name) = path in
        let fn = Name_mangling.mangle_fun_name name in
        let applied = List.length args in
        if mod_path = env.current_module then
          let arity = get_arity env path applied in
          if applied = arity then
            CE.E_apply
              (CE.E_fname { fn_name = fn; fn_arity = arity },
               translated_args)
          else if applied < arity then
            (* Partial application: eta-expand with fresh vars for the
               missing args so the closure captures the supplied ones. *)
            let remaining = arity - applied in
            let (vars, _env') = fresh_vars env remaining "P" in
            let all_args =
              translated_args @ List.map (fun v -> CE.E_var v) vars in
            CE.E_fun (vars,
              CE.E_apply
                (CE.E_fname { fn_name = fn; fn_arity = arity }, all_args))
          else
            (* Over-application: apply the returned function to the extras. *)
            let (first_args, rest_args) = split_at arity translated_args in
            CE.E_apply
              (CE.E_apply
                (CE.E_fname { fn_name = fn; fn_arity = arity }, first_args),
               rest_args)
        else
          let erl_mod = Name_mangling.mangle_module mod_path in
          let arity = get_arity env path applied in
          if arity = 0 || applied = arity then
            (* Arity unknown (0 default) or fully applied: plain remote call. *)
            remote_call erl_mod fn translated_args
          else if applied < arity then
            let remaining = arity - applied in
            let (vars, _env') = fresh_vars env remaining "P" in
            let all_args =
              translated_args @ List.map (fun v -> CE.E_var v) vars in
            CE.E_fun (vars, remote_call erl_mod fn all_args)
          else
            let (first_args, rest_args) = split_at arity translated_args in
            CE.E_apply (remote_call erl_mod fn first_args, rest_args)
      end
    end
  | _ ->
    let translated_args = List.map (translate_expr env) args in
    CE.E_apply (translate_expr env f, translated_args)

(** Short-circuit && and || — desugar to case expressions *)
and translate_short_circuit env is_and args =
  match args with
  | [a; b] ->
    make_short_circuit_case is_and (translate_expr env a) (translate_expr env b)
  | [a] ->
    let (vb, _env') = fresh_var env "B" in
    CE.E_fun ([vb], make_short_circuit_case is_and (translate_expr env a) (CE.E_var vb))
  | _ -> assert false (* &&/|| are binary operators *)

(** Lambda — collapse nested lambdas into single multi-arg fun *)
and translate_fun env binders body =
  let vars = List.map (fun b -> Name_mangling.mangle_var b.FA.b_name) binders in
  let body' = translate_expr env body in
  let rec collapse acc = function
    | CE.E_fun (more_vars, inner) -> collapse (List.rev_append more_vars acc) inner
    | e -> CE.E_fun (List.rev acc, e)
  in
  collapse (List.rev vars) body'

(** Pattern matching — F* match becomes Core Erlang case *)
and translate_match env scrut branches =
  let scrut' = translate_expr env scrut in
  let clauses = List.map (translate_branch env) branches in
  CE.E_case (scrut', clauses)

and translate_branch env (pat, guard_opt, body) =
  let pat' = translate_pat env pat in
  let guard' = match guard_opt with
    | Some g -> translate_expr env g
    | None -> CE.true_guard
  in
  let body' = translate_expr env body in
  CE.{ cl_pats = [pat']; cl_guard = guard'; cl_body = body' }

(** Pattern translation — mirrors ADT encoding *)
and translate_pat env = function
  | FA.P_wild -> CE.Pat_wildcard
  | FA.P_const c -> translate_const_pat c
  | FA.P_var id -> CE.Pat_var (Name_mangling.mangle_var id)
  | FA.P_ctor (path, pats) -> translate_ctor_pat env path pats
  | FA.P_tuple pats -> CE.Pat_tuple (List.map (translate_pat env) pats)
  | FA.P_record fields -> translate_record_pat env fields

and translate_const_pat = function
  | FA.C_unit   -> CE.Pat_lit (Lit_atom "ok")
  | FA.C_bool b -> CE.Pat_lit (Lit_atom (if b then "true" else "false"))
  | FA.C_int s  -> CE.Pat_lit (Lit_integer s)
  | FA.C_string s -> CE.Pat_lit (Lit_string s)
  | FA.C_char c -> CE.Pat_lit (Lit_integer (string_of_int (Char.code c)))

(** Constructor pattern — special-case lists and options *)
and translate_ctor_pat env path pats =
  let pats' = List.map (translate_pat env) pats in
  if Runtime.is_list_nil path then CE.Pat_lit Lit_nil
  else if Runtime.is_list_cons path then
    begin match pats' with
    | [h; t] -> CE.Pat_cons (h, t)
    | _ -> assert false (* Cons always has exactly 2 args *)
    end
  else if Runtime.is_option_none path then CE.Pat_lit (Lit_atom "none")
  else if Runtime.is_option_some path then
    begin match pats' with
    | [x] -> CE.Pat_tuple [CE.Pat_lit (Lit_atom "some"); x]
    | _ -> assert false (* Some always has exactly 1 arg *)
    end
  else match pats' with
    | [] -> CE.Pat_lit (Lit_atom (Name_mangling.mangle_ctor path))
    | _ -> CE.Pat_tuple (CE.Pat_lit (Lit_atom (Name_mangling.mangle_ctor path)) :: pats')

(** Record pattern — Core Erlang lacks map patterns, so we use wildcard
    and let the body extract fields via maps:get *)
and translate_record_pat _env _fields =
  CE.Pat_wildcard

(** Constructor expression — mirrors pattern encoding *)
and translate_ctor env path args =
  let args' = List.map (translate_expr env) args in
  if Runtime.is_list_nil path then CE.E_lit Lit_nil
  else if Runtime.is_list_cons path then
    begin match args' with
    | [h; t] -> CE.E_cons (h, t)
    | _ -> assert false (* Cons always has exactly 2 args *)
    end
  else if Runtime.is_option_none path then CE.E_lit (Lit_atom "none")
  else if Runtime.is_option_some path then
    begin match args' with
    | [x] -> CE.E_tuple [CE.E_lit (Lit_atom "some"); x]
    | _ -> assert false (* Some always has exactly 1 arg *)
    end
  else match args' with
    | [] -> CE.E_lit (Lit_atom (Name_mangling.mangle_ctor path))
    | _ -> CE.E_tuple (CE.E_lit (Lit_atom (Name_mangling.mangle_ctor path)) :: args')

(** Record construction — maps:from_list *)
and translate_record env fields =
  let pairs = List.map (fun (k, v) ->
    CE.E_tuple [CE.E_lit (Lit_atom k); translate_expr env v]
  ) fields in
  let list_expr = List.fold_right (fun p acc -> CE.E_cons (p, acc)) pairs (CE.E_lit Lit_nil) in
  remote_call "maps" "from_list" [list_expr]

(** Record projection — maps:get *)
and translate_proj env e field =
  remote_call "maps" "get" [CE.E_lit (Lit_atom field); translate_expr env e]

(** If-then-else — desugar to case on true/false *)
and translate_if env cond then_e else_opt =
  let cond' = translate_expr env cond in
  let then' = translate_expr env then_e in
  let else' = match else_opt with
    | Some e -> translate_expr env e
    | None -> CE.E_lit (Lit_atom "ok")
  in
  make_bool_case cond' then' else'

(* ── Module-level translation ──────────────────────────────────── *)

(** Translate a top-level let binding to function definitions.
    Top-level defs in Core Erlang are implicitly mutually recursive,
    so Rec vs NonRec doesn't matter at this level — both produce
    the same top-level fundef list. *)
let translate_top_let env (_flavor, defs) =
  List.filter_map (fun (def : FA.let_def) ->
    let name = Name_mangling.mangle_fun_name def.FA.ld_name in
    let arity = match def.FA.ld_tysc with
      | Some (_tvars, ty) -> FA.arity_of_ty ty
      | None -> count_lambdas def.FA.ld_body
    in
    let arity = if def.FA.ld_add_unit then max 1 arity else arity in
    let body = translate_def env def in
    let body = match body with
      | CE.E_fun _ -> body
      | _ -> CE.E_fun ([], body)
    in
    Some CE.{ fd_name = { fn_name = name; fn_arity = arity }; fd_body = body }
  ) defs

(** Translate an entire F* module to Core Erlang *)
let translate_module (m : FA.fstar_module) : CE.cerl_module =
  let env = empty_env m.m_name in
  let env = register_ctors env m.m_body in
  let env = List.fold_left (fun env item ->
    match item with
    | FA.MI_let (_flavor, defs) ->
      List.fold_left register_let_def env defs
    | _ -> env
  ) env m.m_body in
  let defs = List.concat_map (fun item ->
    match item with
    | FA.MI_let binding -> translate_top_let env binding
    | FA.MI_type _ -> []
    | FA.MI_exn _ -> []
  ) m.m_body in
  let exports = List.map (fun d -> d.CE.fd_name) defs in
  CE.{
    mod_name = Name_mangling.mangle_module m.m_name;
    mod_exports = exports;
    mod_attrs = [];
    mod_defs = defs;
  }
