module CoreErlang

(** Core Erlang AST — a faithful representation of the Core Erlang 1.0.3 IR.
    This is the compilation target. Everything ends up here. *)

type literal =
  | Lit_atom : string -> literal
  | Lit_integer : string -> literal  (* string for arbitrary-precision BEAM integers *)
  | Lit_string : string -> literal
  | Lit_nil : literal

(* [fn_arity] stays [int] rather than [nat] so the extracted OCaml uses
   native [int] instead of [Z.t]; arities are bounded by the module's
   function count and negative values are rejected at AST-construction
   time in the [lib/] callers (not a verification property, yet). *)
type fname = { fn_name : string; fn_arity : int }

noeq
type pat =
  | Pat_var : string -> pat
  | Pat_lit : literal -> pat
  | Pat_tuple : list pat -> pat
  | Pat_cons : pat -> pat -> pat
  | Pat_wildcard : pat
  | Pat_alias : string -> pat -> pat

noeq
type expr =
  | E_lit : literal -> expr
  | E_var : string -> expr
  | E_fname : fname -> expr
  | E_tuple : list expr -> expr
  | E_cons : expr -> expr -> expr
  | E_fun : list string -> expr -> expr
  | E_let : list string -> expr -> expr -> expr
  | E_letrec : list fundef -> expr -> expr
  | E_case : expr -> list clause -> expr
  | E_apply : expr -> list expr -> expr
  | E_call : expr -> expr -> list expr -> expr
  | E_primop : string -> list expr -> expr
  | E_try : expr -> list string -> expr -> list string -> expr -> expr
  | E_receive : list clause -> expr -> expr -> expr
  | E_seq : expr -> expr -> expr
  | E_catch : expr -> expr

and clause = { cl_pats : list pat; cl_guard : expr; cl_body : expr }

and fundef = { fd_name : fname; fd_body : expr }

noeq
type cerl_module = {
  mod_name : string;
  mod_exports : list fname;
  mod_defs : list fundef;
}

let true_guard : expr = E_lit (Lit_atom "true")
