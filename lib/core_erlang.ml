(** Core Erlang AST — faithful representation of the Core Erlang 1.0.3 IR.
    This is the compilation target. Everything ends up here. *)

type literal =
  | Lit_atom of string
  | Lit_integer of string  (* string to support arbitrary-precision BEAM integers *)
  | Lit_string of string
  | Lit_nil

type fname = { fn_name : string; fn_arity : int }

type pat =
  | Pat_var of string
  | Pat_lit of literal
  | Pat_tuple of pat list
  | Pat_cons of pat * pat
  | Pat_wildcard
  | Pat_alias of string * pat
    (** [Pat_alias (v, p)] emits Core Erlang's [v = p] — matches [p] and
        also binds the matched value to [v]. Used to bring record scrutinees
        into scope for field extraction. *)

type expr =
  | E_lit of literal
  | E_var of string
  | E_fname of fname
  | E_tuple of expr list
  | E_cons of expr * expr
  | E_fun of string list * expr
  | E_let of string list * expr * expr
  | E_letrec of fundef list * expr
  | E_case of expr * clause list
  | E_apply of expr * expr list
  | E_call of expr * expr * expr list
  | E_primop of string * expr list
  | E_try of expr * string list * expr * string list * expr
  | E_receive of clause list * expr * expr
  | E_seq of expr * expr
  | E_catch of expr

and clause = { cl_pats : pat list; cl_guard : expr; cl_body : expr }

and fundef = { fd_name : fname; fd_body : expr }

type constant =
  | Const_lit of literal
  | Const_tuple of constant list
  | Const_cons of constant * constant

type cerl_module = {
  mod_name : string;
  mod_exports : fname list;
  mod_attrs : (string * constant) list;
  mod_defs : fundef list;
}

let true_guard = E_lit (Lit_atom "true")
