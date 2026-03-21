(** Our own clean AST types mirroring F*'s extraction ML syntax.
    Zero dependency on fstar.compiler — this is the interface
    between ingestion and translation. *)

type ident = string

type path = string list * string

type ty =
  | Ty_var of ident
  | Ty_fun of ty * ty
  | Ty_named of ty list * path
  | Ty_tuple of ty list
  | Ty_top

type constant =
  | C_unit
  | C_bool of bool
  | C_int of string
  | C_string of string
  | C_char of char

type pattern =
  | P_wild
  | P_const of constant
  | P_var of ident
  | P_ctor of path * pattern list
  | P_tuple of pattern list
  | P_record of (string * pattern) list

type expr =
  | E_const of constant
  | E_var of ident
  | E_name of path
  | E_let of let_binding * expr
  | E_app of expr * expr list
  | E_fun of binder list * expr
  | E_match of expr * branch list
  | E_ctor of path * expr list
  | E_tuple of expr list
  | E_record of (string * expr) list
  | E_proj of expr * string
  | E_if of expr * expr * expr option
  | E_seq of expr * expr
  | E_coerce of expr

and binder = { b_name : ident; b_ty : ty }

and branch = pattern * expr option * expr

and let_binding = let_flavor * let_def list

and let_flavor = Rec | NonRec

and let_def = {
  ld_name : ident;
  ld_tysc : (ident list * ty) option;
  ld_add_unit : bool;
  ld_body : expr;
}

type ty_body =
  | TD_abbrev of ty
  | TD_record of (string * ty) list
  | TD_variant of (string * ty list) list

type module_item =
  | MI_type of (string * ident list * ty_body option) list
  | MI_let of let_binding
  | MI_exn of string * ty list

type fstar_module = {
  m_name : string list;
  m_deps : string list;
  m_body : module_item list;
}

(** Determine function arity from type annotation *)
let rec arity_of_ty = function
  | Ty_fun (_, ret) -> 1 + arity_of_ty ret
  | _ -> 0
