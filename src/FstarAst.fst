module FstarAst

(** Our own clean AST types mirroring F*'s extraction ML syntax.
    Zero dependency on fstar.compiler — this is the interface
    between ingestion and translation. *)

type ident = string

type path = list string & string

noeq
type ty =
  | Ty_var : ident -> ty
  | Ty_fun : ty -> ty -> ty
  | Ty_named : list ty -> path -> ty
  | Ty_tuple : list ty -> ty
  | Ty_top : ty

type constant =
  | C_unit : constant
  | C_bool : bool -> constant
  | C_int : string -> constant
  | C_string : string -> constant
  | C_char : FStar.Char.char -> constant

noeq
type pattern =
  | P_wild : pattern
  | P_const : constant -> pattern
  | P_var : ident -> pattern
  | P_ctor : path -> list pattern -> pattern
  | P_tuple : list pattern -> pattern
  | P_record : list (string & pattern) -> pattern

noeq
type expr =
  | E_const : constant -> expr
  | E_var : ident -> expr
  | E_name : path -> expr
  | E_let : let_binding -> expr -> expr
  | E_app : expr -> list expr -> expr
  | E_fun : list binder -> expr -> expr
  | E_match : expr -> list branch -> expr
  | E_ctor : path -> list expr -> expr
  | E_tuple : list expr -> expr
  | E_record : list (string & expr) -> expr
  | E_proj : expr -> string -> expr
  | E_if : expr -> expr -> option expr -> expr
  | E_seq : expr -> expr -> expr
  | E_coerce : expr -> expr

and binder = { b_name : ident; b_ty : ty }

and branch = pattern & option expr & expr

and let_binding = let_flavor & list let_def

and let_flavor = | Rec | NonRec

and let_def = {
  ld_name : ident;
  ld_tysc : option (list ident & ty);
  ld_add_unit : bool;
  ld_body : expr;
}

noeq
type ty_body =
  | TD_abbrev : ty -> ty_body
  | TD_record : list (string & ty) -> ty_body
  | TD_variant : list (string & list ty) -> ty_body

noeq
type module_item =
  | MI_type : list (string & list ident & option ty_body) -> module_item
  | MI_let : let_binding -> module_item
  | MI_exn : string -> list ty -> module_item

noeq
type fstar_module = {
  m_name : list string;
  m_deps : list string;
  m_body : list module_item;
}

(** Determine function arity from type annotation *)
let rec arity_of_ty (t : ty) : Tot nat (decreases t) =
  match t with
  | Ty_fun _ ret -> 1 + arity_of_ty ret
  | _ -> 0
