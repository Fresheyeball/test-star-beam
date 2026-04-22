module Emit

(** Core Erlang pretty-printer.
    Takes a cerl_module and produces valid .core text that erlc accepts. *)

open CoreErlang
open FStar.String
open FStar.List.Tot

let atom (s : string) : string = "'" ^ s ^ "'"

let fname_str (f : fname) : string =
  atom f.fn_name ^ "/" ^ string_of_int f.fn_arity

let join (sep : string) (xs : list string) : string =
  String.concat sep xs

(** Escape special characters in a string literal *)
let escape_char_str (c : FStar.Char.char) : string =
  if c = '\\' then "\\\\"
  else if c = '"' then "\\\""
  else if c = '\n' then "\\n"
  else if c = '\t' then "\\t"
  else if c = '\r' then "\\r"
  else string_of_char c

let escape_string (s : string) : string =
  String.concat "" (List.Tot.map escape_char_str (list_of_string s))

let rec emit_literal (l : literal) : Tot string =
  match l with
  | Lit_atom s -> atom s
  | Lit_integer s -> s
  | Lit_string s -> "\"" ^ escape_string s ^ "\""
  | Lit_nil -> "[]"

let rec emit_constant (c : constant) : Tot string (decreases c) =
  match c with
  | Const_lit l -> emit_literal l
  | Const_tuple cs -> "{" ^ join ", " (List.Tot.map emit_constant cs) ^ "}"
  | Const_cons h t -> "[" ^ emit_constant h ^ " | " ^ emit_constant t ^ "]"

let rec emit_pat (p : pat) : Tot string (decreases p) =
  match p with
  | Pat_var v -> v
  | Pat_lit l -> emit_literal l
  | Pat_tuple ps -> "{" ^ join ", " (List.Tot.map emit_pat ps) ^ "}"
  | Pat_cons h t -> "[" ^ emit_pat h ^ " | " ^ emit_pat t ^ "]"
  | Pat_wildcard -> "_"
  | Pat_alias v p -> v ^ " = " ^ emit_pat p

let rec emit_expr (e : expr) : Dv string =
  match e with
  | E_lit l -> emit_literal l
  | E_var v -> v
  | E_fname f -> fname_str f
  | E_tuple es -> "{" ^ join ", " (List.map emit_expr es) ^ "}"
  | E_cons h t -> "[" ^ emit_expr h ^ " | " ^ emit_expr t ^ "]"
  | E_fun vars body ->
    "fun (" ^ join ", " vars ^ ") ->\n          " ^ emit_expr body
  | E_let vars arg body ->
    let lhs = match vars with
      | [v] -> v
      | vs -> "<" ^ join ", " vs ^ ">"
    in
    "let " ^ lhs ^ " =\n            " ^ emit_expr arg
    ^ "\n        in  " ^ emit_expr body
  | E_letrec defs body ->
    "letrec " ^ join "\n               " (List.map emit_fundef defs)
    ^ "\n        in  " ^ emit_expr body
  | E_case scrut clauses ->
    "case " ^ emit_expr scrut ^ " of\n"
    ^ join "\n" (List.map (fun c -> "          " ^ emit_clause c) clauses)
    ^ "\n        end"
  | E_apply f args ->
    "apply " ^ emit_expr f
    ^ " (" ^ join ", " (List.map emit_expr args) ^ ")"
  | E_call m f args ->
    "call " ^ emit_expr m ^ ":" ^ emit_expr f
    ^ " (" ^ join ", " (List.map emit_expr args) ^ ")"
  | E_primop name args ->
    "primop " ^ atom name
    ^ " (" ^ join ", " (List.map emit_expr args) ^ ")"
  | E_try e vars body evars handler ->
    "try " ^ emit_expr e
    ^ " of <" ^ join ", " vars ^ "> -> " ^ emit_expr body
    ^ "\n        catch <" ^ join ", " evars ^ "> -> " ^ emit_expr handler
  | E_receive clauses timeout action ->
    "receive\n"
    ^ join "\n" (List.map (fun c -> "          " ^ emit_clause c) clauses)
    ^ "\n        after " ^ emit_expr timeout ^ " -> " ^ emit_expr action
  | E_seq a b ->
    "do  " ^ emit_expr a ^ "\n        " ^ emit_expr b
  | E_catch e ->
    "catch " ^ emit_expr e

and emit_clause (c : clause) : Dv string =
  let pats = match c.cl_pats with
    | [p] -> emit_pat p
    | ps -> "<" ^ join ", " (List.map emit_pat ps) ^ ">"
  in
  pats ^ " when " ^ emit_expr c.cl_guard
  ^ " ->\n              " ^ emit_expr c.cl_body

and emit_fundef (d : fundef) : Dv string =
  fname_str d.fd_name ^ " =\n            " ^ emit_expr d.fd_body

let emit_attr (kv : string & constant) : string =
  let (name, value) = kv in
  atom name ^ " = " ^ emit_constant value

let emit_module (m : cerl_module) : Dv string =
  "module " ^ atom m.mod_name ^ " ["
  ^ join ",\n                    " (List.map fname_str m.mod_exports)
  ^ "]\n"
  ^ "    attributes [" ^ join ",\n                    " (List.map emit_attr m.mod_attrs) ^ "]\n\n"
  ^ join "\n\n"
      (List.map (fun (d : fundef) ->
         fname_str d.fd_name ^ " =\n    " ^ emit_expr d.fd_body
       ) m.mod_defs)
  ^ "\nend\n"
