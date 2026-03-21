(** Core Erlang pretty-printer.
    Takes a cerl_module and produces valid .core text that erlc accepts. *)

open Core_erlang

let escape_atom_char = function
  | '\'' -> "\\'"
  | '\\' -> "\\\\"
  | c -> String.make 1 c

let atom s =
  let escaped = String.to_seq s |> Seq.map escape_atom_char
                |> List.of_seq |> String.concat "" in
  "'" ^ escaped ^ "'"

let fname_str f = atom f.fn_name ^ "/" ^ string_of_int f.fn_arity

let escape_string s =
  let escape_char = function
    | '\\' -> "\\\\"
    | '"' -> "\\\""
    | '\n' -> "\\n"
    | '\t' -> "\\t"
    | '\r' -> "\\r"
    | c when Char.code c < 32 ->
      Printf.sprintf "\\%03o" (Char.code c)
    | c -> String.make 1 c
  in
  String.to_seq s |> Seq.map escape_char
  |> List.of_seq |> String.concat ""

(** Emit a value list: single value as-is, multiple in <...> *)
let value_list = function
  | [v] -> v
  | vs -> "<" ^ String.concat ", " vs ^ ">"

let emit_literal = function
  | Lit_atom s -> atom s
  | Lit_integer s -> s
  | Lit_string s -> "\"" ^ escape_string s ^ "\""
  | Lit_nil -> "[]"

let rec emit_constant = function
  | Const_lit l -> emit_literal l
  | Const_tuple cs -> "{" ^ String.concat ", " (List.map emit_constant cs) ^ "}"
  | Const_cons (h, t) -> "[" ^ emit_constant h ^ " | " ^ emit_constant t ^ "]"

let rec emit_pat = function
  | Pat_var v -> v
  | Pat_lit l -> emit_literal l
  | Pat_tuple ps -> "{" ^ String.concat ", " (List.map emit_pat ps) ^ "}"
  | Pat_cons (h, t) -> "[" ^ emit_pat h ^ " | " ^ emit_pat t ^ "]"
  | Pat_wildcard -> "_"

let rec emit_expr = function
  | E_lit l -> emit_literal l
  | E_var v -> v
  | E_fname f -> fname_str f
  | E_tuple es -> "{" ^ String.concat ", " (List.map emit_expr es) ^ "}"
  | E_cons (h, t) -> "[" ^ emit_expr h ^ " | " ^ emit_expr t ^ "]"
  | E_fun (vars, body) ->
    "fun (" ^ String.concat ", " vars ^ ") ->\n          " ^ emit_expr body
  | E_let (vars, arg, body) ->
    "let " ^ value_list vars ^ " =\n            " ^ emit_expr arg
    ^ "\n        in  " ^ emit_expr body
  | E_letrec (defs, body) ->
    "letrec " ^ String.concat "\n               " (List.map emit_fundef defs)
    ^ "\n        in  " ^ emit_expr body
  | E_case (scrut, clauses) ->
    "case " ^ emit_expr scrut ^ " of\n"
    ^ String.concat "\n" (List.map (fun c -> "          " ^ emit_clause c) clauses)
    ^ "\n        end"
  | E_apply (f, args) ->
    "apply " ^ emit_expr f
    ^ " (" ^ String.concat ", " (List.map emit_expr args) ^ ")"
  | E_call (m, f, args) ->
    "call " ^ emit_expr m ^ ":" ^ emit_expr f
    ^ " (" ^ String.concat ", " (List.map emit_expr args) ^ ")"
  | E_primop (name, args) ->
    "primop " ^ atom name
    ^ " (" ^ String.concat ", " (List.map emit_expr args) ^ ")"
  | E_try (e, vars, body, evars, handler) ->
    "try " ^ emit_expr e
    ^ " of " ^ value_list vars ^ " -> " ^ emit_expr body
    ^ "\n        catch " ^ value_list evars ^ " -> " ^ emit_expr handler
  | E_receive (clauses, timeout, action) ->
    "receive\n"
    ^ String.concat "\n" (List.map (fun c -> "          " ^ emit_clause c) clauses)
    ^ "\n        after " ^ emit_expr timeout ^ " -> " ^ emit_expr action
  | E_seq (a, b) ->
    "do  " ^ emit_expr a ^ "\n        " ^ emit_expr b
  | E_catch e ->
    "catch " ^ emit_expr e

and emit_clause c =
  let pats = match c.cl_pats with
    | [p] -> emit_pat p
    | ps -> "<" ^ String.concat ", " (List.map emit_pat ps) ^ ">"
  in
  pats ^ " when " ^ emit_expr c.cl_guard
  ^ " ->\n              " ^ emit_expr c.cl_body

and emit_fundef d =
  fname_str d.fd_name ^ " =\n            " ^ emit_expr d.fd_body

let emit_attr (name, value) =
  atom name ^ " = " ^ emit_constant value

let emit_module m =
  "module " ^ atom m.mod_name ^ " ["
  ^ String.concat ",\n                    " (List.map fname_str m.mod_exports)
  ^ "]\n"
  ^ "    attributes [" ^ String.concat ",\n                    " (List.map emit_attr m.mod_attrs) ^ "]\n\n"
  ^ String.concat "\n\n"
      (List.map (fun d ->
         fname_str d.fd_name ^ " =\n    " ^ emit_expr d.fd_body
       ) m.mod_defs)
  ^ "\nend\n"
