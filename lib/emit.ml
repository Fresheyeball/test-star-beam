(** Core Erlang pretty-printer.
    Takes a cerl_module and produces valid .core text that erlc accepts.

    Indentation levels are documented by the named [i_*] constants below —
    they mirror the nesting the Erlang reference compiler uses for its own
    output, rather than a uniform N-space step, so adding a new construct
    means picking the level that matches its siblings rather than counting
    spaces. *)

open Core_erlang

(** Core Erlang accepts "printable" atom characters raw (code 32..126 except
    ['] and [\]). Everything else — control bytes, null, DEL (127), high
    bytes — must be octal-escaped, or erlc rejects the source. *)
let escape_atom_char = function
  | '\'' -> "\\'"
  | '\\' -> "\\\\"
  | c when Char.code c < 32 || Char.code c > 126 ->
    Printf.sprintf "\\%03o" (Char.code c)
  | c -> String.make 1 c

let atom s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '\'';
  String.iter (fun c -> Buffer.add_string buf (escape_atom_char c)) s;
  Buffer.add_char buf '\'';
  Buffer.contents buf

let fname_str f = atom f.fn_name ^ "/" ^ string_of_int f.fn_arity

let escape_string s =
  let buf = Buffer.create (String.length s) in
  String.iter (fun c ->
    match c with
    | '\\' -> Buffer.add_string buf "\\\\"
    | '"' -> Buffer.add_string buf "\\\""
    | '\n' -> Buffer.add_string buf "\\n"
    | '\t' -> Buffer.add_string buf "\\t"
    | '\r' -> Buffer.add_string buf "\\r"
    | c when Char.code c < 32 || Char.code c > 126 ->
      Buffer.add_string buf (Printf.sprintf "\\%03o" (Char.code c))
    | c -> Buffer.add_char buf c
  ) s;
  Buffer.contents buf

(** Named indentation levels. Keep these grouped so new constructs slot in
    alongside their siblings instead of inventing a fresh magic number. *)
let i_module_body   = "    "                 (* top-level fundef prefix *)
let i_align_header  = "                    " (* exports/attrs continuation *)
let i_fun_body      = "          "           (* body of [fun (...) ->] *)
let i_arg_value     = "            "         (* rhs of let/letrec/fundef *)
let i_letrec_sep    = "               "      (* between letrec defs *)
let i_block_end     = "        "             (* case `end`, let `in`, seq *)
let i_clause        = "          "           (* case/receive clauses *)
let i_clause_body   = "              "       (* body after `when ... ->` *)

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
  | Pat_alias (v, p) -> v ^ " = " ^ emit_pat p

let rec emit_expr = function
  | E_lit l -> emit_literal l
  | E_var v -> v
  | E_fname f -> fname_str f
  | E_tuple es -> "{" ^ String.concat ", " (List.map emit_expr es) ^ "}"
  | E_cons (h, t) -> "[" ^ emit_expr h ^ " | " ^ emit_expr t ^ "]"
  | E_fun (vars, body) ->
    "fun (" ^ String.concat ", " vars ^ ") ->\n" ^ i_fun_body ^ emit_expr body
  | E_let (vars, arg, body) ->
    "let " ^ value_list vars ^ " =\n" ^ i_arg_value ^ emit_expr arg
    ^ "\n" ^ i_block_end ^ "in  " ^ emit_expr body
  | E_letrec (defs, body) ->
    "letrec " ^ String.concat ("\n" ^ i_letrec_sep) (List.map emit_fundef defs)
    ^ "\n" ^ i_block_end ^ "in  " ^ emit_expr body
  | E_case (scrut, clauses) ->
    "case " ^ emit_expr scrut ^ " of\n"
    ^ String.concat "\n" (List.map (fun c -> i_clause ^ emit_clause c) clauses)
    ^ "\n" ^ i_block_end ^ "end"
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
    ^ "\n" ^ i_block_end ^ "catch " ^ value_list evars ^ " -> " ^ emit_expr handler
  | E_receive (clauses, timeout, action) ->
    "receive\n"
    ^ String.concat "\n" (List.map (fun c -> i_clause ^ emit_clause c) clauses)
    ^ "\n" ^ i_block_end ^ "after " ^ emit_expr timeout ^ " -> " ^ emit_expr action
  | E_seq (a, b) ->
    "do  " ^ emit_expr a ^ "\n" ^ i_block_end ^ emit_expr b
  | E_catch e ->
    "catch " ^ emit_expr e

and emit_clause c =
  let pats = match c.cl_pats with
    | [p] -> emit_pat p
    | ps -> "<" ^ String.concat ", " (List.map emit_pat ps) ^ ">"
  in
  pats ^ " when " ^ emit_expr c.cl_guard
  ^ " ->\n" ^ i_clause_body ^ emit_expr c.cl_body

and emit_fundef d =
  fname_str d.fd_name ^ " =\n" ^ i_arg_value ^ emit_expr d.fd_body

let emit_attr (name, value) =
  atom name ^ " = " ^ emit_constant value

let emit_module m =
  let buf = Buffer.create 256 in
  Buffer.add_string buf "module ";
  Buffer.add_string buf (atom m.mod_name);
  Buffer.add_string buf " [";
  Buffer.add_string buf
    (String.concat (",\n" ^ i_align_header) (List.map fname_str m.mod_exports));
  Buffer.add_string buf "]\n    attributes [";
  Buffer.add_string buf
    (String.concat (",\n" ^ i_align_header) (List.map emit_attr m.mod_attrs));
  Buffer.add_string buf "]\n\n";
  Buffer.add_string buf
    (String.concat "\n\n" (List.map (fun d ->
       fname_str d.fd_name ^ " =\n" ^ i_module_body ^ emit_expr d.fd_body
     ) m.mod_defs));
  Buffer.add_string buf "\nend\n";
  Buffer.contents buf
