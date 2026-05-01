module Emit

(** Core Erlang pretty-printer.
    Takes a cerl_module and produces valid .core text that erlc accepts.

    Indentation levels are documented by the named [i_*] constants below —
    they mirror the nesting the Erlang reference compiler uses for its own
    output, rather than a uniform N-space step, so adding a new construct
    means picking the level that matches its siblings rather than counting
    spaces. *)

open CoreErlang
open FStar.String
open FStar.List.Tot

(** Characters with code < 32 or > 126 (plus [\] and [']) must be
    octal-escaped in Core Erlang atoms; otherwise erlc rejects the source.
    The escape is [\NNN] where NNN is the zero-padded octal code. *)

let char_code (c : FStar.Char.char) : int =
  FStar.UInt32.v (FStar.Char.u32_of_char c)

(** 3-digit octal string, zero-padded. Each digit is masked to [0..7] so
    values > 511 still produce valid single-digit octal output rather
    than multi-character spill. *)
let octal3 (n : int) : string =
  let d2 = (n / 64) % 8 in
  let d1 = (n / 8) % 8 in
  let d0 = n % 8 in
  "\\" ^ string_of_int d2 ^ string_of_int d1 ^ string_of_int d0

let escape_atom_char (c : FStar.Char.char) : string =
  if c = '\'' then "\\'"
  else if c = '\\' then "\\\\"
  else
    let n = char_code c in
    if n < 32 || n > 126 then octal3 n
    else string_of_char c

let atom (s : string) : string =
  "'" ^ String.concat "" (List.Tot.map escape_atom_char (list_of_string s)) ^ "'"

let fname_str (f : fname) : string =
  atom f.fn_name ^ "/" ^ string_of_int f.fn_arity

let join (sep : string) (xs : list string) : string =
  String.concat sep xs

(** Escape special characters in a string literal *)
let escape_string_char (c : FStar.Char.char) : string =
  if c = '\\' then "\\\\"
  else if c = '"' then "\\\""
  else if c = '\n' then "\\n"
  else if c = '\t' then "\\t"
  else if c = '\r' then "\\r"
  else
    let n = char_code c in
    if n < 32 || n > 126 then octal3 n
    else string_of_char c

let escape_string (s : string) : string =
  String.concat "" (List.Tot.map escape_string_char (list_of_string s))

(** Named indentation levels. *)
let i_module_body   = "    "
let i_align_header  = "                    "
let i_fun_body      = "          "
let i_arg_value     = "            "
let i_letrec_sep    = "               "
let i_block_end     = "        "
let i_clause        = "          "
let i_clause_body   = "              "

let emit_literal (l : literal) : string =
  match l with
  | Lit_atom s -> atom s
  | Lit_integer s -> s
  | Lit_string s -> "\"" ^ escape_string s ^ "\""
  | Lit_nil -> "[]"

let rec emit_pat (p : pat) : Tot string (decreases p) =
  match p with
  | Pat_var v -> v
  | Pat_lit l -> emit_literal l
  | Pat_tuple ps -> "{" ^ emit_pat_list ps ^ "}"
  | Pat_cons h t -> "[" ^ emit_pat h ^ " | " ^ emit_pat t ^ "]"
  | Pat_wildcard -> "_"
  | Pat_alias v p -> v ^ " = " ^ emit_pat p

and emit_pat_list (ps : list pat) : Tot string (decreases ps) =
  match ps with
  | [] -> ""
  | [p] -> emit_pat p
  | p :: rest -> emit_pat p ^ ", " ^ emit_pat_list rest

(** Single-element value list renders without [<>] brackets;
    0 or 2+ elements render with brackets. *)
let value_list (vs : list string) : string =
  match vs with
  | [v] -> v
  | _ -> "<" ^ join ", " vs ^ ">"

let rec emit_expr (e : expr) : Dv string =
  match e with
  | E_lit l -> emit_literal l
  | E_var v -> v
  | E_fname f -> fname_str f
  | E_tuple es -> "{" ^ emit_expr_list ", " es ^ "}"
  | E_cons h t -> "[" ^ emit_expr h ^ " | " ^ emit_expr t ^ "]"
  | E_fun vars body ->
    "fun (" ^ join ", " vars ^ ") ->\n" ^ i_fun_body ^ emit_expr body
  | E_let vars arg body ->
    "let " ^ value_list vars ^ " =\n" ^ i_arg_value ^ emit_expr arg
    ^ "\n" ^ i_block_end ^ "in  " ^ emit_expr body
  | E_letrec defs body ->
    "letrec " ^ emit_fundef_list ("\n" ^ i_letrec_sep) defs
    ^ "\n" ^ i_block_end ^ "in  " ^ emit_expr body
  | E_case scrut clauses ->
    "case " ^ emit_expr scrut ^ " of\n"
    ^ emit_clause_list i_clause clauses
    ^ "\n" ^ i_block_end ^ "end"
  | E_apply f args ->
    "apply " ^ emit_expr f
    ^ " (" ^ emit_expr_list ", " args ^ ")"
  | E_call m f args ->
    "call " ^ emit_expr m ^ ":" ^ emit_expr f
    ^ " (" ^ emit_expr_list ", " args ^ ")"
  | E_primop name args ->
    "primop " ^ atom name
    ^ " (" ^ emit_expr_list ", " args ^ ")"
  | E_try e vars body evars handler ->
    "try " ^ emit_expr e
    ^ " of " ^ value_list vars ^ " -> " ^ emit_expr body
    ^ "\n" ^ i_block_end ^ "catch " ^ value_list evars ^ " -> " ^ emit_expr handler
  | E_receive clauses timeout action ->
    "receive\n"
    ^ emit_clause_list i_clause clauses
    ^ "\n" ^ i_block_end ^ "after " ^ emit_expr timeout ^ " -> " ^ emit_expr action
  | E_seq a b ->
    "do  " ^ emit_expr a ^ "\n" ^ i_block_end ^ emit_expr b
  | E_catch e ->
    "catch " ^ emit_expr e

and emit_expr_list (sep : string) (es : list expr) : Dv string =
  match es with
  | [] -> ""
  | [e] -> emit_expr e
  | e :: rest -> emit_expr e ^ sep ^ emit_expr_list sep rest

and emit_clause (c : clause) : Dv string =
  let pats = match c.cl_pats with
    | [p] -> emit_pat p
    | ps -> "<" ^ emit_pat_list ps ^ ">"
  in
  pats ^ " when " ^ emit_expr c.cl_guard
  ^ " ->\n" ^ i_clause_body ^ emit_expr c.cl_body

and emit_clause_list (prefix : string) (cs : list clause) : Dv string =
  match cs with
  | [] -> ""
  | [c] -> prefix ^ emit_clause c
  | c :: rest -> prefix ^ emit_clause c ^ "\n" ^ emit_clause_list prefix rest

and emit_fundef (d : fundef) : Dv string =
  fname_str d.fd_name ^ " =\n" ^ i_arg_value ^ emit_expr d.fd_body

and emit_fundef_list (sep : string) (ds : list fundef) : Dv string =
  match ds with
  | [] -> ""
  | [d] -> emit_fundef d
  | d :: rest -> emit_fundef d ^ sep ^ emit_fundef_list sep rest

let rec emit_fname_list (sep : string) (fs : list fname) : Tot string (decreases fs) =
  match fs with
  | [] -> ""
  | [f] -> fname_str f
  | f :: rest -> fname_str f ^ sep ^ emit_fname_list sep rest

let rec emit_toplevel_fundefs (ds : list fundef) : Dv string =
  match ds with
  | [] -> ""
  | [d] ->
    fname_str d.fd_name ^ " =\n" ^ i_module_body ^ emit_expr d.fd_body
  | d :: rest ->
    fname_str d.fd_name ^ " =\n" ^ i_module_body ^ emit_expr d.fd_body
    ^ "\n\n" ^ emit_toplevel_fundefs rest

(** `module_info/0` and `module_info/1` are auto-generated by erlc when
    compiling `.erl` files but NOT when compiling Core Erlang directly.
    Without them, runtime introspection (`module:module_info/1`) and tools
    that rely on it — including Elixir's compile-time parallel checker —
    fail with an undefined function error. We append the standard pair
    in textual form during emission so that downstream `mod_defs` lists
    (and the unit tests that count them) stay focused on user code. *)
let emit_module_info (mod_name : string) : string =
  let m = atom mod_name in
  "'module_info'/0 =\n"
  ^ "    fun () ->\n"
  ^ "          call 'erlang':'get_module_info' (" ^ m ^ ")\n\n"
  ^ "'module_info'/1 =\n"
  ^ "    fun (Key) ->\n"
  ^ "          call 'erlang':'get_module_info' (" ^ m ^ ", Key)"

let module_info_exports : string =
  "'module_info'/0,\n             'module_info'/1"

let emit_module (m : cerl_module) : Dv string =
  let user_exports_str =
    emit_fname_list (",\n" ^ i_align_header) m.mod_exports
  in
  let exports_str =
    if user_exports_str = "" then module_info_exports
    else user_exports_str ^ ",\n             " ^ module_info_exports
  in
  let body =
    if Nil? m.mod_defs then emit_module_info m.mod_name
    else emit_toplevel_fundefs m.mod_defs
         ^ "\n\n" ^ emit_module_info m.mod_name
  in
  "module " ^ atom m.mod_name ^ " ["
  ^ exports_str
  ^ "]\n"
  ^ "    attributes []\n\n"
  ^ body
  ^ "\nend\n"
