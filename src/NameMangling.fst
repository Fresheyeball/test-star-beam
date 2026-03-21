module NameMangling

(** Name translation between F* and Core Erlang conventions.
    Pure string functions — no side effects, no dependencies. *)

open FStar.String
open FStar.List.Tot

let reserved_words : list string =
  [ "module"; "let"; "case"; "end"; "fun"; "do"; "apply"; "call"
  ; "primop"; "try"; "catch"; "receive"; "after"; "when"; "of"
  ; "in"; "letrec"; "attributes"
  ]

(** Module path to Erlang module name: ["FStar";"List";"Tot"] -> "fstar_list_tot" *)
let mangle_module (parts : list string) : string =
  String.lowercase (String.concat "_" parts)

(** Check if a character is alphanumeric or underscore *)
let is_alnum_or_underscore (c : FStar.Char.char) : bool =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9') || c = '_'

(** Escape a single character for use in variable names *)
let escape_char (c : FStar.Char.char) : string =
  if c = '\'' then "_prime"
  else if is_alnum_or_underscore c then string_of_char c
  else "_"

(** F* variable to Core Erlang variable (must start uppercase) *)
let mangle_var (name : string) : string =
  if strlen name = 0 then "_"
  else if sub name 0 1 = "_" then name
  else
    let head = String.uppercase (sub name 0 1) in
    let tail_chars = list_of_string (sub name 1 (strlen name - 1)) in
    let tail = String.concat "" (List.Tot.map (fun c -> escape_char c) tail_chars) in
    head ^ tail

(** Constructor name — preserve case, used as atom *)
let mangle_ctor (_path : list string & string) : string =
  snd _path

(** Local function name — lowercase, escape specials *)
let mangle_local_name (name : string) : string =
  let s = String.lowercase name in
  let chars = list_of_string s in
  String.concat "" (List.Tot.map (fun c ->
    if is_alnum_or_underscore c then string_of_char c else "_"
  ) chars)

(** Prefix with fstar_ if name clashes with Core Erlang reserved words *)
let avoid_reserved (name : string) : string =
  if List.Tot.mem name reserved_words then "fstar_" ^ name else name

(** Full pipeline for a function name *)
let mangle_fun_name (name : string) : string =
  avoid_reserved (mangle_local_name name)
