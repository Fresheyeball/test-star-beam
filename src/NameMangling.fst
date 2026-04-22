module NameMangling

(** Name translation between F* and Core Erlang conventions.
    Pure string functions — no side effects, no dependencies.

    This module is the canonical source; [lib/name_mangling.ml] is a hand-
    written shim only when extraction is unavailable. Build-time extraction
    via [fstar.exe --codegen OCaml] produces [NameMangling.ml] in [_build/],
    which the OCaml library links directly. *)

open FStar.String
open FStar.List.Tot

let reserved_words : list string =
  [ "module"; "let"; "case"; "end"; "fun"; "do"; "apply"; "call"
  ; "primop"; "try"; "catch"; "receive"; "after"; "when"; "of"
  ; "in"; "letrec"; "attributes"
  ]

(** Erlang stdlib / OTP modules whose names we must not shadow.
    Shadowing any of these with a user module breaks Erlang's kernel
    initialisation (proc_lib, logger, etc. call into these during
    crash reporting) and produces opaque "kernel pid terminated"
    errors at runtime. *)
let stdlib_modules : list string =
  [ "erlang"; "lists"; "maps"; "sets"; "dict"; "ets"; "queue"; "string"
  ; "binary"; "io"; "io_lib"; "file"; "filename"; "os"; "proc_lib"
  ; "gen_server"; "gen_statem"; "gen_event"; "supervisor"; "application"
  ; "kernel"; "error_logger"; "logger"; "init"; "code"; "timer"; "calendar"
  ; "rand"; "math"; "re"; "base64"; "unicode"; "orddict"; "array"
  ]

(** Module path to Erlang module name: ["FStar";"List";"Tot"] -> "fstar_list_tot".
    Single-segment user modules that collide with Erlang stdlib get
    prefixed with [m_] — otherwise loading the compiled [.beam] with
    [code:add_path] shadows the stdlib and the runtime crashes. *)
let mangle_module (parts : list string) : string =
  match parts with
  | [] -> "unnamed"
  | _ ->
    let name = String.lowercase (String.concat "_" parts) in
    if List.Tot.mem name stdlib_modules then "m_" ^ name else name

(** [FStar.Char.char] is abstract over its representation and doesn't
    expose [<=]; compare the underlying u32 code instead. *)
let char_code (c : FStar.Char.char) : int =
  FStar.UInt32.v (FStar.Char.u32_of_char c)

(** Check if a character is alphanumeric or underscore *)
let is_alnum_or_underscore (c : FStar.Char.char) : bool =
  let n = char_code c in
  (n >= 97 && n <= 122) ||  (* a..z *)
  (n >= 65 && n <= 90)  ||  (* A..Z *)
  (n >= 48 && n <= 57)  ||  (* 0..9 *)
  n = 95                    (* _   *)

(** Escape a single character for use in variable names *)
let escape_char (c : FStar.Char.char) : string =
  if c = '\'' then "_prime"
  else if is_alnum_or_underscore c then string_of_char c
  else "_"

(** Escape all characters after the first in a variable name *)
let escape_tail (name : string) : string =
  match list_of_string name with
  | [] -> ""
  | _ :: rest ->
    String.concat "" (List.Tot.map escape_char rest)

(** F* variable to Core Erlang variable (must start uppercase or [_]). *)
let mangle_var (name : string) : string =
  if strlen name = 0 then "_"
  else if sub name 0 1 = "_" then "_" ^ escape_tail name
  else
    let head = String.uppercase (sub name 0 1) in
    head ^ escape_tail name

(** Constructor name — preserve case, used as atom *)
let mangle_ctor (path : list string & string) : string =
  snd path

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
