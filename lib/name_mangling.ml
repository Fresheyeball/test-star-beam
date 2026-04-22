(** Name translation between F* and Core Erlang conventions.
    Pure string functions — no side effects, no dependencies. *)

let reserved_words =
  [ "module"; "let"; "case"; "end"; "fun"; "do"; "apply"; "call"
  ; "primop"; "try"; "catch"; "receive"; "after"; "when"; "of"
  ; "in"; "letrec"; "attributes"
  ]

let chars_of_string s =
  List.init (String.length s) (String.get s)

let is_alnum_or_underscore = function
  | 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' -> true
  | _ -> false

let escape_char = function
  | '\'' -> "_prime"
  | c when is_alnum_or_underscore c -> String.make 1 c
  | _ -> "_"

(** Erlang stdlib / OTP modules whose names we must not shadow.
    Shadowing any of these with a user module breaks Erlang's kernel
    initialisation (proc_lib, logger, etc. call into these during
    crash reporting) and produces opaque "kernel pid terminated" errors
    at runtime. *)
let stdlib_modules =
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
let mangle_module = function
  | [] -> "unnamed"
  | parts ->
    let name = String.lowercase_ascii (String.concat "_" parts) in
    if List.mem name stdlib_modules then "m_" ^ name else name

(** Escape all characters after the first in a variable name *)
let escape_tail s =
  chars_of_string s |> List.tl
  |> List.map escape_char |> String.concat ""

(** F* variable to Core Erlang variable (must start uppercase or _) *)
let mangle_var = function
  | "" -> "_"
  | s when s.[0] = '_' -> "_" ^ escape_tail s
  | s -> String.make 1 (Char.uppercase_ascii s.[0]) ^ escape_tail s

(** Constructor name — preserve case, used as atom *)
let mangle_ctor (_path, name) = name

(** Local function name — lowercase, escape specials *)
let mangle_local_name name =
  let s = String.lowercase_ascii name in
  chars_of_string s
  |> List.map (fun c -> if is_alnum_or_underscore c then String.make 1 c else "_")
  |> String.concat ""

(** Prefix with fstar_ if name clashes with Core Erlang reserved words *)
let avoid_reserved name =
  if List.mem name reserved_words then "fstar_" ^ name else name

(** Full pipeline for a function name *)
let mangle_fun_name name =
  avoid_reserved (mangle_local_name name)
