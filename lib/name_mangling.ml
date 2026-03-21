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

(** Module path to Erlang module name: ["FStar";"List";"Tot"] -> "fstar_list_tot" *)
let mangle_module parts =
  String.lowercase_ascii (String.concat "_" parts)

(** F* variable to Core Erlang variable (must start uppercase) *)
let mangle_var = function
  | "" -> "_"
  | s when s.[0] = '_' -> s
  | s ->
    let escape_char = function
      | '\'' -> "_prime"
      | c when is_alnum_or_underscore c -> String.make 1 c
      | _ -> "_"
    in
    let head = String.make 1 (Char.uppercase_ascii s.[0]) in
    let tail =
      chars_of_string s |> List.tl
      |> List.map escape_char |> String.concat ""
    in
    head ^ tail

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
