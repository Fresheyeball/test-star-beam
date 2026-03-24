module Runtime

(** F* stdlib → BEAM builtin mapping table.
    When the translator encounters a call to a known F* function,
    it emits a Core Erlang remote call to the mapped Erlang module:function. *)

open FStar.List.Tot

type builtin = {
  erl_mod : string;
  erl_fun : string;
  arity : nat;
}

type fstar_path = list string & string

(** Lookup table keyed by (F* module path, function name) *)
let builtin_map : list (fstar_path & builtin) =
  [ (* Arithmetic *)
    ((["Prims"], "op_Addition"),       { erl_mod = "erlang"; erl_fun = "+"; arity = 2 })
  ; ((["Prims"], "op_Subtraction"),    { erl_mod = "erlang"; erl_fun = "-"; arity = 2 })
  ; ((["Prims"], "op_Multiply"),       { erl_mod = "erlang"; erl_fun = "*"; arity = 2 })
  ; ((["Prims"], "op_Division"),       { erl_mod = "erlang"; erl_fun = "div"; arity = 2 })
  ; ((["Prims"], "op_Modulus"),        { erl_mod = "erlang"; erl_fun = "rem"; arity = 2 })
  (* Comparison *)
  ; ((["Prims"], "op_Equality"),       { erl_mod = "erlang"; erl_fun = "=:="; arity = 2 })
  ; ((["Prims"], "op_disEquality"),    { erl_mod = "erlang"; erl_fun = "=/="; arity = 2 })
  ; ((["Prims"], "op_LessThan"),       { erl_mod = "erlang"; erl_fun = "<"; arity = 2 })
  ; ((["Prims"], "op_LessThanOrEqual"),{ erl_mod = "erlang"; erl_fun = "=<"; arity = 2 })
  ; ((["Prims"], "op_GreaterThan"),    { erl_mod = "erlang"; erl_fun = ">"; arity = 2 })
  ; ((["Prims"], "op_GreaterThanOrEqual"), { erl_mod = "erlang"; erl_fun = ">="; arity = 2 })
  (* Boolean *)
  ; ((["Prims"], "op_Negation"),       { erl_mod = "erlang"; erl_fun = "not"; arity = 1 })
  ; ((["Prims"], "op_AmpAmp"),         { erl_mod = "erlang"; erl_fun = "and"; arity = 2 })
  ; ((["Prims"], "op_BarBar"),         { erl_mod = "erlang"; erl_fun = "or"; arity = 2 })
  (* List operations *)
  ; ((["FStar";"List";"Tot";"Base"], "map"),    { erl_mod = "lists"; erl_fun = "map"; arity = 2 })
  ; ((["FStar";"List";"Tot";"Base"], "length"), { erl_mod = "erlang"; erl_fun = "length"; arity = 1 })
  ; ((["FStar";"List";"Tot";"Base"], "append"), { erl_mod = "erlang"; erl_fun = "++"; arity = 2 })
  ; ((["FStar";"List";"Tot";"Base"], "hd"),     { erl_mod = "erlang"; erl_fun = "hd"; arity = 1 })
  ; ((["FStar";"List";"Tot";"Base"], "tl"),     { erl_mod = "erlang"; erl_fun = "tl"; arity = 1 })
  ; ((["FStar";"List";"Tot";"Base"], "rev"),    { erl_mod = "lists"; erl_fun = "reverse"; arity = 1 })
  (* IO *)
  ; ((["FStar";"IO"], "print_string"),          { erl_mod = "io"; erl_fun = "put_chars"; arity = 1 })
  ; ((["FStar";"IO"], "print_newline"),         { erl_mod = "fstar_io"; erl_fun = "print_newline"; arity = 1 })
  (* String — binary-native for Elixir interop *)
  ; ((["FStar";"String"], "length"),            { erl_mod = "erlang"; erl_fun = "byte_size"; arity = 1 })
  ; ((["FStar";"String"], "concat"),            { erl_mod = "fstar_string"; erl_fun = "concat"; arity = 2 })
  ; ((["FStar";"String"], "split"),             { erl_mod = "fstar_string"; erl_fun = "split"; arity = 2 })
  ; ((["Prims"], "strcat"),                     { erl_mod = "fstar_string"; erl_fun = "op_hat"; arity = 2 })
  ; ((["FStar";"String"], "sub"),               { erl_mod = "fstar_string"; erl_fun = "substring"; arity = 3 })
  ; ((["FStar";"String"], "list_of_string"),    { erl_mod = "fstar_string"; erl_fun = "list_of_string"; arity = 1 })
  ; ((["FStar";"String"], "string_of_list"),    { erl_mod = "fstar_string"; erl_fun = "string_of_list"; arity = 1 })
  (* Pervasives *)
  ; ((["Prims"], "failwith"),                   { erl_mod = "erlang"; erl_fun = "error"; arity = 1 })
  ; ((["Prims"], "string_of_int"),              { erl_mod = "erlang"; erl_fun = "integer_to_binary"; arity = 1 })
  ]

let lookup (path : fstar_path) : option builtin =
  match List.Tot.find (fun (p, _) -> p = path) builtin_map with
  | Some (_, b) -> Some b
  | None -> None

(** Special paths that get native BEAM representation *)

let is_list_nil (path : fstar_path) : bool =
  path = (["FStar";"Pervasives";"Native"], "Nil")
  || path = (["Prims"], "Nil")

let is_list_cons (path : fstar_path) : bool =
  path = (["FStar";"Pervasives";"Native"], "Cons")
  || path = (["Prims"], "Cons")

let is_option_none (path : fstar_path) : bool =
  path = (["FStar";"Pervasives";"Native"], "None")

let is_option_some (path : fstar_path) : bool =
  path = (["FStar";"Pervasives";"Native"], "Some")
