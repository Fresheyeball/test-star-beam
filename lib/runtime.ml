(** F* stdlib → BEAM builtin mapping table.
    When the translator encounters a call to a known F* function,
    it emits a Core Erlang remote call to the mapped Erlang module:function.

    Note: short-circuit boolean operators (&&, ||) are handled as special
    cases in translate.ml, not via this table, because they require
    case-expression desugaring rather than simple remote calls. *)

type builtin = {
  erl_mod : string;
  erl_fun : string;
  arity : int;
}

module PathMap = Map.Make(struct
  type t = string list * string
  let compare = compare
end)

let builtin_map : builtin PathMap.t =
  List.fold_left (fun m (k, v) -> PathMap.add k v m) PathMap.empty
  [ (* Arithmetic *)
    (["Prims"], "op_Addition"),       { erl_mod = "erlang"; erl_fun = "+"; arity = 2 }
  ; (["Prims"], "op_Subtraction"),    { erl_mod = "erlang"; erl_fun = "-"; arity = 2 }
  ; (["Prims"], "op_Multiply"),       { erl_mod = "erlang"; erl_fun = "*"; arity = 2 }
  ; (["Prims"], "op_Division"),       { erl_mod = "erlang"; erl_fun = "div"; arity = 2 }
  ; (["Prims"], "op_Modulus"),        { erl_mod = "erlang"; erl_fun = "rem"; arity = 2 }
  (* Comparison *)
  ; (["Prims"], "op_Equality"),       { erl_mod = "erlang"; erl_fun = "=:="; arity = 2 }
  ; (["Prims"], "op_disEquality"),    { erl_mod = "erlang"; erl_fun = "=/="; arity = 2 }
  ; (["Prims"], "op_LessThan"),       { erl_mod = "erlang"; erl_fun = "<"; arity = 2 }
  ; (["Prims"], "op_LessThanOrEqual"),{ erl_mod = "erlang"; erl_fun = "=<"; arity = 2 }
  ; (["Prims"], "op_GreaterThan"),    { erl_mod = "erlang"; erl_fun = ">"; arity = 2 }
  ; (["Prims"], "op_GreaterThanOrEqual"), { erl_mod = "erlang"; erl_fun = ">="; arity = 2 }
  (* Boolean — only strict negation goes here; &&/|| are special-cased *)
  ; (["Prims"], "op_Negation"),       { erl_mod = "erlang"; erl_fun = "not"; arity = 1 }
  (* List operations *)
  ; (["FStar";"List";"Tot";"Base"], "map"),    { erl_mod = "lists"; erl_fun = "map"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "length"), { erl_mod = "erlang"; erl_fun = "length"; arity = 1 }
  ; (["FStar";"List";"Tot";"Base"], "append"), { erl_mod = "erlang"; erl_fun = "++"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "hd"),     { erl_mod = "erlang"; erl_fun = "hd"; arity = 1 }
  ; (["FStar";"List";"Tot";"Base"], "tl"),     { erl_mod = "erlang"; erl_fun = "tl"; arity = 1 }
  ; (["FStar";"List";"Tot";"Base"], "rev"),    { erl_mod = "lists"; erl_fun = "reverse"; arity = 1 }
  ; (["FStar";"List";"Tot";"Base"], "mem"),    { erl_mod = "fstar_list"; erl_fun = "mem"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "for_all"),{ erl_mod = "fstar_list"; erl_fun = "for_all"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "existsb"),{ erl_mod = "fstar_list"; erl_fun = "existsb"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "nth"),    { erl_mod = "fstar_list"; erl_fun = "nth"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "filter"), { erl_mod = "fstar_list"; erl_fun = "filter"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "fold_left"), { erl_mod = "fstar_list"; erl_fun = "fold_left"; arity = 3 }
  ; (["FStar";"List";"Tot";"Base"], "fold_right"), { erl_mod = "fstar_list"; erl_fun = "fold_right"; arity = 3 }
  ; (["FStar";"List";"Tot";"Base"], "flatten"),{ erl_mod = "fstar_list"; erl_fun = "flatten"; arity = 1 }
  ; (["FStar";"List";"Tot";"Base"], "concatMap"), { erl_mod = "fstar_list"; erl_fun = "concat_map"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "find_index"), { erl_mod = "fstar_list"; erl_fun = "find_index"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "sortBy"), { erl_mod = "fstar_list"; erl_fun = "sort_by"; arity = 2 }
  ; (["FStar";"List";"Tot";"Base"], "count"),  { erl_mod = "fstar_list"; erl_fun = "count"; arity = 2 }
  (* IO *)
  ; (["FStar";"IO"], "print_string"),          { erl_mod = "io"; erl_fun = "put_chars"; arity = 1 }
  ; (["FStar";"IO"], "print_newline"),         { erl_mod = "fstar_io"; erl_fun = "print_newline"; arity = 1 }
  (* String — use binary-consistent operations for Elixir interop *)
  ; (["FStar";"String"], "length"),            { erl_mod = "erlang"; erl_fun = "byte_size"; arity = 1 }
  ; (["FStar";"String"], "concat"),            { erl_mod = "fstar_string"; erl_fun = "concat"; arity = 2 }
  ; (["FStar";"String"], "split"),             { erl_mod = "fstar_string"; erl_fun = "split"; arity = 2 }
  ; (["Prims"], "strcat"),                     { erl_mod = "fstar_string"; erl_fun = "op_hat"; arity = 2 }
  ; (["FStar";"String"], "sub"),               { erl_mod = "fstar_string"; erl_fun = "substring"; arity = 3 }
  ; (["FStar";"String"], "list_of_string"),    { erl_mod = "fstar_string"; erl_fun = "list_of_string"; arity = 1 }
  ; (["FStar";"String"], "string_of_list"),    { erl_mod = "fstar_string"; erl_fun = "string_of_list"; arity = 1 }
  ; (["FStar";"String"], "index_of"),         { erl_mod = "fstar_string"; erl_fun = "index_of"; arity = 2 }
  ; (["FStar";"String"], "lowercase"),        { erl_mod = "fstar_string"; erl_fun = "lowercase"; arity = 1 }
  ; (["FStar";"String"], "uppercase"),        { erl_mod = "fstar_string"; erl_fun = "uppercase"; arity = 1 }
  (* Pervasives — fst/snd go through runtime wrappers, not erlang:element *)
  ; (["FStar";"Pervasives"], "fst"),           { erl_mod = "fstar_pervasives"; erl_fun = "fst"; arity = 1 }
  ; (["FStar";"Pervasives"], "snd"),           { erl_mod = "fstar_pervasives"; erl_fun = "snd"; arity = 1 }
  ; (["Prims"], "failwith"),                   { erl_mod = "erlang"; erl_fun = "error"; arity = 1 }
  ; (["Prims"], "string_of_int"),              { erl_mod = "erlang"; erl_fun = "integer_to_binary"; arity = 1 }
  ; (["Prims"], "int_of_string"),             { erl_mod = "erlang"; erl_fun = "binary_to_integer"; arity = 1 }
  ; (["Prims"], "of_int"),                   { erl_mod = "fstar_pervasives"; erl_fun = "id"; arity = 1 }
  ; (["Prims"], "parse_int"),                { erl_mod = "erlang"; erl_fun = "binary_to_integer"; arity = 1 }
  ; (["FStar";"String"], "strlen"),           { erl_mod = "erlang"; erl_fun = "byte_size"; arity = 1 }
  ]

let lookup (path : string list * string) : builtin option =
  PathMap.find_opt path builtin_map

(** Special paths that get native BEAM representation *)

let is_list_nil = function
  | (["FStar";"Pervasives";"Native"], "Nil")
  | (["Prims"], "Nil") -> true
  | _ -> false

let is_list_cons = function
  | (["FStar";"Pervasives";"Native"], "Cons")
  | (["Prims"], "Cons") -> true
  | _ -> false

let is_option_none = function
  | (["FStar";"Pervasives";"Native"], "None") -> true
  | _ -> false

let is_option_some = function
  | (["FStar";"Pervasives";"Native"], "Some") -> true
  | _ -> false

(** Short-circuit boolean operators — handled specially in translator *)
let is_short_circuit_op = function
  | (["Prims"], "op_AmpAmp") -> Some true   (* true = and *)
  | (["Prims"], "op_BarBar") -> Some false   (* false = or *)
  | _ -> None
