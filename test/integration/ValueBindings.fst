module ValueBindings

open FStar.All
open FStar.IO

(* Top-level value bindings — arity 0, no [add_unit].
   Regression for: these used to extract as zero-arity "thunks" that were
   never called at reference sites, so [use_pair] below would return a
   function value instead of the stored record. *)

type pair = { a : int; b : int }

let origin : pair = { a = 0; b = 0 }

let answer : int = 42

(* A "constant" computation that's still evaluated at reference sites.
   Core Erlang emits this as [shifted/0] but references must auto-apply. *)
let shifted : pair = { a = origin.a + 1; b = origin.b + 1 }

let use_answer () : ML unit = print_string (string_of_int answer)

let use_pair () : ML unit =
  print_string (string_of_int shifted.a);
  print_string " ";
  print_string (string_of_int shifted.b)

let main () : ML unit =
  use_answer ();
  print_string "\n";
  use_pair ();
  print_string "\n"
