module Beam.HigherOrder

let apply_twice (f : int -> int) (x : int) : int = f (f x)

let incr (n : int) : int = n + 1

let main () : ML unit =
  FStar.IO.print_string (string_of_int (apply_twice incr 5));
  FStar.IO.print_string "\n"
