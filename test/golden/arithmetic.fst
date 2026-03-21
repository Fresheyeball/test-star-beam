module Beam.Arithmetic

let add (x y : int) : int = x + y

let main () : ML unit =
  FStar.IO.print_string (string_of_int (add 17 25));
  FStar.IO.print_string "\n"
