module Beam.Factorial

let rec fac (n : int) : int =
  if n = 0 then 1
  else n * fac (n - 1)

let main () : ML unit =
  FStar.IO.print_string (string_of_int (fac 10));
  FStar.IO.print_string "\n"
