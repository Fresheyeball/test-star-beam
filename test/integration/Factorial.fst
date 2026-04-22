module Factorial

open FStar.All
open FStar.IO
open FStar.Mul

let rec fac (n : nat) : Tot nat (decreases n) =
  if n = 0 then 1
  else n * fac (n - 1)

let main () : ML unit =
  print_string (string_of_int (fac 10));
  print_string "\n"
