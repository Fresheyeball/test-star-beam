module Basic

open FStar.All
open FStar.IO

let add (x y : int) : int = x + y

let main () : ML unit =
  let result = add 2 3 in
  print_string (string_of_int result);
  print_string "\n"
