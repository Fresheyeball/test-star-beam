module HigherOrder

open FStar.All
open FStar.IO
open FStar.List.Tot

let apply_twice (f : int -> int) (x : int) : int = f (f x)

let increment (x : int) : int = x + 1

let compose #a #b #c (f : b -> c) (g : a -> b) (x : a) : c = f (g x)

let main () : ML unit =
  let result = apply_twice increment 5 in
  print_string (string_of_int result);
  print_string "\n";
  let double_inc = compose (fun x -> x + x) increment in
  print_string (string_of_int (double_inc 3));
  print_string "\n"
