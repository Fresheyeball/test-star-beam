module RecordPattern

open FStar.All
open FStar.IO
open FStar.Mul

type point = { x : int; y : int }

let describe (p : point) : int =
  match p with
  | { x = a; y = b } -> a * a + b * b

let main () : ML unit =
  let p = { x = 3; y = 4 } in
  print_string (string_of_int (describe p));
  print_string "\n"
