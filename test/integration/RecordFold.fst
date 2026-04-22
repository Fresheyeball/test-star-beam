module RecordFold

open FStar.All
open FStar.IO

type eff = { a: int; b: bool; c: string }

let merge (x y: eff) : eff =
  { a = (if x.a >= y.a then x.a else y.a);
    b = x.b || y.b;
    c = if x.c = "" then y.c else x.c }

let fold_example () : ML unit =
  let r0 = { a = 0; b = false; c = "" } in
  let r1 = merge r0 { a = 5; b = true; c = "hi" } in
  print_string (string_of_int r1.a);
  print_string " ";
  print_string r1.c;
  print_string "\n"

let main () : ML unit = fold_example ()
