module Records

open FStar.All
open FStar.IO
open FStar.Mul

type point = { x : int; y : int }

let translate (p : point) (dx dy : int) : point =
  { x = p.x + dx; y = p.y + dy }

let distance_squared (p1 p2 : point) : int =
  let dx = p1.x - p2.x in
  let dy = p1.y - p2.y in
  dx * dx + dy * dy

let main () : ML unit =
  let p = { x = 1; y = 2 } in
  let p' = translate p 3 4 in
  print_string (string_of_int p'.x);
  print_string " ";
  print_string (string_of_int p'.y);
  print_string "\n"
