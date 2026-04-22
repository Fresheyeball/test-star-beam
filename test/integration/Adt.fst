module Adt

open FStar.All
open FStar.IO

type color =
  | Red
  | Green
  | Blue

let color_to_string (c : color) : string =
  match c with
  | Red -> "red"
  | Green -> "green"
  | Blue -> "blue"

type shape =
  | Circle of int
  | Rectangle of int * int

let area (s : shape) : int =
  let open FStar.Mul in
  match s with
  | Circle r -> r * r * 3
  | Rectangle (w, h) -> w * h

let main () : ML unit =
  print_string (color_to_string Green);
  print_string "\n";
  print_string (string_of_int (area (Rectangle (4, 5))));
  print_string "\n"
