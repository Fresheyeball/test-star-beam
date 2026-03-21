module Beam.Adt

type color = | Red | Green | Blue

let to_str (c : color) : string =
  match c with
  | Red -> "red"
  | Green -> "green"
  | Blue -> "blue"

let main () : ML unit =
  FStar.IO.print_string (to_str Green);
  FStar.IO.print_string "\n"
