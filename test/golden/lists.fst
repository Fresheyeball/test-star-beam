module Beam.Lists

let hd_or_zero (xs : list int) : int =
  match xs with
  | hd :: _ -> hd
  | [] -> 0

let main () : ML unit =
  FStar.IO.print_string (string_of_int (hd_or_zero [42]));
  FStar.IO.print_string "\n"
