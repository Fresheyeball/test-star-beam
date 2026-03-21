module Beam.Option

let get_or_zero (o : option int) : int =
  match o with
  | Some x -> x
  | None -> 0

let main () : ML unit =
  FStar.IO.print_string (string_of_int (get_or_zero (Some 99)));
  FStar.IO.print_string "\n";
  FStar.IO.print_string (string_of_int (get_or_zero None));
  FStar.IO.print_string "\n"
