module Beam.LocalLet

let main () : ML unit =
  let x = 10 in
  let y = x * 3 in
  FStar.IO.print_string (string_of_int y);
  FStar.IO.print_string "\n"
