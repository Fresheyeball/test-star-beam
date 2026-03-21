module Beam.Boolean

let main () : ML unit =
  FStar.IO.print_string (if true && false then "true" else "false");
  FStar.IO.print_string "\n";
  FStar.IO.print_string (if false || true then "true" else "false");
  FStar.IO.print_string "\n"
