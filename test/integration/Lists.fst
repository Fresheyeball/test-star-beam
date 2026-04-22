module Lists

open FStar.All
open FStar.IO
open FStar.List.Tot

let double (x : int) : int = x + x

let sum (xs : list int) : int =
  fold_left (fun acc x -> acc + x) 0 xs

let main () : ML unit =
  let xs : list int = [1; 2; 3; 4; 5] in
  let doubled : list int = map double xs in
  let t : int = sum doubled in
  print_string (string_of_int t);
  print_string "\n"
