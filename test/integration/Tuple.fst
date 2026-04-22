module Tuple

open FStar.All
open FStar.IO

(** A top-level function returning a tuple — exercises the tuple return
    path in the translator and verifies that Erlang callers see a proper
    {A, B} 2-tuple rather than a closure or a wrapped value. *)
let pair (x y: int) : int * int = (x, y)

(** A function that both consumes a tuple argument (pattern matched via
    [match (xs, ys) with]) and returns a tuple — mirrors the shape used
    by CiHealth.accumulate_success. *)
let rec sum_pairs (xs ys: list int) : Tot (int * int) (decreases xs) =
  match xs, ys with
  | [], _ -> (0, 0)
  | _, [] -> (0, 0)
  | x :: xs', y :: ys' ->
    let (sx, sy) = sum_pairs xs' ys' in
    (x + sx, y + sy)

let main () : ML unit =
  let (a, b) = pair 7 11 in
  print_string (string_of_int a); print_string " ";
  print_string (string_of_int b); print_string "\n";
  let (s1, s2) = sum_pairs [1; 2; 3] [10; 20; 30] in
  print_string (string_of_int s1); print_string " ";
  print_string (string_of_int s2); print_string "\n"
