(** Shared helpers for the split test_translate_* binaries.
    Extracted verbatim from the original [test_translate.ml] so every
    split suite can reuse them without duplication. *)

module CE = Fstar_beam.Core_erlang

let check_string = Alcotest.check Alcotest.string

let emit m = Fstar_extracted.Emit.emit_module m

let contains haystack needle =
  let nlen = String.length needle in
  let hlen = String.length haystack in
  if nlen > hlen then false
  else
    let rec find i =
      if i > hlen - nlen then false
      else if String.sub haystack i nlen = needle then true
      else find (i + 1)
    in find 0

(** Recursively search for a case expression in the AST *)
let rec has_case = function
  | CE.E_case _ -> true
  | CE.E_fun (_, body) -> has_case body
  | CE.E_let (_, _, body) -> has_case body
  | CE.E_letrec (_, body) -> has_case body
  | CE.E_seq (_, body) -> has_case body
  | _ -> false

(** Extract clauses from the first case expression found *)
let rec find_case = function
  | CE.E_case (_, clauses) -> Some clauses
  | CE.E_fun (_, body) -> find_case body
  | CE.E_let (_, _, body) -> find_case body
  | CE.E_letrec (_, body) -> find_case body
  | _ -> None

let find_case_pats expr =
  match find_case expr with
  | Some clauses -> Some (List.map (fun c -> c.CE.cl_pats) clauses)
  | None -> None
