open Fstar_beam
module FA = Fstar_beam.Fstar_ast

let with_temp_ml contents f =
  let path = Filename.temp_file "star_beam_ingest_" ".ml" in
  let oc = open_out path in
  output_string oc contents;
  close_out oc;
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () -> f path)

let test_record_projection_from_local_binding () =
  with_temp_ml
    "let merge_two a b =\n  { eff_push_level = max_permission a.eff_push_level b.eff_push_level;\n    eff_merge_level = max_permission a.eff_merge_level b.eff_merge_level }\n"
    (fun path ->
      let m = Ingest.load_ml path in
      match m.FA.m_body with
      | [FA.MI_let (_, [def])] ->
        begin match def.FA.ld_body with
        | FA.E_fun ([_; _],
              FA.E_record [
                ("eff_push_level", FA.E_app (FA.E_var "max_permission", [FA.E_proj (FA.E_var "a", "eff_push_level"); FA.E_proj (FA.E_var "b", "eff_push_level")]));
                ("eff_merge_level", FA.E_app (FA.E_var "max_permission", [FA.E_proj (FA.E_var "a", "eff_merge_level"); FA.E_proj (FA.E_var "b", "eff_merge_level")]))
              ]) -> ()
        | body ->
          Alcotest.failf "unexpected parsed body: %s"
            (Marshal.to_string body [] |> String.escaped)
        end
      | _ -> Alcotest.fail "unexpected module shape")

(* Regression: FStar_List_Tot_Base.foo was parsed with a reversed module path
   because parse_qualified_tail seeded rev_path with the forward-order split.
   That produced imports like "base_tot_list_fstar" instead of "fstar_list_tot_base". *)
let test_qualified_multi_segment_module () =
  with_temp_ml
    "let foo xs = FStar_List_Tot_Base.length xs\n"
    (fun path ->
      let m = Ingest.load_ml path in
      match m.FA.m_body with
      | [FA.MI_let (_, [def])] ->
        begin match def.FA.ld_body with
        | FA.E_fun ([_],
              FA.E_app (FA.E_name (["FStar"; "List"; "Tot"; "Base"], "length"), _)) -> ()
        | body ->
          Alcotest.failf "unexpected parsed body: %s"
            (Marshal.to_string body [] |> String.escaped)
        end
      | _ -> Alcotest.fail "unexpected module shape")

(* Regression: [match (xs, ys) with | (h::t, u::v) -> …] used to trip the
   tuple-element parser because it descended into [parse_pat_atom] rather
   than [parse_pat], so the second element's [::] never got consumed and
   we hit "expected ')', got ::" on anything past the first comma. *)
let test_cons_pattern_inside_tuple () =
  with_temp_ml
    "let zipsum xs ys =\n  match (xs, ys) with\n  | ([], _) -> 0\n  | (_, []) -> 0\n  | (h::t, u::v) -> h + u\n"
    (fun path ->
      let m = Ingest.load_ml path in
      match m.FA.m_body with
      | [FA.MI_let (_, [def])] ->
        begin match def.FA.ld_body with
        | FA.E_fun ([_; _], FA.E_match (_, branches)) ->
          Alcotest.(check int) "three clauses" 3 (List.length branches);
          begin match List.nth branches 2 with
          | (FA.P_tuple
              [ FA.P_ctor ((_, "Cons"), [FA.P_var "h"; FA.P_var "t"])
              ; FA.P_ctor ((_, "Cons"), [FA.P_var "u"; FA.P_var "v"])
              ], None, _) -> ()
          | (pat, _, _) ->
            Alcotest.failf "third clause not (h::t, u::v): %s"
              (Marshal.to_string pat [] |> String.escaped)
          end
        | body ->
          Alcotest.failf "unexpected parsed body: %s"
            (Marshal.to_string body [] |> String.escaped)
        end
      | _ -> Alcotest.fail "unexpected module shape")

(* A top-level let whose body returns a tuple must round-trip through
   ingest as an [E_tuple], so translate can emit a proper {A, B} tuple. *)
let test_tuple_return_body () =
  with_temp_ml
    "let split (n : Prims.int) : (Prims.int * Prims.int) = (n, n + 1)\n"
    (fun path ->
      let m = Ingest.load_ml path in
      match m.FA.m_body with
      | [FA.MI_let (_, [def])] ->
        begin match def.FA.ld_body with
        | FA.E_fun ([_], FA.E_tuple [FA.E_var "n"; _]) -> ()
        | body ->
          Alcotest.failf "unexpected parsed body: %s"
            (Marshal.to_string body [] |> String.escaped)
        end
      | _ -> Alcotest.fail "unexpected module shape")

let () =
  Alcotest.run "ingest"
    [ "field projections",
      [ Alcotest.test_case "local projection stays E_proj" `Quick test_record_projection_from_local_binding ]
    ; "qualified names",
      [ Alcotest.test_case "multi-segment module path stays forward" `Quick test_qualified_multi_segment_module ]
    ; "tuples",
      [ Alcotest.test_case "cons pattern inside tuple pattern" `Quick test_cons_pattern_inside_tuple
      ; Alcotest.test_case "top-level tuple return body" `Quick test_tuple_return_body ] ]
