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

let () =
  Alcotest.run "ingest"
    [ "field projections",
      [ Alcotest.test_case "local projection stays E_proj" `Quick test_record_projection_from_local_binding ]
    ; "qualified names",
      [ Alcotest.test_case "multi-segment module path stays forward" `Quick test_qualified_multi_segment_module ] ]
