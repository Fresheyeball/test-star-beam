(** Tests for the name mangling module. Pure string function tests. *)

open Fstar_extracted.NameMangling

let check_string = Alcotest.check Alcotest.string

(* ── mangle_module ───────────────────────────────────────────── *)

let test_mangle_module_simple () =
  check_string "single" "prims" (mangle_module ["Prims"])

let test_mangle_module_path () =
  check_string "multi" "fstar_list_tot"
    (mangle_module ["FStar"; "List"; "Tot"])

let test_mangle_module_deep () =
  check_string "deep" "fstar_list_tot_base"
    (mangle_module ["FStar"; "List"; "Tot"; "Base"])

let test_mangle_module_empty () =
  check_string "empty" "unnamed" (mangle_module [])

(* ── mangle_var ──────────────────────────────────────────────── *)

let test_mangle_var_lowercase () =
  check_string "lowercase" "X" (mangle_var "x")

let test_mangle_var_already_upper () =
  check_string "upper" "Foo" (mangle_var "Foo")

let test_mangle_var_prime () =
  check_string "prime" "X_prime" (mangle_var "x'")

let test_mangle_var_underscore () =
  check_string "underscore prefix" "_x" (mangle_var "_x")

let test_mangle_var_underscore_special () =
  check_string "underscore with prime" "_x_prime" (mangle_var "_x'")

let test_mangle_var_empty () =
  check_string "empty" "_" (mangle_var "")

let test_mangle_var_multi_prime () =
  check_string "multi prime" "X_prime_prime" (mangle_var "x''")

let test_mangle_var_special_chars () =
  check_string "at sign" "X_" (mangle_var "x@")

let test_mangle_var_hyphen () =
  check_string "hyphen" "X_bar" (mangle_var "x-bar")

(* ── mangle_ctor ─────────────────────────────────────────────── *)

let test_mangle_ctor_some () =
  check_string "Some" "Some" (mangle_ctor (["M"], "Some"))

let test_mangle_ctor_none () =
  check_string "None" "None" (mangle_ctor (["M"], "None"))

(* ── mangle_local_name ───────────────────────────────────────── *)

let test_mangle_local_name () =
  check_string "simple" "foo" (mangle_local_name "foo")

let test_mangle_local_name_upper () =
  check_string "upper" "foo" (mangle_local_name "Foo")

let test_mangle_local_name_special () =
  check_string "special" "op_" (mangle_local_name "op+")

(* ── avoid_reserved ──────────────────────────────────────────── *)

let test_avoid_reserved_module () =
  check_string "module" "fstar_module" (avoid_reserved "module")

let test_avoid_reserved_safe () =
  check_string "safe" "foo" (avoid_reserved "foo")

let test_avoid_reserved_let () =
  check_string "let" "fstar_let" (avoid_reserved "let")

let test_avoid_reserved_case () =
  check_string "case" "fstar_case" (avoid_reserved "case")

(* ── mangle_fun_name ─────────────────────────────────────────── *)

let test_mangle_fun_name () =
  check_string "simple" "foo" (mangle_fun_name "foo")

let test_mangle_fun_reserved () =
  check_string "reserved" "fstar_let" (mangle_fun_name "let")

(* ── Suite ───────────────────────────────────────────────────── *)

let () =
  Alcotest.run "name_mangling"
    [ "mangle_module",
        [ Alcotest.test_case "simple" `Quick test_mangle_module_simple
        ; Alcotest.test_case "path" `Quick test_mangle_module_path
        ; Alcotest.test_case "deep" `Quick test_mangle_module_deep
        ; Alcotest.test_case "empty" `Quick test_mangle_module_empty
        ]
    ; "mangle_var",
        [ Alcotest.test_case "lowercase" `Quick test_mangle_var_lowercase
        ; Alcotest.test_case "already upper" `Quick test_mangle_var_already_upper
        ; Alcotest.test_case "prime" `Quick test_mangle_var_prime
        ; Alcotest.test_case "underscore" `Quick test_mangle_var_underscore
        ; Alcotest.test_case "underscore special" `Quick test_mangle_var_underscore_special
        ; Alcotest.test_case "empty" `Quick test_mangle_var_empty
        ; Alcotest.test_case "multi prime" `Quick test_mangle_var_multi_prime
        ; Alcotest.test_case "special chars" `Quick test_mangle_var_special_chars
        ; Alcotest.test_case "hyphen" `Quick test_mangle_var_hyphen
        ]
    ; "mangle_ctor",
        [ Alcotest.test_case "Some" `Quick test_mangle_ctor_some
        ; Alcotest.test_case "None" `Quick test_mangle_ctor_none
        ]
    ; "mangle_local_name",
        [ Alcotest.test_case "simple" `Quick test_mangle_local_name
        ; Alcotest.test_case "upper" `Quick test_mangle_local_name_upper
        ; Alcotest.test_case "special chars" `Quick test_mangle_local_name_special
        ]
    ; "avoid_reserved",
        [ Alcotest.test_case "module" `Quick test_avoid_reserved_module
        ; Alcotest.test_case "safe" `Quick test_avoid_reserved_safe
        ; Alcotest.test_case "let" `Quick test_avoid_reserved_let
        ; Alcotest.test_case "case" `Quick test_avoid_reserved_case
        ]
    ; "mangle_fun_name",
        [ Alcotest.test_case "simple" `Quick test_mangle_fun_name
        ; Alcotest.test_case "reserved" `Quick test_mangle_fun_reserved
        ]
    ]
