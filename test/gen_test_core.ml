(** Generator: translates a hand-crafted F* AST module
    and writes the resulting Core Erlang to stdout.
    Used for manual verification with erlc. *)

open Fstar_beam

let add_module : Fstar_ast.fstar_module =
  { m_name = ["Test"; "Add"]
  ; m_deps = []
  ; m_body =
      [ Fstar_ast.MI_let (NonRec,
          [ { ld_name = "add"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "int")),
                                    Ty_fun (Ty_named ([], (["Prims"], "int")),
                                      Ty_named ([], (["Prims"], "int")))))
            ; ld_add_unit = false
            ; ld_body = E_fun (
                [ { b_name = "x"; b_ty = Ty_named ([], (["Prims"], "int")) }
                ; { b_name = "y"; b_ty = Ty_named ([], (["Prims"], "int")) }
                ],
                E_app (E_name (["Prims"], "op_Addition"), [E_var "x"; E_var "y"]))
            }
          ])
      ; Fstar_ast.MI_let (NonRec,
          [ { ld_name = "main"
            ; ld_tysc = Some ([], Ty_fun (Ty_named ([], (["Prims"], "unit")),
                                    Ty_named ([], (["Prims"], "unit"))))
            ; ld_add_unit = true
            ; ld_body =
                E_app (E_name (["FStar";"IO"], "print_string"),
                  [E_app (E_name (["Prims"], "string_of_int"),
                     [E_app (E_name (["Test";"Add"], "add"),
                        [E_const (C_int "17"); E_const (C_int "25")])])])
            }
          ])
      ]
  }

let () =
  let cerl = Translate.translate_module add_module in
  print_string (Fstar_extracted.Emit.emit_module cerl)
