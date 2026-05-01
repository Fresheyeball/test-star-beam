(** Ingest F*'s OCaml extraction output (.ml files from --codegen OCaml)
    and produce our clean Fstar_ast.fstar_module.

    This is a simple recursive-descent parser for the subset of OCaml
    that F*'s extraction actually produces. *)

module FA = Fstar_ast

(* ── Tokens ─────────────────────────────────────────────────── *)

type token =
  | OPEN | TYPE | LET | REC | MATCH | WITH | FUN | IF | THEN | ELSE
  | IN | AND | OF | BEGIN | END
  | EQ | ARROW | PIPE | COLON | SEMI | DOT | COMMA | STAR
  | CONS (* :: *)
  | LPAREN | RPAREN | LBRACE | RBRACE | LBRACKET | RBRACKET
  | IDENT of string
  | OP of string  (* infix operators: >, <, +, -, >=, <=, <>, *, / *)
  | STRING of string
  | INT of string
  | CHAR of char
  | TFALSE | TTRUE
  | EOF

(* ── Lexer ──────────────────────────────────────────────────── *)

let is_ident_start = function 'a'..'z' | 'A'..'Z' | '_' -> true | _ -> false
let is_ident_char = function 'a'..'z' | 'A'..'Z' | '0'..'9' | '_' | '\'' -> true | _ -> false
let is_digit = function '0'..'9' -> true | _ -> false

let keyword_of_string = function
  | "open" -> OPEN | "type" -> TYPE | "let" -> LET | "rec" -> REC
  | "match" -> MATCH | "with" -> WITH | "fun" -> FUN | "if" -> IF
  | "then" -> THEN | "else" -> ELSE | "in" -> IN | "and" -> AND
  | "of" -> OF | "begin" -> BEGIN | "end" -> END
  | "true" -> TTRUE | "false" -> TFALSE
  | s -> IDENT s

let tokenize (input : string) : token list =
  let len = String.length input in
  let pos = ref 0 in
  let acc = ref [] in
  let peek () = if !pos < len then input.[!pos] else '\000' in
  let advance () = incr pos in
  let rec skip_ws () =
    if !pos < len then
      match input.[!pos] with
      | ' ' | '\t' | '\n' | '\r' -> advance (); skip_ws ()
      | '(' when !pos + 1 < len && input.[!pos + 1] = '*' ->
        pos := !pos + 2; skip_comment 1
      | _ -> ()
  and skip_comment depth =
    if !pos >= len then ()
    else if !pos + 1 < len && input.[!pos] = '*' && input.[!pos + 1] = ')' then begin
      pos := !pos + 2;
      if depth > 1 then skip_comment (depth - 1) else skip_ws ()
    end else if !pos + 1 < len && input.[!pos] = '(' && input.[!pos + 1] = '*' then begin
      pos := !pos + 2; skip_comment (depth + 1)
    end else begin advance (); skip_comment depth end
  in
  let read_string () =
    advance (); (* skip opening quote *)
    let buf = Buffer.create 32 in
    while !pos < len && input.[!pos] <> '"' do
      if input.[!pos] = '\\' then begin
        advance ();
        if !pos < len then begin
          (match input.[!pos] with
           | 'n' -> Buffer.add_char buf '\n'
           | 't' -> Buffer.add_char buf '\t'
           | 'r' -> Buffer.add_char buf '\r'
           | '\\' -> Buffer.add_char buf '\\'
           | '"' -> Buffer.add_char buf '"'
           | c -> Buffer.add_char buf '\\'; Buffer.add_char buf c);
          advance ()
        end
      end else begin
        Buffer.add_char buf input.[!pos]; advance ()
      end
    done;
    if !pos < len then advance (); (* skip closing quote *)
    STRING (Buffer.contents buf)
  in
  let read_ident () =
    let start = !pos in
    while !pos < len && is_ident_char input.[!pos] do advance () done;
    keyword_of_string (String.sub input start (!pos - start))
  in
  let read_number () =
    let start = !pos in
    if peek () = '-' then advance ();
    while !pos < len && is_digit input.[!pos] do advance () done;
    INT (String.sub input start (!pos - start))
  in
  while (skip_ws (); !pos < len) do
    let c = peek () in
    let tok = match c with
      | '"' -> read_string ()
      | '\'' when !pos + 2 < len && input.[!pos + 2] = '\'' ->
        advance (); let ch = peek () in advance (); advance (); CHAR ch
      | _ when is_ident_start c -> read_ident ()
      | _ when is_digit c -> read_number ()
      | '-' when !pos + 1 < len && input.[!pos + 1] = '>' ->
        pos := !pos + 2; ARROW
      | '-' when !pos + 1 < len && is_digit input.[!pos + 1] ->
        read_number ()
      | '-' -> advance (); OP "-"
      | '+' -> advance (); OP "+"
      | '>' when !pos + 1 < len && input.[!pos + 1] = '=' ->
        pos := !pos + 2; OP ">="
      | '>' -> advance (); OP ">"
      | '<' when !pos + 1 < len && input.[!pos + 1] = '=' ->
        pos := !pos + 2; OP "<="
      | '<' when !pos + 1 < len && input.[!pos + 1] = '>' ->
        pos := !pos + 2; OP "<>"
      | '<' -> advance (); OP "<"
      | '/' -> advance (); OP "/"
      | '&' when !pos + 1 < len && input.[!pos + 1] = '&' ->
        pos := !pos + 2; OP "&&"
      | '|' when !pos + 1 < len && input.[!pos + 1] = '|' ->
        pos := !pos + 2; OP "||"
      | ':' when !pos + 1 < len && input.[!pos + 1] = ':' ->
        pos := !pos + 2; CONS
      | '=' -> advance (); EQ
      | '|' -> advance (); PIPE
      | ':' -> advance (); COLON
      | ';' -> advance (); SEMI
      | '.' -> advance (); DOT
      | ',' -> advance (); COMMA
      | '*' -> advance (); STAR
      | '(' when !pos + 1 < len && input.[!pos + 1] = ')' ->
        pos := !pos + 2; IDENT "()"
      | '(' -> advance (); LPAREN
      | ')' -> advance (); RPAREN
      | '{' -> advance (); LBRACE
      | '}' -> advance (); RBRACE
      | '[' -> advance (); LBRACKET
      | ']' -> advance (); RBRACKET
      | _ -> advance (); read_ident () (* skip unknown *)
    in
    acc := tok :: !acc
  done;
  List.rev !acc

(* ── Parser state ───────────────────────────────────────────── *)

type state = { mutable toks : token list; mutable list_depth : int }

let peek s = match s.toks with t :: _ -> t | [] -> EOF
let advance s = match s.toks with _ :: rest -> s.toks <- rest | [] -> ()
let eat s = let t = peek s in advance s; t

let token_to_string = function
  | OPEN -> "open" | TYPE -> "type" | LET -> "let" | REC -> "rec"
  | MATCH -> "match" | WITH -> "with" | FUN -> "fun" | IF -> "if"
  | THEN -> "then" | ELSE -> "else" | IN -> "in" | AND -> "and"
  | OF -> "of" | BEGIN -> "begin" | END -> "end"
  | TTRUE -> "true" | TFALSE -> "false"
  | EQ -> "=" | ARROW -> "->" | PIPE -> "|" | COLON -> ":" | SEMI -> ";"
  | DOT -> "." | COMMA -> "," | STAR -> "*" | CONS -> "::"
  | LPAREN -> "(" | RPAREN -> ")" | LBRACE -> "{" | RBRACE -> "}"
  | LBRACKET -> "[" | RBRACKET -> "]"
  | IDENT s -> Printf.sprintf "IDENT(%s)" s
  | OP s -> Printf.sprintf "OP(%s)" s
  | STRING s -> Printf.sprintf "STRING(%s)" s
  | INT s -> Printf.sprintf "INT(%s)" s
  | CHAR c -> Printf.sprintf "CHAR(%c)" c
  | EOF -> "EOF"

let remaining_context s =
  let rec take n = function
    | [] -> []
    | _ when n <= 0 -> []
    | t :: rest -> t :: take (n - 1) rest
  in
  take 8 s.toks |> List.map token_to_string |> String.concat " "

let expect s tok =
  let t = peek s in
  if t = tok then advance s
  else failwith (Printf.sprintf "expected %s, got %s [next: %s]"
    (token_to_string tok) (token_to_string t) (remaining_context s))

let try_eat s tok = if peek s = tok then (advance s; true) else false

(* ── Qualified name parsing ─────────────────────────────────── *)

(** Convert OCaml extracted module name back to F* path.
    FStar_String → ["FStar";"String"], Prims → ["Prims"] *)
let split_module_name (name : string) : string list =
  let parts = String.split_on_char '_' name in
  (* Rejoin consecutive uppercase-started segments *)
  (* F* modules are PascalCase, so splitting on _ works *)
  parts

(** Parse a possibly-qualified identifier: Mod.name or just name *)
let parse_qualified s : string list * string =
  match eat s with
  | IDENT name ->
    if peek s = DOT then begin
      advance s;
      match peek s with
      | IDENT next ->
        advance s;
        let rec loop last =
          if peek s = DOT then begin
            advance s;
            match peek s with
            | IDENT n -> advance s; loop n
            | _ -> (split_module_name name, last)
          end else
            (split_module_name name, last)
        in
        loop next
      | _ -> ([], name)
    end else
      ([], name)
  | _ -> failwith "expected identifier"

(* ── Type parser (lightweight, for annotations) ─────────────── *)

let rec parse_ty_atom s : FA.ty =
  match peek s with
  | IDENT _ ->
    let (path, name) = parse_qualified s in
    let base =
      if path = [] then FA.Ty_named ([], ([], name))
      else FA.Ty_named ([], (path, name))
    in
    (* Handle postfix type application: 'a option, int list, etc. *)
    let rec postfix ty =
      match peek s with
      | IDENT _ ->
        let (path2, name2) = parse_qualified s in
        let outer =
          if path2 = [] then FA.Ty_named ([ty], ([], name2))
          else FA.Ty_named ([ty], (path2, name2))
        in
        postfix outer
      | _ -> ty
    in
    postfix base
  | LPAREN ->
    advance s;
    if peek s = RPAREN then (advance s; FA.Ty_named ([], (["Prims"], "unit")))
    else begin
      let t = parse_ty s in
      (match peek s with
       | STAR ->
         let rec collect acc =
           if try_eat s STAR then begin
             let t2 = parse_ty_atom s in
             collect (t2 :: acc)
           end else List.rev acc
         in
         let ts = collect [t] in
         expect s RPAREN;
         FA.Ty_tuple ts
       | _ -> expect s RPAREN; t)
    end
  | _ -> FA.Ty_top

and parse_ty s : FA.ty =
  let t = parse_ty_atom s in
  if peek s = ARROW then begin
    advance s;
    let t2 = parse_ty s in
    FA.Ty_fun (t, t2)
  end else t

(* ── Pattern parser ─────────────────────────────────────────── *)

let rec parse_pat_atom s : FA.pattern =
  match peek s with
  | IDENT "_" | IDENT "uu___" -> advance s; FA.P_wild
  | IDENT "()" -> advance s; FA.P_const FA.C_unit
  | TTRUE -> advance s; FA.P_const (FA.C_bool true)
  | TFALSE -> advance s; FA.P_const (FA.C_bool false)
  | INT n -> advance s; FA.P_const (FA.C_int n)
  | STRING str -> advance s; FA.P_const (FA.C_string str)
  | CHAR c -> advance s; FA.P_const (FA.C_char (Char.code c))
  | LBRACKET ->
    advance s;
    if peek s = RBRACKET then (advance s; FA.P_ctor ((["Prims"], "Nil"), []))
    else begin
      let rec elems () =
        let e = parse_pat s in
        if try_eat s SEMI then e :: elems ()
        else [e]
      in
      let es = elems () in
      expect s RBRACKET;
      List.fold_right (fun e acc ->
        FA.P_ctor ((["Prims"], "Cons"), [e; acc])
      ) es (FA.P_ctor ((["Prims"], "Nil"), []))
    end
  | LBRACE ->
    advance s;
    let rec fields () =
      match peek s with
      | RBRACE -> advance s; []
      | IDENT "_" -> advance s; ignore (try_eat s RBRACE); []
      | IDENT f ->
        advance s;
        let p =
          if try_eat s EQ then parse_pat s
          else FA.P_var f
        in
        let _ = try_eat s SEMI in
        (f, p) :: fields ()
      | _ -> advance s; []
    in
    FA.P_record (fields ())
  | LPAREN ->
    advance s;
    let p = parse_pat s in
    if peek s = COMMA then begin
      (* Each tuple element may itself be a cons pattern (h :: t),
         so collect via [parse_pat], not [parse_pat_atom]. *)
      let rec collect acc =
        if try_eat s COMMA then begin
          let p2 = parse_pat s in
          collect (p2 :: acc)
        end else List.rev acc
      in
      let ps = collect [p] in
      expect s RPAREN;
      FA.P_tuple ps
    end else begin
      expect s RPAREN; p
    end
  | IDENT name ->
    advance s;
    if is_upper_ident name then begin
      (* Constructor pattern *)
      let path = if peek s = DOT then begin
        advance s;
        match eat s with
        | IDENT n -> (split_module_name name, n)
        | _ -> ([], name)
      end else ([], name) in
      let args = parse_ctor_pat_args s in
      FA.P_ctor (path, args)
    end else
      FA.P_var name
  | _ -> advance s; FA.P_wild

and parse_ctor_pat_args s =
  match peek s with
  | LPAREN ->
    advance s;
    let p = parse_pat s in
    if peek s = COMMA then begin
      (* [Ctor (a, b, ...)] — OCaml syntax for a single tuple argument.
         F* extracts [Ctor of t1 * t2 * ...] as a single-arity ctor whose
         one payload is a tuple, so the pattern has exactly one sub-pat. *)
      let rec collect acc =
        if try_eat s COMMA then collect (parse_pat s :: acc)
        else List.rev acc
      in
      let ps = collect [p] in
      expect s RPAREN; [FA.P_tuple ps]
    end else begin
      expect s RPAREN; [p]
    end
  (* Non-parenthesized single argument: Some x, Cons h *)
  | IDENT _ | INT _ | STRING _ | TTRUE | TFALSE | LBRACKET ->
    [parse_pat_atom s]
  | _ -> []

and parse_pat s : FA.pattern =
  let p = parse_pat_atom s in
  if peek s = CONS then begin
    advance s;
    let rest = parse_pat s in
    FA.P_ctor ((["Prims"], "Cons"), [p; rest])
  end else p

and is_upper_ident s =
  String.length s > 0 && s.[0] >= 'A' && s.[0] <= 'Z'

(* ── Expression parser ──────────────────────────────────────── *)

let rec parse_expr s : FA.expr =
  match peek s with
  | MATCH -> parse_match s
  | LET ->
    advance s;
    let is_rec = try_eat s REC in
    parse_let_in s is_rec
  | FUN -> parse_fun s
  | IF -> parse_if s
  | BEGIN -> advance s; let e = parse_expr s in expect s END; e
  | _ -> parse_cons_expr s

and parse_cons_expr s =
  let e = parse_infix_expr s in
  (* Check for :: (cons) *)
  if peek s = CONS then begin
    advance s;
    let rest = parse_cons_expr s in
    FA.E_ctor ((["Prims"], "Cons"), [e; rest])
  end
  (* Check for ; (sequence) *)
  else if peek s = SEMI && not (is_end_context s) then begin
    advance s;
    let e2 = parse_expr s in
    FA.E_seq (e, e2)
  end else e

and is_end_context s = s.list_depth > 0

and infix_op_of_token = function
  | EQ -> Some (["Prims"], "op_Equality")
  | OP ">" -> Some (["Prims"], "op_GreaterThan")
  | OP "<" -> Some (["Prims"], "op_LessThan")
  | OP ">=" -> Some (["Prims"], "op_GreaterThanOrEqual")
  | OP "<=" -> Some (["Prims"], "op_LessThanOrEqual")
  | OP "<>" -> Some (["Prims"], "op_disEquality")
  | OP "+" -> Some (["Prims"], "op_Addition")
  | OP "-" -> Some (["Prims"], "op_Subtraction")
  | OP "/" -> Some (["Prims"], "op_Division")
  | STAR -> Some (["Prims"], "op_Multiply")
  | IDENT "mod" -> Some (["Prims"], "op_Modulus")
  | OP "&&" -> Some (["Prims"], "op_AmpAmp")
  | OP "||" -> Some (["Prims"], "op_BarBar")
  | _ -> None

(* Operators that OCaml prints as bare identifiers (`mod`, `land`, ...).
   Used by [parse_paren_expr] to recognise `(mod)` as a reference to
   [Prims.op_Modulus] rather than a free variable. *)
and op_path_of_ident_keyword = function
  | "mod" -> Some (["Prims"], "op_Modulus")
  | _ -> None

and parse_infix_expr s =
  let e = parse_app_expr s in
  let rec chain left =
    match infix_op_of_token (peek s) with
    | Some op_path ->
      advance s;
      let right = parse_app_expr s in
      chain (FA.E_app (FA.E_name op_path, [left; right]))
    | None -> left
  in
  chain e

and parse_app_expr s =
  let f = parse_atom_expr s in
  let rec collect_args acc =
    match peek s with
    | IDENT _ | INT _ | STRING _ | CHAR _ | TTRUE | TFALSE
    | LPAREN | LBRACKET | LBRACE when is_arg_start s ->
      let a = parse_atom_expr s in
      collect_args (a :: acc)
    | _ -> acc
  in
  let args = List.rev (collect_args []) in
  match args with
  | [] -> f
  | _ -> FA.E_app (f, args)

and is_arg_start s =
  match peek s with
  | MATCH | LET | FUN | IF | WITH | THEN | ELSE | PIPE | ARROW
  | RPAREN | RBRACKET | RBRACE | SEMI | CONS | IN | EOF
  | TYPE | OPEN | AND | END | OP _ | EQ -> false
  | _ -> true

and parse_atom_expr s : FA.expr =
  match peek s with
  | INT n -> advance s; FA.E_const (FA.C_int n)
  | STRING str -> advance s; FA.E_const (FA.C_string str)
  | CHAR c -> advance s; FA.E_const (FA.C_char (Char.code c))
  | TTRUE -> advance s; FA.E_const (FA.C_bool true)
  | TFALSE -> advance s; FA.E_const (FA.C_bool false)
  | IDENT "()" -> advance s; FA.E_const FA.C_unit
  | LBRACKET -> parse_list_expr s
  | LBRACE -> parse_record_expr s
  | LPAREN -> parse_paren_expr s
  | IDENT _ -> parse_name_expr s
  | _ -> failwith "unexpected token in expression"

and parse_name_expr s =
  let first = match eat s with IDENT name -> name | _ -> assert false in
  let rec parse_projection_tail base =
    if peek s = DOT then begin
      advance s;
      match eat s with
      | IDENT field -> parse_projection_tail (FA.E_proj (base, field))
      | _ -> failwith "expected field name after ."
    end else
      base
  in
  let rec parse_qualified_tail rev_path last =
    if peek s = DOT then begin
      advance s;
      match eat s with
      | IDENT next -> parse_qualified_tail (last :: rev_path) next
      | _ -> (List.rev rev_path, last)
    end else
      (List.rev rev_path, last)
  in
  if peek s = DOT then begin
    if is_upper_ident first then begin
      advance s;
      match eat s with
      | IDENT next ->
        (* rev_path accumulates in reverse; seed must be reversed too *)
        let (path, name) = parse_qualified_tail (List.rev (split_module_name first)) next in
        if is_upper_ident name then FA.E_ctor ((path, name), [])
        else FA.E_name (path, name)
      | _ -> failwith "expected qualified identifier after ."
    end else
      parse_projection_tail (FA.E_var first)
  end else if is_upper_ident first then
    FA.E_ctor (([], first), [])
  else
    FA.E_var first

and parse_list_expr s =
  advance s; (* [ *)
  if peek s = RBRACKET then begin
    advance s;
    FA.E_ctor ((["Prims"], "Nil"), [])
  end else begin
    s.list_depth <- s.list_depth + 1;
    let rec elems () =
      let e = parse_expr s in
      if try_eat s SEMI then e :: elems ()
      else [e]
    in
    let es = elems () in
    s.list_depth <- s.list_depth - 1;
    expect s RBRACKET;
    List.fold_right (fun e acc ->
      FA.E_ctor ((["Prims"], "Cons"), [e; acc])
    ) es (FA.E_ctor ((["Prims"], "Nil"), []))
  end

and parse_record_expr s =
  advance s; (* { *)
  let rec fields () =
    match peek s with
    | RBRACE -> advance s; []
    | IDENT f ->
      advance s;
      let v =
        if try_eat s EQ then parse_app_expr s  (* restricted: no sequence *)
        else FA.E_var f  (* record punning *)
      in
      let _ = try_eat s SEMI in
      (f, v) :: fields ()
    | _ -> expect s RBRACE; []
  in
  FA.E_record (fields ())

and parse_paren_expr s =
  advance s; (* ( *)
  match peek s with
  | RPAREN -> advance s; FA.E_const FA.C_unit
  (* `(mod)`, `(land)`, etc. — OCaml extracts F* infix operators that look
     like identifiers using parenthesised prefix form. Without this case
     the parser would treat them as ordinary local variables and the
     translator would emit an unbound-variable Core Erlang term. *)
  | IDENT name
    when (match s.toks with _ :: RPAREN :: _ -> true | _ -> false)
         && Option.is_some (op_path_of_ident_keyword name) ->
    advance s; advance s; (* IDENT, RPAREN *)
    (match op_path_of_ident_keyword name with
     | Some p -> FA.E_name p
     | None -> assert false)
  | _ ->
    let e = parse_expr s in
    if peek s = COMMA then begin
      let rec collect acc =
        if try_eat s COMMA then begin
          let e2 = parse_expr s in
          collect (e2 :: acc)
        end else List.rev acc
      in
      let es = collect [e] in
      expect s RPAREN;
      FA.E_tuple es
    end else if peek s = CONS then begin
      advance s;
      let rest = parse_expr s in
      expect s RPAREN;
      FA.E_ctor ((["Prims"], "Cons"), [e; rest])
    end else begin
      expect s RPAREN; e
    end

and parse_match s =
  advance s; (* match *)
  let scrut = parse_app_expr s in
  expect s WITH;
  let branches = parse_branches s in
  FA.E_match (scrut, branches)

and parse_branches s =
  let _ = try_eat s PIPE in
  let rec loop () =
    let p = parse_pat s in
    let guard =
      if peek s = IDENT "when" then begin
        advance s; Some (parse_app_expr s)
      end else None
    in
    expect s ARROW;
    let body = parse_expr s in
    let br = (p, guard, body) in
    if peek s = PIPE then begin
      advance s; br :: loop ()
    end else [br]
  in
  loop ()

and parse_fun s =
  advance s; (* fun *)
  let rec collect_binders () =
    match peek s with
    | ARROW -> advance s; []
    | LPAREN ->
      advance s;
      (match peek s with
       | IDENT name ->
         advance s;
         let ty = if try_eat s COLON then parse_ty s else FA.Ty_top in
         expect s RPAREN;
         { FA.b_name = name; b_ty = ty } :: collect_binders ()
       | _ -> expect s RPAREN; collect_binders ())
    | IDENT name ->
      advance s; { FA.b_name = name; b_ty = FA.Ty_top } :: collect_binders ()
    | _ -> advance s; collect_binders ()
  in
  let binders = collect_binders () in
  let body = parse_expr s in
  FA.E_fun (binders, body)

and parse_if s =
  advance s; (* if *)
  let cond = parse_infix_expr s in
  expect s THEN;
  let then_e = parse_expr s in
  let else_e =
    if try_eat s ELSE then Some (parse_expr s)
    else None
  in
  FA.E_if (cond, then_e, else_e)

and parse_let_in s is_rec =
  let name = match eat s with IDENT n -> n | _ -> "_" in
  (* Parse parameters *)
  let rec params () =
    match peek s with
    | LPAREN ->
      advance s;
      (match peek s with
       | IDENT n ->
         advance s;
         let ty = if try_eat s COLON then parse_ty s else FA.Ty_top in
         expect s RPAREN;
         { FA.b_name = n; b_ty = ty } :: params ()
       | _ -> expect s RPAREN; params ())
    | IDENT n when n <> "=" ->
      advance s; { FA.b_name = n; b_ty = FA.Ty_top } :: params ()
    | _ -> []
  in
  let ps = params () in
  let _ret_ty = if try_eat s COLON then Some (parse_ty s) else None in
  expect s EQ;
  let rhs = parse_expr s in
  let body_expr =
    if ps <> [] then FA.E_fun (ps, rhs)
    else rhs
  in
  expect s IN;
  let body = parse_expr s in
  let flavor = if is_rec then FA.Rec else FA.NonRec in
  FA.E_let ((flavor,
    [{ FA.ld_name = name; ld_tysc = None;
       ld_add_unit = false; ld_body = body_expr }]), body)

(* ── Type declaration parser ────────────────────────────────── *)

let parse_type_body s : FA.ty_body option =
  if not (try_eat s EQ) then None
  else match peek s with
  | LBRACE ->
    advance s;
    let rec fields () =
      match peek s with
      | RBRACE -> advance s; []
      | IDENT f ->
        advance s;
        let _ = try_eat s COLON in
        let ty = parse_ty s in
        let _ = try_eat s SEMI in
        (f, ty) :: fields ()
      | _ -> expect s RBRACE; []
    in
    Some (FA.TD_record (fields ()))
  | PIPE | IDENT _ ->
    let _ = try_eat s PIPE in
    let rec ctors () =
      let name = match eat s with IDENT n -> n | _ -> "_" in
      let args =
        if try_eat s OF then begin
          let rec tys () =
            let t = parse_ty_atom s in
            if peek s = STAR then (advance s; t :: tys ())
            else [t]
          in
          tys ()
        end else []
      in
      if try_eat s PIPE then (name, args) :: ctors ()
      else [(name, args)]
    in
    Some (FA.TD_variant (ctors ()))
  | _ ->
    let _ty = parse_ty s in
    None (* type abbreviation — we skip these *)

let parse_type_decls s : (string * FA.ident list * FA.ty_body option) list =
  let rec loop () =
    let name = match eat s with IDENT n -> n | _ -> "_" in
    let params =
      let rec collect () =
        match peek s with
        | IDENT "'" ->
          advance s;
          (match eat s with IDENT n -> n | _ -> "_") :: collect ()
        | _ -> []
      in
      collect ()
    in
    let body = parse_type_body s in
    let decl = (name, params, body) in
    if try_eat s AND then decl :: loop ()
    else [decl]
  in
  loop ()

(* ── Top-level parser ───────────────────────────────────────── *)

let parse_toplevel s : (string list * FA.module_item list) =
  let deps = ref [] in
  let items = ref [] in
  let rec loop () =
    match peek s with
    | EOF -> ()
    | OPEN ->
      advance s;
      (match eat s with
       | IDENT name -> deps := name :: !deps
       | _ -> ());
      loop ()
    | TYPE ->
      advance s;
      let decls = parse_type_decls s in
      items := FA.MI_type decls :: !items;
      loop ()
    | LET ->
      advance s;
      let is_rec = try_eat s REC in
      let name = match peek s with IDENT n -> advance s; n | _ -> advance s; "_" in
      (* Skip __proj__ generated accessors *)
      if String.length name >= 8 && String.sub name 0 8 = "__proj__" then begin
        (* Skip until next top-level let or type or EOF *)
        let depth = ref 0 in
        let rec skip () =
          match peek s with
          | EOF -> ()
          | LPAREN | LBRACKET | LBRACE -> advance s; incr depth; skip ()
          | RPAREN | RBRACKET | RBRACE -> advance s; decr depth; skip ()
          | LET | TYPE | OPEN when !depth = 0 -> ()
          | _ -> advance s; skip ()
        in
        skip (); loop ()
      end else begin
        let rec params () =
          match peek s with
          | LPAREN ->
            advance s;
            (match peek s with
             | IDENT n ->
               advance s;
               let ty = if try_eat s COLON then parse_ty s else FA.Ty_top in
               expect s RPAREN;
               { FA.b_name = n; b_ty = ty } :: params ()
             | _ -> expect s RPAREN; params ())
          | IDENT n when n <> "=" && n <> ":" ->
            advance s;
            { FA.b_name = n; b_ty = FA.Ty_top } :: params ()
          | _ -> []
        in
        let ps = params () in
        let tysc =
          if try_eat s COLON then begin
            let ret_ty = parse_ty s in
            (* Build arrow type from params *)
            let full_ty = List.fold_right (fun (b : FA.binder) acc ->
              FA.Ty_fun (b.b_ty, acc)
            ) ps ret_ty in
            Some ([], full_ty)
          end else None
        in
        expect s EQ;
        let body = parse_expr s in
        let body =
          if ps <> [] then FA.E_fun (ps, body)
          else body
        in
        let needs_unit = ps = [] && (match tysc with
          | Some (_, FA.Ty_fun _) -> true | _ -> false) in
        let flavor = if is_rec then FA.Rec else FA.NonRec in
        items := FA.MI_let (flavor,
          [{ FA.ld_name = name; ld_tysc = tysc;
             ld_add_unit = needs_unit; ld_body = body }]) :: !items;
        loop ()
      end
    | _ -> advance s; loop ()  (* skip unknown top-level *)
  in
  loop ();
  (List.rev !deps, List.rev !items)

(* ── Public API ─────────────────────────────────────────────── *)

(** Derive module name from filename: "GitParse.ml" → ["GitParse"] *)
let module_name_of_path path =
  let base = Filename.remove_extension (Filename.basename path) in
  [base]

(** Collect names of top-level let bindings *)
let collect_local_names (items : FA.module_item list) : string list =
  List.concat_map (function
    | FA.MI_let (_, defs) -> List.map (fun (d : FA.let_def) -> d.ld_name) defs
    | _ -> []
  ) items

(** Rewrite E_var refs to local functions as E_name with module path *)
let rec resolve_locals (mod_name : string list) (locals : string list) (e : FA.expr) : FA.expr =
  let r = resolve_locals mod_name locals in
  match e with
  (* Prims constants that F* extracts as qualified names *)
  | FA.E_name ((["Prims"], "int_zero")) -> FA.E_const (FA.C_int "0")
  | FA.E_name ((["Prims"], "int_one")) -> FA.E_const (FA.C_int "1")
  | FA.E_var name when List.mem name locals -> FA.E_name (mod_name, name)
  | FA.E_app (FA.E_ctor (path, []), args) -> FA.E_ctor (path, List.map r args)
  | FA.E_app (f, args) -> FA.E_app (r f, List.map r args)
  | FA.E_fun (bs, body) -> FA.E_fun (bs, r body)
  | FA.E_let ((flav, defs), body) ->
    let defs' = List.map (fun (d : FA.let_def) ->
      { d with ld_body = r d.ld_body }) defs in
    FA.E_let ((flav, defs'), r body)
  | FA.E_match (scrut, branches) ->
    FA.E_match (r scrut,
      List.map (fun (p, g, b) -> (p, Option.map r g, r b)) branches)
  | FA.E_ctor (path, args) -> FA.E_ctor (path, List.map r args)
  | FA.E_tuple es -> FA.E_tuple (List.map r es)
  | FA.E_record fields -> FA.E_record (List.map (fun (k, v) -> (k, r v)) fields)
  | FA.E_proj (e, f) -> FA.E_proj (r e, f)
  | FA.E_if (c, t, e_opt) -> FA.E_if (r c, r t, Option.map r e_opt)
  | FA.E_seq (a, b) -> FA.E_seq (r a, r b)
  | FA.E_coerce e -> FA.E_coerce (r e)
  | e -> e

let resolve_module_locals (m : FA.fstar_module) : FA.fstar_module =
  let locals = collect_local_names m.m_body in
  let body = List.map (function
    | FA.MI_let (flav, defs) ->
      FA.MI_let (flav, List.map (fun (d : FA.let_def) ->
        { d with ld_body = resolve_locals m.m_name locals d.ld_body }
      ) defs)
    | item -> item
  ) m.m_body in
  { m with m_body = body }

(** Load an F* OCaml extraction (.ml) file and return our clean AST. *)
let load_ml (path : string) : FA.fstar_module =
  let ic = open_in path in
  let n = in_channel_length ic in
  let input = Bytes.create n in
  really_input ic input 0 n;
  close_in ic;
  let tokens = tokenize (Bytes.to_string input) in
  let s = { toks = tokens; list_depth = 0 } in
  let (deps, body) = parse_toplevel s in
  let m = { FA.m_name = module_name_of_path path;
            m_deps = deps;
            m_body = body } in
  resolve_module_locals m

(** Load an F* .ast file (Marshal format) — not yet implemented.
    Use load_ml with --codegen OCaml instead. *)
let load_ast (_path : string) : FA.fstar_module =
  failwith "load_ast: use load_ml with --codegen OCaml instead"
