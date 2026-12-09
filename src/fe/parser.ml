(*
 * Syml:
 *  Syml parser
 *)

open Lexer

(*
 * Parser functions and state
 *)

type parser_State =
  {mutable peek: token;
   mutable depth: int;
   ls: lex_State;}

exception Parsing_error of Common.location * string

let ps_new (ls: lex_State): parser_State = {
    peek = lex_next ls;
    depth = 0;
    ls = ls;
  }
;;

let ps_next (ps: parser_State): unit =
  ps.peek <- lex_next ps.ls; ()
;;

let ps_tk2str (ps: parser_State): string =
  match ps.peek with
  | TK_identifier s -> "identifier '" ^ s ^ "'"
  | TK_number n -> "number '" ^ n ^ "'"
  | TK_string s -> "string '" ^ s ^ "'"
  | TK_let -> "<let>"
  | TK_def -> "<def>"
  | TK_return -> "<return>"
  | TK_asm -> "<asm>"
  | TK_if -> "<if>"
  | TK_while -> "<while>"
  | TK_extern -> "<extern>"
  | TK_as -> "<as>"
  | TK_typedef -> "<typedef>"
  | TK_typeinfo -> "<typeinfo>"
  | TK_template -> "<template>"
  | TK_nil -> "<nil>"
  | TK_int -> "<int>"
  | TK_str -> "<str>"
  | TK_i8 -> "<i8>"
  | TK_i16 -> "<i16>"
  | TK_i32 -> "<i32>"
  | TK_i64 -> "<i64>"
  | TK_plus -> "<+>"
  | TK_minus -> "<->"
  | TK_star -> "<*>"
  | TK_slash -> "</>"
  | TK_equ -> "<==>"
  | TK_neq -> "<!=>"
  | TK_gt -> "'>'"
  | TK_lt -> "'<'"
  | TK_lparen -> "<(>"
  | TK_rparen -> "<)>"
  | TK_lbrace -> "<{>"
  | TK_rbrace -> "<}>"
  | TK_lbracket -> "<[>"
  | TK_rbracket -> "<]>"
  | TK_equals -> "<=>"
  | TK_colon -> "<:>"
  | TK_semicolon -> "<;>"
  | TK_comma -> "<,>"
  | TK_dot -> "<.>"
  | TK_EOF -> "<EOF>"
;;

let ps_describe_token (ps: parser_State): string =
  Printf.sprintf "token %s" (ps_tk2str ps);;

let ps_error (ps: parser_State) (msg: string) =
  (Parsing_error (lex_report_location ps.ls, msg));;

let ps_unexpected (ps: parser_State) (expected: string): 'a =
  raise (ps_error ps
    (Printf.sprintf "Unexpected %s, expected %s"
      (ps_describe_token ps) expected))
;;

let ps_enter (ps: parser_State) = ps.depth <- ps.depth + 1;;
let ps_leave (ps: parser_State) = ps.depth <- ps.depth - 1;;

(*
 * This function should only be used
 * when expecting tokens whose constructors
 * don't expect any agument (e.g. reserved keywords and binary/unary operators)
 *)
let ps_expect_sym
      (ps: parser_State)
      (expect: token)
      (message: string): 'a =
  if ps.peek = expect then begin
    ps_next ps; ()
  end else
    ps_unexpected ps message
;;

let ps_iseof (ps: parser_State): bool = ps.peek = TK_EOF;;

(* Expression parsing *)

let parse_name (ps: parser_State): Ast.expr =
  match ps.peek with
  | TK_identifier s -> Ast.Ident s
  | _ -> ps_unexpected ps "name"
;;

let parse_name_as_string (ps: parser_State): string =
  let name = parse_name ps in
  ps_next ps;
  match name with
  | Ast.Ident s -> s
  | _ -> "" (* unreachable *)
;;

let parse_number (ps: parser_State): Ast.expr =
  match ps.peek with
  | TK_number n -> Ast.Number (int_of_string n)
  | _ -> ps_unexpected ps "number"
;;

let parse_string (ps: parser_State): Ast.expr =
  match ps.peek with
  | TK_string s -> Ast.String s
  | _ -> ps_unexpected ps "string"
;;

let getoperator (ps: parser_State): Ast.operator =
  match ps.peek with
  | TK_plus -> Ast.OADD
  | TK_minus -> Ast.OSUB
  | TK_star -> Ast.OMUL
  | TK_slash -> Ast.ODIV
  | TK_equ -> Ast.OEQU
  | TK_neq -> Ast.ONEQ
  | _ -> ps_unexpected ps "binary operator"
;;

(* type = nil | str | i8 | i16 | i32 | i64 *)
let rec parse_type (ps: parser_State): Dtypes.datatype =
  match ps.peek with
  | TK_nil -> ps_next ps; Dtypes.Nil
  | TK_int -> ps_next ps; Dtypes.Int
  | TK_str -> ps_next ps; Dtypes.Str
  | TK_i8 ->  ps_next ps; Dtypes.I8
  | TK_i16 -> ps_next ps; Dtypes.I16
  | TK_i32 -> ps_next ps; Dtypes.I32
  | TK_i64 -> ps_next ps; Dtypes.I64
  | TK_star -> ps_next ps; Dtypes.Ptr (parse_type ps)
  | TK_lbrace -> parse_struct_lit ps
  | TK_identifier s -> ps_next ps; parse_type_param_opt ps (Dtypes.Name s)
  | _ -> ps_unexpected ps "valid type specifier."
and parse_type_param_opt (ps: parser_State) (t: Dtypes.datatype): Dtypes.datatype =
  match ps.peek with
  | TK_lt ->
    ps_next ps;
    let n = parse_type ps in
    ps_expect_sym ps TK_gt "'>'";
    Dtypes.Generic (n, t)
  | _ -> t
and parse_struct_lit (ps: parser_State): Dtypes.datatype =
  let li = ref [] in
  let rec aux () =
    let name = parse_name_as_string ps in
    ps_expect_sym ps TK_colon "':'";
    let ty = parse_type ps in
    li := !li @ [(name, ty)];
    match ps.peek with
    | TK_comma -> ps_next ps; aux ()
    | _ -> ()
  in
  ps_expect_sym ps TK_lbrace "'{'";
  aux ();
  ps_expect_sym ps TK_rbrace "'}' to close struct literal";
  Dtypes.Struct !li
;;

(* simpleexpr = INT | IDENTIFIER | STRING *)
let parse_simpleexpr (ps: parser_State): Ast.expr =
  match ps.peek with
  | TK_number _ ->
    let e = parse_number ps in
    ps_next ps;
    e
  | TK_identifier _ ->
    let e = parse_name ps in
    ps_next ps;
    e
  | TK_string _ ->
    let e = parse_string ps in
    ps_next ps;
    e
  | TK_typeinfo ->
    ps_next ps;
    Ast.Typeinfo {ty = parse_type ps}
  | _ -> ps_unexpected ps "expression"
(* primaryexpr = simpleexpr | '(' expr ')' *)
let rec parse_primaryexpr (ps: parser_State): Ast.expr =
  match ps.peek with
  | TK_lparen ->
    ps_next ps;
    let paren_exp: Ast.expr = parse_expr ps in
    ps_expect_sym ps TK_rparen
      "')' to close grouping expression";
    paren_exp
  | _ -> parse_simpleexpr ps
(* suffixedexpr = primaryexpr | callexpr *)
and parse_suffixedexpr (ps: parser_State): Ast.expr =
  let e: Ast.expr ref = ref (parse_primaryexpr ps) in
  let rec aux _ =
    match ps.peek with
    | TK_lparen ->
      let tmp_e = parse_call ps !e in
      e := tmp_e;
      aux ()
    | TK_dot ->
      ps_next ps;
      let name = parse_name_as_string ps in
      let field: Ast.field = {
          name = name;
          idx = -1;
        }
      in
      let tmp_e = Ast.Fieldaccess (!e, field) in
      e := tmp_e;
      aux ()
    | TK_lt ->
      ps_next ps;
      let t = parse_type ps in
      ps_expect_sym ps TK_gt "'>'";
      e := Ast.Templatearg {
        e = !e;
        ty = t;
      };
      aux ()
    | TK_as ->
      ps_next ps;
      let t = parse_type ps in
      e := Ast.Cast {
        e = !e;
        ty = t;
      };
      aux ()
    | TK_colon ->
      ps_next ps;
      let self = !e in
      let caller = parse_simpleexpr ps in
      let arglist = parse_arglist ps in
      e := Ast.Call {
        caller = caller;
        args = Array.append [|self|] arglist;
      };
      aux ()
    | _ -> ()
  in
  aux ();
  !e
and parse_mulexpr (ps: parser_State): Ast.expr =
  let lhs: Ast.expr ref = ref (parse_suffixedexpr ps) in
  while ps.peek = TK_slash || ps.peek = TK_star do
    let op: Ast.operator = getoperator ps in
    ps_next ps;
    let rhs: Ast.expr = parse_suffixedexpr ps in
    lhs := Ast.Binop (!lhs, op, rhs);
  done;
  !lhs
and parse_addexpr (ps: parser_State): Ast.expr =
  let lhs: Ast.expr ref = ref (parse_mulexpr ps) in
  while
    ps.peek = TK_plus || (* + *)
    ps.peek = TK_minus || (* - *)
    ps.peek = TK_equ || (* == *)
    ps.peek = TK_neq (* != *)
  do
    let op: Ast.operator = getoperator ps in
    ps_next ps;
    let rhs: Ast.expr = parse_mulexpr ps in
    lhs := Ast.Binop (!lhs, op, rhs);
  done;
  !lhs
  (* expr = addexpr *)
and parse_expr (ps: parser_State) = parse_addexpr ps
  (* arglist = '(' (expr ',' | expr) ')'*)
and parse_arglist (ps: parser_State): Ast.expr array =
  ps_expect_sym ps TK_lparen "Expected '(' to open argument list.";
  let li = ref [||] in
  let rec aux (): unit =
    match ps.peek with
    | TK_EOF | TK_rparen -> ()
    | _ ->
      li := Array.append !li [|parse_expr ps|];
      if ps.peek = TK_comma
      then begin
        ps_next ps;
        aux ()
      end else ()
  in
  aux ();
  ps_expect_sym ps TK_rparen "')' to close argument list";
  !li
(* callexpr = primaryexpr '(' arglist ')' *)
and parse_call (ps: parser_State) (caller: Ast.expr): Ast.expr =
  let (arglist: Ast.expr array) = parse_arglist ps in
  Ast.Call {
    caller = caller;
    args = arglist;
  }
;;

(* Statement parsing *)

(* var = 'let' ident '=' expr *)
let parse_var (ps: parser_State): Ast.stat =
  match ps.peek with
  | TK_let ->
    ps_next ps;
    let name: string =
      match ps.peek with
      | TK_identifier s -> ps_next ps; s
      | _ -> ps_unexpected ps "<identifier> token"
    in
    let ty: Dtypes.datatype =
      match ps.peek with
      | TK_colon -> ps_next ps; parse_type ps
      | _ -> Dtypes.Int
    in
    let value: Ast.expr = 
      match ps.peek with
      | TK_equals -> ps_next ps; parse_expr ps
      | _ -> ps_unexpected ps "<=> token"
    in
    let vard: Ast.vard = {
       name = name;
       value = value;
       ty = ty
      } in
    Var vard
  | _ -> ps_unexpected ps "'let' token"
;;

(* return = 'return' expr *)
let parse_return (ps: parser_State): Ast.stat =
  match ps.peek with
  | TK_return ->
    ps_next ps;
    let e: Ast.expr = parse_expr ps in
    Return e
  | _ -> ps_unexpected ps "'return' token"
;;

(* asm = 'asm' string *)
let parse_input_list (ps: parser_State): Ast.expr array =
  ps_expect_sym ps TK_lbracket "Expected '[' to open input list.";
  let li = ref [||] in
  let rec aux (): unit =
    match ps.peek with
    | TK_EOF | TK_rbracket -> ()
    | _ ->
      li := Array.append !li [|parse_simpleexpr ps|];
      if ps.peek = TK_comma
      then begin
        ps_next ps;
        aux ()
      end else ()
  in
  aux ();
  ps_expect_sym ps TK_rbracket "']' to close input list";
  !li
;;

let (empty_input_list:Ast.expr array) = [||];;

let parse_asm (ps: parser_State): Ast.stat =
  ps_expect_sym ps TK_asm "";
  ps_expect_sym ps TK_lparen "'(' token";
  let asm_string =
    match ps.peek with
    | TK_string s -> ps_next ps; s
    | _ -> ps_unexpected ps "string"
  in
  let inp_li =
    match ps.peek with
    | TK_colon ->
      ps_next ps;
      parse_input_list ps
    | TK_rparen ->
      empty_input_list
    | _ -> ps_unexpected ps "')' token"
  in
  ps_expect_sym ps TK_rparen "')' token";
  Ast.Asm {
    code = asm_string;
    inputs = inp_li
  }
;;

(* voidcall = IDENTIFIER '(' arglist ')' *)
let parse_voidcall (ps: parser_State): Ast.stat =
  let c = parse_suffixedexpr ps in
  match c with
  | Ast.Call ce ->
    Ast.Voidcall {
      func = ce.caller;
      args = ce.args;
    }
  | _ -> ps_unexpected ps "statement"
;;

(* stat = var | return | asm | if *)
let rec parse_stat (ps: parser_State): Ast.stat =
  let stat: Ast.stat = 
    match ps.peek with
    | TK_let -> parse_var ps
    | TK_return -> parse_return ps
    | TK_asm -> parse_asm ps
    | TK_lbrace -> Ast.Block (parse_block ps)
    | TK_if -> parse_ifstat ps
    | TK_while -> parse_whilestat ps
    | _ -> parse_voidcall ps
  in
  while ps.peek = TK_semicolon do
    ps_next ps;
  done;
  stat
(* block = '{' stat list '}' *)
and parse_block (ps: parser_State): Ast.block =
  let blk: Ast.block = {body=[||]} in
  ps_expect_sym ps TK_lbrace "expected '{'";
  ps_enter ps; (* enter level *)
  while ps.peek != TK_rbrace  && ps.peek != TK_EOF do
    Ast.block_append blk (parse_stat ps);
  done;
  ps_leave ps; (* leave level *)
  ps_expect_sym ps TK_rbrace "expected '}'";
  blk
and parse_ifstat(ps: parser_State): Ast.stat =
  ps_expect_sym ps TK_if "Expected if";
  ps_expect_sym ps TK_lparen "Expected '(' to open condition at if statement";
  let e: Ast.expr = parse_expr ps in
  ps_expect_sym ps TK_rparen "Expected ')' to close condition at if statement";
  let b: Ast.block = parse_block ps in
  Ast.Ifstat {
    cond = e;
    blk = b;
  }
and parse_whilestat(ps: parser_State): Ast.stat =
  ps_expect_sym ps TK_while "Expected if";
  ps_expect_sym ps TK_lparen "Expected '(' to open condition at while statement";
  let e: Ast.expr = parse_expr ps in
  ps_expect_sym ps TK_rparen "Expected ')' to close condition at while statement";
  let b: Ast.block = parse_block ps in
  Ast.While {
    cond = e;
    blk = b;
  }
;;

(* param = TK_identifier ':' type  *)
let parse_params (ps: parser_State): Ast.param array =
  let params: Ast.param array ref  = ref [||] in
  let rec aux (ps: parser_State) (params: Ast.param array ref) =
    match ps.peek with
    | TK_identifier s ->
      let name = s in
      ps_next ps;
      let param: Ast.param = {
        name = name;
        ty = match ps.peek with
          | TK_colon -> ps_next ps; parse_type ps
          | _ -> Dtypes.Int
      } in
      params := Array.append !params [|param|];
      if ps.peek = TK_comma then begin
        ps_next ps;
        aux ps params
      end else ()
    | TK_rparen -> ()
    | _ -> ps_unexpected ps "identifier"
  in
  aux ps params;
  ps_expect_sym ps TK_rparen "enclosing parenthesis in parameter list";
  !params
;;

(* func = 'def' '(' params ')' '{' stat list '}' *)
let parse_func (ps: parser_State): Ast.toplevel =
  match ps.peek with
  | TK_def ->
    ps_next ps;
    let name: string = parse_name_as_string ps in
    let altname: string option =
      match ps.peek with
      | TK_as -> ps_next ps; Some (parse_name_as_string ps)
      | _ -> None
    in
    ps_expect_sym ps TK_lparen "expected '('";
    let params: Ast.param array = parse_params ps in
    let ty: Dtypes.datatype =
      match ps.peek with
      | TK_colon -> ps_next ps; parse_type ps
      | _ -> Dtypes.Int
    in
    let fdesc: Ast.funct = {
        name = name;
        altname = altname;
        ty = ty;
        blk = parse_block ps;
        params = params;
      } in
    Ast.Func fdesc
  | _ -> ps_unexpected ps "'def' token"
;;

let parse_globvar (ps: parser_State): Ast.toplevel =
  match ps.peek with
  | TK_let -> begin
    match parse_var ps with
    | Var v -> Ast.Globvar v
    | _ -> Common.unreachable "" ""
  end
  | _ -> ps_unexpected ps "'let' token"
;;

let parse_type_list (ps: parser_State): Dtypes.datatype list =
  let types: Dtypes.datatype list ref = ref [] in
  let rec aux () =
    types := !types @ [parse_type ps];
    match ps.peek with
    | TK_comma -> ps_next ps; aux ()
    | _ -> ()
  in
  aux ();
  !types
;;

let parse_extern (ps: parser_State): Ast.toplevel =
  let parse_altname () =
    match ps.peek with
    | TK_as ->
      ps_next ps;
      Some (parse_name_as_string ps)
    | _ ->
      None
  in
  ps_expect_sym ps TK_extern "'extern' token";
  match ps.peek with
  | TK_def ->
    ps_next ps;
    let name = parse_name_as_string ps in
    ps_expect_sym ps TK_lparen "'(' to open parameter list";
    let ty = parse_type_list ps in
    ps_expect_sym ps TK_rparen "')' to close parameter list";
    ps_expect_sym ps TK_colon "':' for type specifier";
    let ret = parse_type ps in
    let altname = parse_altname () in
    Extern {
      name = name;
      altname = altname;
      ty = Dtypes.Fptr {
        ret = ret;
        args = ty;
      }
    }
  | TK_identifier name ->
    ps_next ps;
    ps_expect_sym ps TK_colon "':' for type specifier";
    let ty = parse_type ps in
    let altname = parse_altname () in
    Extern {
      name = name;
      altname = altname;
      ty = ty
    }
  | _ -> ps_unexpected ps "function or variable declaration"
;;

let parse_typedef (ps: parser_State): Ast.toplevel =
  ps_expect_sym ps TK_typedef "'typedef'";
  let name = parse_name_as_string ps in
  let ty = parse_type ps in
  Ast.Typedef (name, ty)
;;

let rec parse_toplevel (ps: parser_State): Ast.toplevel =
  match ps.peek with
  | TK_let -> parse_globvar ps
  | TK_def -> parse_func ps
  | TK_extern -> parse_extern ps
  | TK_typedef -> parse_typedef ps
  | TK_template -> parse_template ps
  | _ -> ps_unexpected ps "variable or function statement"

and parse_template (ps: parser_State): Ast.toplevel =
  ps_next ps;
  ps_expect_sym ps TK_lt "'<'";
  let name = parse_name_as_string ps in
  ps_expect_sym ps TK_gt "'>'";
  let decl = parse_toplevel ps in
  Ast.Template {
    param = name;
    decl = decl;
  }
;;

let parse (name: string) (src: string): Ast.ast_mod =
  let ls = lex_new name src in
  let ps = ps_new ls in
  let md = Ast.new_mod name in
  while not (ps_iseof ps) do
    Ast.mod_append md @@ parse_toplevel ps
  done;
  md
;;