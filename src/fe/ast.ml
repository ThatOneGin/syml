(*
 * Syml:
 *  Syml's abstract syntax tree
 *)

type field = {
  mutable idx: int;
  name: string;
}

type operator =
  | OADD | OSUB | ODIV | OMUL | OEQU | ONEQ | OINVALID
type expr =
  | Number of int
  | String of string
  | Binop of (expr * operator * expr)
  | Ident of string
  | Call of callexpr
  | Cast of castexpr
  | Fieldaccess of (expr * field)
  | Typeinfo of typeinfoexpr
  | Templatearg of templatearg
and templatearg = {
    e: expr;
    mutable ty: Dtypes.datatype;
  }
and castexpr = {
    e: expr;
    mutable ty: Dtypes.datatype;
  }
and callexpr = {
    mutable caller: expr;
    args: expr array;
  }
and typeinfoexpr = {
    mutable ty: Dtypes.datatype;
  }

type stat =
  | Var of vard
  | Return of expr
  | Asm of asm
  | Voidcall of vcall
  | Block of block
  | Ifstat of ifstat
  | While of whilestat
and toplevel =
  | Func of funct
  | Globvar of vard
  | Extern of extern
  | Typedef of (string * Dtypes.datatype)
  | Template of template
and block = {
    mutable body: stat array;
  }
and param = {
    name: string;
    mutable ty: Dtypes.datatype;
  }
and funct = {
    name: string;
    altname: string option;
    blk: block;
    mutable ty: Dtypes.datatype;
    mutable params: param array;
  }
and vard = {
    name: string;
    mutable ty: Dtypes.datatype;
    value: expr;
  }
and vcall = {
    mutable func: expr;
    args: expr array;
  }
and ifstat = {
    cond: expr;
    blk: block;
  }
and whilestat = {
    cond: expr;
    blk: block;
  }
and asm = {
    code: string;
    inputs: expr array;
  }
and extern = {
    name: string; (* name used in the program *)
    altname: string option; (* name used in the backend *)
    mutable ty: Dtypes.datatype;
  }
and template = {
    param: string;
    decl: toplevel;
  }

let block_append (b: block) (s: stat): unit =
  b.body <- Array.append b.body [|s|]; ()
;;

type ast_visitor = {
    visit_expr: ast_visitor -> expr -> unit;
    visit_stat: ast_visitor -> stat -> unit;
    visit_blk: ast_visitor -> block -> unit;
    visit_toplevel: ast_visitor -> toplevel -> unit;
  }

let (ast_default_visitor: ast_visitor) =
  let visit_expr a e =
    let ve = a.visit_expr a in
    match e with
    | Binop (l, _, r) -> ve l; ve r
    | Call c -> ve c.caller; Array.iter ve c.args
    | Fieldaccess (lv, _) -> ve lv
    | Templatearg tmpl -> ve tmpl.e
    | _ -> ()
  in
  let visit_stat a s =
    let ve = a.visit_expr a in
    let vb = a.visit_blk a in
    match s with
    | Var v -> ve v.value
    | Return e -> ve e
    | Asm asm -> Array.iter ve asm.inputs
    | Voidcall vc -> ve vc.func; Array.iter ve vc.args
    | Block b -> vb b
    | Ifstat i -> ve i.cond; vb i.blk
    | While w -> ve w.cond; vb w.blk
  in
  let visit_blk a b =
    let vs = a.visit_stat a in
    Array.iter vs b.body
  in
  let visit_toplevel a t =
    let ve = a.visit_expr a in
    let vb = a.visit_blk a in
    match t with
    | Func f -> vb f.blk
    | Globvar v -> ve v.value
    | _ -> ()
  in
  {
    visit_expr = visit_expr;
    visit_stat = visit_stat;
    visit_blk = visit_blk;
    visit_toplevel = visit_toplevel;
  }
;;

type ast_mod = {
    mod_name: string;
    mutable mod_body: toplevel list;
  }

let new_mod name: ast_mod = {
    mod_name = name;
    mod_body = [];
  }
;;

let mod_append (md: ast_mod) (t: toplevel): unit =
  md.mod_body <- md.mod_body @ [t]
;;

(* returns the type signature of a toplevel structure (if any) *)
let rec type_sig_of_toplevel = function
  | Func f -> Dtypes.Fptr {
    ret = f.ty;
    args = List.init (Array.length f.params) (fun i -> f.params.(i).ty);
  }
  | Globvar g -> g.ty
  | Extern e -> e.ty
  | Typedef (_, t) -> t
  | Template t -> type_sig_of_toplevel t.decl
;;

(* returns the name of the declaration of a toplevel structure (if any) *)
let rec name_of_toplevel = function
  | Func f -> f.name
  | Globvar g -> g.name
  | Extern e -> e.name
  | Typedef (n, _) -> n
  | Template t -> name_of_toplevel t.decl
;;

(* check if e compiles to a name *)
let compile_to_name (e: expr): string option =
  match e with
  | Ident s -> Some s
  | _ -> None
;;

let rec clone_block (b: block): stat array =
  let rec clone_type (t: Dtypes.datatype) =
    match t with
    | Ptr t -> Dtypes.Ptr (clone_type t)
    | Fptr f -> Dtypes.Fptr {ret = clone_type f.ret;
                      args = List.map clone_type f.args;}
    | Generic (t1, t2) -> Dtypes.Generic (clone_type t1, clone_type t2)
    | Struct fields ->
        Struct (List.map (fun (name, ty) -> (name, clone_type ty)) fields)
    | _ -> t
  in
  let rec clone_exp (e: expr) =
    match e with
    | Binop (l, o, r) -> Binop (clone_exp l, o, clone_exp r)
    | Call c -> Call {caller = clone_exp c.caller;
                      args = Array.map clone_exp c.args;}
    | Cast c -> Cast {c with e = clone_exp c.e;}
    | Fieldaccess (e, f) -> Fieldaccess (clone_exp e, f)
    | Typeinfo t -> Typeinfo {ty = clone_type t.ty}
    | Templatearg t -> Templatearg {e = clone_exp t.e; ty = clone_type t.ty;}
    | _ -> e
  in
  let clone_stat = function
    | Var v -> Var {v with value = clone_exp v.value}
    | Return e -> Return (clone_exp e)
    | Asm asm -> Asm {asm with inputs = Array.map clone_exp asm.inputs}
    | Voidcall vc -> Voidcall {func = clone_exp vc.func; args = Array.map clone_exp vc.args;}
    | Block b -> Block {body = clone_block b}
    | Ifstat i -> Ifstat {cond = clone_exp i.cond; blk = {body = clone_block i.blk}}
    | While w -> While {cond = clone_exp w.cond; blk = {body = clone_block w.blk}}
  in
  Array.map clone_stat b.body
;;