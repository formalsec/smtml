(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2024 formalsec *)
(* Written by the Smtml programmers *)

%{
module Env = Map.Make (String)
open Value
open Ty
open Expr

let symbol_of_env env x =
  match Env.find_opt x env with
  | Some sym -> sym
  | None -> Symbol.make_const Ty_none x

let bind_vars env vars =
  let vars, env =
    List.fold_left
      (fun (acc, env) (name, ty) ->
        let ty =
          match ty with
          | Some ty -> ty
          | None -> (
            match Env.find_opt name env with
            | Some sym -> Symbol.type_of sym
            | None -> Ty_none )
        in
        let sym = Symbol.make_var ty name in
        (sym :: acc, Env.add name sym env) )
      ([], env) vars
  in
  (List.rev vars, env)
%}

%token PTR
%token EXTRACT
%token CONCAT
%token LPAREN
%token RPAREN
%token ASSERT
%token IMPLIES
%token FORALL EXISTS
%token LET_CONST CHECK_SAT GET_MODEL SET_LOGIC
%token PUSH POP
(*%token HOLE*)
%token EOF

%token <Z.t> NUM
%token <float> DEC
%token <string> HEX
%token <bool> BOOL
%token <string> STR
%token <string> SYMBOL
%token <Ty.t * Ty.Unop.t> UNARY
%token <Ty.t * Ty.Unop.t> FAKE_BINARY
%token <Ty.t * Ty.Binop.t> BINARY
%token <Ty.t * Ty.Triop.t> TERNARY
%token <Ty.t * Ty.Relop.t> RELOP
%token <Ty.t * Ty.Cvtop.t> CVTOP
%token <Ty.t * Ty.Naryop.t> NARY
%token <Ty.t> TYPE
%token <Logic.t> LOGIC

%start <Ast.Script.t> script
%start <Expr.t> expression
%%

let script := stmts = list(stmt); EOF; {
  let _, stmts =
    List.fold_left
      (fun (env, acc) f ->
        let stmt, env = f env in
        (env, stmt :: acc) )
      (Env.empty, []) stmts
  in
  List.rev stmts
}

let expression := e = sexpr_with_decls; EOF; { e Env.empty }

let sexpr_with_decls :=
  | decl = declaration; e = sexpr_with_decls; { fun env -> e (decl env) }
  | e = sexpr; { fun env -> e env }

let symbol_name :=
  | x = SYMBOL; { x }
  | IMPLIES; { "implies" }
  | FORALL; { "forall" }
  | EXISTS; { "exists" }

let declaration :=
  LPAREN; LET_CONST; x = symbol_name; t = TYPE; RPAREN;
    { fun env -> Env.add x (Symbol.make_const t x) env }

let stmt :=
  | LPAREN; LET_CONST; x = symbol_name; t = TYPE; RPAREN;
    {
      fun env ->
        let sym = Symbol.make_const t x in
        ( Ast.Command.Declare_const { id = sym; sort = sym }
        , Env.add x sym env )
    }
  | LPAREN; ASSERT; e = sexpr; RPAREN;
    { fun env -> (Ast.Command.Assert (e env), env) }
  | LPAREN; CHECK_SAT; RPAREN; { fun env -> (Ast.Command.Check_sat [], env) }
  | LPAREN; PUSH; RPAREN; { fun env -> (Ast.Command.Push 1, env) }
  | LPAREN; POP; n = NUM; RPAREN; { fun env -> (Ast.Command.Pop (Z.to_int n), env) }
  | LPAREN; GET_MODEL; RPAREN; { fun env -> (Ast.Command.Get_model, env) }
  | LPAREN; SET_LOGIC; l = LOGIC; RPAREN; { fun env -> (Ast.Command.Set_logic l, env) }

let sexpr :=
  | x = symbol_name; { fun env -> Expr.symbol (symbol_of_env env x) }
  | c = spec_constant; { fun _env -> value c }
  | LPAREN; op = paren_op; RPAREN; { op }

let binder_var :=
  | x = symbol_name; { (x, None) }
  | LPAREN; x = symbol_name; t = TYPE; RPAREN; { (x, Some t) }

let paren_op :=
  | PTR; LPAREN; _ = TYPE; x = NUM; RPAREN; offset = sexpr;
    { fun env -> Expr.ptr (Int32.of_int (Z.to_int x)) (offset env) }
  | FORALL; LPAREN; vars = list(binder_var); RPAREN; e = sexpr;
    { fun env ->
        let vars, env = bind_vars env vars in
        Expr.forall (List.map Expr.symbol vars) (e env) }
  | EXISTS; LPAREN; vars = list(binder_var); RPAREN; e = sexpr;
    { fun env ->
        let vars, env = bind_vars env vars in
        Expr.exists (List.map Expr.symbol vars) (e env) }
  | IMPLIES; e1 = sexpr; e2 = sexpr;
    { fun env -> Expr.binop Ty_bool Implies (e1 env) (e2 env) }
  | (ty, op) = UNARY; e = sexpr; { fun env -> Expr.unop ty op (e env) }
  | (ty, op) = FAKE_BINARY; n = NUM; e = sexpr;
    { fun env ->
        let op =
          match op with
          | Rotr 0 -> Ty.Unop.Rotr (Z.to_int n)
          | Rotl 0 -> Rotl (Z.to_int n)
          | _ ->
            Fmt.failwith "Malformed fake binary paren_op: %a %a"
              Ty.Unop.pp op Z.pp_print n
        in
        Expr.unop ty op (e env)
    }
  | (ty, op) = BINARY; e1 = sexpr; e2 = sexpr;
    { fun env -> Expr.binop ty op (e1 env) (e2 env) }
  | (ty, op) = TERNARY; e1 = sexpr; e2 = sexpr; e3 = sexpr;
    { fun env -> Expr.triop ty op (e1 env) (e2 env) (e3 env) }
  | (ty, op) = CVTOP; e = sexpr; { fun env -> Expr.cvtop ty op (e env) }
  | (ty, op) = RELOP; e1 = sexpr; e2 = sexpr;
    { fun env -> Expr.relop ty op (e1 env) (e2 env) }
  | (ty, op) = NARY; es = list(sexpr);
    { fun env -> Expr.naryop ty op (List.map (fun e -> e env) es) }
  | EXTRACT; e = sexpr; l = NUM; h = NUM;
    { fun env -> Expr.extract (e env) ~high:(Z.to_int h) ~low:(Z.to_int l) }
  | CONCAT; e1 = sexpr; e2 = sexpr;
    { fun env -> Expr.concat (e1 env) (e2 env) }

let spec_constant :=
  | x = NUM; { Int x }
  | x = DEC; { Real x }
  | x = STR; { Str x }
  | x = BOOL; { if x then True else False }
  | LPAREN; ty = TYPE; x = NUM; RPAREN;
    {
      match ty with
      | Ty_bitv 32 -> Bitv (Bitvector.of_int32 (Z.to_int32 x))
      | Ty_bitv 64 -> Bitv (Bitvector.of_int64 (Z.to_int64 x))
      | _ -> Fmt.failwith "invalid bitv type"
    }
  | LPAREN; ty = TYPE; x = DEC; RPAREN;
    {
      match ty with
      | Ty_fp 32 -> Num (F32 (Int32.bits_of_float x))
      | Ty_fp 64 -> Num (F64 (Int64.bits_of_float x))
      | _ -> Fmt.failwith "invalid fp type"
    }
  | LPAREN; ty = TYPE; x = HEX; RPAREN;
    {
      match ty with
      | Ty_bitv 32 -> Bitv (Bitvector.of_int32 (Int32.of_string x))
      | Ty_bitv 64 -> Bitv (Bitvector.of_int64 (Int64.of_string x))
      | Ty_fp 32 -> Num (F32 (Int32.of_string x))
      | Ty_fp 64 -> Num (F64 (Int64.of_string x))
      | _ -> Fmt.failwith "invalid type"
    }
