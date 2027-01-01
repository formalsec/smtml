(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Module that performs two 'important' rewritings:

    1. Replace symbols' [Ty_none] with the correct type specified in
    {e declare-const}.

    2. Propagate the correct theory encoding for [Unop], [Binop], [Relop], and
    [Triop].

    3. Inlines [Let_in] binders into a single big expr *)

module Symb_map = Map.Make (Symbol)

(* TODO: Add proper logs *)
let debug = false

let debug fmt k = if debug then k (Fmt.epr fmt)

let unify_types tys =
  match tys with
  | [] -> Ty.Ty_none
  | [ ty ] -> ty
  | ty1 :: ty2 :: rest ->
    let unify t1 t2 =
      if Ty.equal t1 t2 then Some t1
      else
        match (t1, t2) with
        | Ty.Ty_int, Ty.Ty_real | Ty.Ty_real, Ty.Ty_int -> Some Ty.Ty_real
        | Ty.Ty_str, Ty.Ty_int | Ty.Ty_int, Ty.Ty_str -> Some Ty.Ty_int
        | _ -> None
    in
    let rec fold tys acc =
      match tys with
      | [] -> acc
      | hd :: tl -> (
        match unify acc hd with
        | Some t -> fold tl t
        | None -> Fmt.failwith "Type mismatch in rewrite_ty" )
    in
    fold rest
      ( match unify ty1 ty2 with
      | Some t -> t
      | None -> Fmt.failwith "Type mismatch" )

(* FIXME: This is a very basic way to infer types. I'm surprised it even works *)
let rewrite_ty unknown_ty tys =
  match unknown_ty with
  | Ty.Ty_none ->
    let ty = unify_types tys in
    debug "  rewrite_ty: %a -> %a@." (fun k -> k Ty.pp unknown_ty Ty.pp ty);
    ty
  | ty -> ty

(** Propagates types in [type_map] and inlines [Let_in] binders *)
let rec rewrite_expr (type_map, expr_map) hte ~no_simpls =
  debug "rewrite_expr: %a@." (fun k -> k Expr.pp hte);
  match Expr.view hte with
  | Val _ -> hte
  | Ptr { base; offset } ->
    let base = Bitvector.to_int32 base in
    Expr.ptr base (rewrite_expr (type_map, expr_map) offset ~no_simpls)
  | Symbol sym ->
    (* Avoid rewriting well-typed symbols already *)
    begin if not (Ty.equal Ty_none (Symbol.type_of sym)) then hte
    else
      match Symb_map.find_opt sym type_map with
      | None -> (
        match Symb_map.find_opt sym expr_map with
        | None -> Fmt.failwith "Undefined symbol: %a" Symbol.pp sym
        | Some expr -> expr )
      | Some ty -> Expr.symbol { sym with ty }
    end
  | List htes ->
    Expr.list (List.map (rewrite_expr (type_map, expr_map) ~no_simpls) htes)
  | App
      ( ({ name = Simple ("fp.add" | "fp.sub" | "fp.mul" | "fp.div"); _ } as sym)
      , [ rm; a; b ] ) ->
    let rm = rewrite_expr (type_map, expr_map) rm ~no_simpls in
    let a = rewrite_expr (type_map, expr_map) a ~no_simpls in
    let b = rewrite_expr (type_map, expr_map) b ~no_simpls in
    let ty = rewrite_ty Ty_none [ Expr.return_type a; Expr.return_type b ] in
    Expr.app { sym with ty } [ rm; a; b ]
  | App (({ name = Simple "fp.fma"; _ } as sym), [ rm; a; b; c ]) ->
    let rm = rewrite_expr (type_map, expr_map) rm ~no_simpls in
    let a = rewrite_expr (type_map, expr_map) a ~no_simpls in
    let b = rewrite_expr (type_map, expr_map) b ~no_simpls in
    let c = rewrite_expr (type_map, expr_map) c ~no_simpls in
    let ty =
      rewrite_ty Ty_none
        [ Expr.return_type a; Expr.return_type b; Expr.return_type c ]
    in
    Expr.app { sym with ty } [ rm; a; b; c ]
  | App
      ( ({ name = Simple ("fp.sqrt" | "fp.roundToIntegral"); _ } as sym)
      , [ rm; a ] ) ->
    let rm = rewrite_expr (type_map, expr_map) rm ~no_simpls in
    let a = rewrite_expr (type_map, expr_map) a ~no_simpls in
    let ty = rewrite_ty Ty_none [ Expr.return_type a ] in
    Expr.app { sym with ty } [ rm; a ]
  | App (sym, htes) ->
    let sym =
      match Symb_map.find_opt sym type_map with
      | None -> Fmt.failwith "Undefined symbol: %a" Symbol.pp sym
      | Some ty -> { sym with ty }
    in
    Expr.app sym (List.map (rewrite_expr (type_map, expr_map) ~no_simpls) htes)
  | Unop (ty, op, hte) ->
    let hte = rewrite_expr (type_map, expr_map) hte ~no_simpls in
    let ty = rewrite_ty ty [ Expr.return_type hte ] in
    if no_simpls then Expr.raw_unop ty op hte else Expr.unop ty op hte
  | Binop (ty, Select, hte1, hte2) ->
    let hte1 = rewrite_expr (type_map, expr_map) hte1 ~no_simpls in
    let hte2 = rewrite_expr (type_map, expr_map) hte2 ~no_simpls in
    let elem_ty =
      match Expr.return_type hte1 with
      | Ty_array (index, elem) ->
        if not (Ty.equal (Expr.return_type hte2) index) then
          Fmt.failwith "select: expected index type %a, got %a" Ty.pp index
            Ty.pp (Expr.return_type hte2)
        else elem
      | ty -> Fmt.failwith "select: expected array type, got %a" Ty.pp ty
    in
    (* None case is needed because we don't properly parse array types *)
    if not (Ty.equal ty elem_ty || Ty.equal ty Ty_none) then
      Fmt.failwith "select: expected element type %a, got %a" Ty.pp elem_ty
        Ty.pp ty;
    if no_simpls then Expr.raw_binop elem_ty Select hte1 hte2
    else Expr.binop elem_ty Select hte1 hte2
  | Binop (ty, op, hte1, hte2) ->
    let hte1 = rewrite_expr (type_map, expr_map) hte1 ~no_simpls in
    let hte2 = rewrite_expr (type_map, expr_map) hte2 ~no_simpls in
    let ty = rewrite_ty ty [ Expr.return_type hte1; Expr.return_type hte2 ] in
    if no_simpls then Expr.raw_binop ty op hte1 hte2
    else Expr.binop ty op hte1 hte2
  | Triop (ty, Store, hte1, hte2, hte3) ->
    let hte1 = rewrite_expr (type_map, expr_map) hte1 ~no_simpls in
    let hte2 = rewrite_expr (type_map, expr_map) hte2 ~no_simpls in
    let hte3 = rewrite_expr (type_map, expr_map) hte3 ~no_simpls in
    let arr_ty =
      match Expr.return_type hte1 with
      | Ty_array (index, elem) as arr_ty ->
        if not (Ty.equal (Expr.return_type hte2) index) then
          Fmt.failwith "store: expected index type %a, got %a" Ty.pp index Ty.pp
            (Expr.return_type hte2)
        else if not (Ty.equal (Expr.return_type hte3) elem) then
          Fmt.failwith "store: expected element type %a, got %a" Ty.pp elem
            Ty.pp (Expr.return_type hte3)
        else arr_ty
      | ty -> Fmt.failwith "store: expected array type, got %a" Ty.pp ty
    in
    (* None case is needed because we don't properly parse array types *)
    if not (Ty.equal ty arr_ty || Ty.equal ty Ty_none) then
      Fmt.failwith "store: expected array type %a, got %a" Ty.pp arr_ty Ty.pp ty;
    if no_simpls then Expr.raw_triop arr_ty Store hte1 hte2 hte3
    else Expr.triop arr_ty Store hte1 hte2 hte3
  | Triop (ty, op, hte1, hte2, hte3) ->
    let hte1 = rewrite_expr (type_map, expr_map) hte1 ~no_simpls in
    let hte2 = rewrite_expr (type_map, expr_map) hte2 ~no_simpls in
    let hte3 = rewrite_expr (type_map, expr_map) hte3 ~no_simpls in
    if no_simpls then Expr.raw_triop ty op hte1 hte2 hte3
    else Expr.triop ty op hte1 hte2 hte3
  | Relop (ty, ((Eq | Ne) as op), hte1, hte2) when not (Ty.equal Ty_none ty) ->
    let hte1 = rewrite_expr (type_map, expr_map) hte1 ~no_simpls in
    let hte2 = rewrite_expr (type_map, expr_map) hte2 ~no_simpls in
    if no_simpls then Expr.raw_relop ty op hte1 hte2
    else Expr.relop ty op hte1 hte2
  | Relop (ty, op, hte1, hte2) ->
    let hte1 = rewrite_expr (type_map, expr_map) hte1 ~no_simpls in
    let hte2 = rewrite_expr (type_map, expr_map) hte2 ~no_simpls in
    let ty = rewrite_ty ty [ Expr.return_type hte1; Expr.return_type hte2 ] in
    if no_simpls then Expr.raw_relop ty op hte1 hte2
    else Expr.relop ty op hte1 hte2
  | Cvtop (ty, op, hte) ->
    let hte = rewrite_expr (type_map, expr_map) hte ~no_simpls in
    let ty = rewrite_ty ty [ Expr.return_type hte ] in
    if no_simpls then Expr.raw_cvtop ty op hte else Expr.cvtop ty op hte
  | Naryop (ty, op, htes) ->
    let htes = List.map (rewrite_expr (type_map, expr_map) ~no_simpls) htes in
    if no_simpls then Expr.raw_naryop ty op htes else Expr.naryop ty op htes
  | Extract (hte, h, l) ->
    let hte = rewrite_expr (type_map, expr_map) hte ~no_simpls in
    if no_simpls then Expr.raw_extract hte ~high:h ~low:l
    else Expr.extract hte ~high:h ~low:l
  | Concat (hte1, hte2) ->
    let hte1 = rewrite_expr (type_map, expr_map) hte1 ~no_simpls in
    let hte2 = rewrite_expr (type_map, expr_map) hte2 ~no_simpls in
    if no_simpls then Expr.raw_concat hte1 hte2 else Expr.concat hte1 hte2
  | Binder (Let_in, vars, e) ->
    (* Then, we rewrite the types of the expr *)
    let expr_map =
      List.fold_left
        (fun map e ->
          match Expr.view e with
          | App (sym, [ e ]) ->
            (* Searches the outer expr_map. Because I don't think the list of
               var bindings are in scope for themselves? *)
            let e = rewrite_expr (type_map, expr_map) e ~no_simpls in
            Symb_map.add sym e map
          | _ -> assert false )
        expr_map vars
    in
    rewrite_expr (type_map, expr_map) e ~no_simpls
  | Binder (((Forall | Exists) as quantifier), vars, e) ->
    let type_map, vars =
      List.fold_left
        (fun (map, vars) e ->
          match Expr.view e with
          | Symbol s ->
            (Symb_map.add s (Symbol.type_of s) map, Expr.symbol s :: vars)
          | App (sym, [ e ]) ->
            let ty = Expr.ty e in
            (Symb_map.add sym ty map, Expr.symbol { sym with ty } :: vars)
          | _ -> assert false )
        (type_map, []) vars
    in
    Expr.binder quantifier vars (rewrite_expr (type_map, expr_map) e ~no_simpls)

(** Acccumulates types of symbols in [type_map] and calls rewrite_expr *)
let rewrite_cmd type_map cmd ~no_simpls =
  debug " rewrite_cmd: %a@." (fun k -> k Ast.Command.pp cmd);
  match cmd with
  | Ast.Command.Assert hte ->
    let hte = rewrite_expr (type_map, Symb_map.empty) hte ~no_simpls in
    (type_map, Ast.Command.Assert hte)
  | Check_sat htes ->
    let htes =
      List.map (rewrite_expr (type_map, Symb_map.empty) ~no_simpls) htes
    in
    (type_map, Check_sat htes)
  | Declare_const { id; sort } as cmd -> (Symb_map.add id sort.ty type_map, cmd)
  | Declare_fun { id; sort; _ } as cmd -> (Symb_map.add id sort.ty type_map, cmd)
  | Get_value htes ->
    let htes =
      List.map (rewrite_expr (type_map, Symb_map.empty) ~no_simpls) htes
    in
    (type_map, Get_value htes)
  | cmd -> (type_map, cmd)

let rewrite ?(no_simpls = false) script =
  let _, cmds =
    List.fold_left
      (fun (type_map, cmds) cmd ->
        let type_map, new_cmd = rewrite_cmd type_map cmd ~no_simpls in
        debug "     new_cmd: %a@." (fun k -> k Ast.Command.pp new_cmd);
        (type_map, new_cmd :: cmds) )
      (Symb_map.empty, []) script
  in
  List.rev cmds
