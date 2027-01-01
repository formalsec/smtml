(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

module M = struct
  module Make () : Mappings_intf.M = struct
    module Internals = struct
      let name = "minisat"

      let caches_consts = false

      let is_available = true

      let was_interrupted = ref false
    end

    let unsupported feature =
      raise
        (Solver_error.E
           (Solver_error.make
              (Solver_error.Unsupported { solver = Internals.name; feature }) )
        )

    let invalid_state msg =
      raise (Solver_error.E (Solver_error.make (Solver_error.Invalid_state msg)))

    type ty = Ty.t

    type term = Expr.t

    type interp = Expr.t

    type model = bool Symbol.Map.t

    type solver =
      { mutable msat : Minisat.t
      ; mutable next_var : int
      ; mutable true_lit : Minisat.Lit.t
      ; mutable false_lit : Minisat.Lit.t
      ; mutable clauses_rev : Minisat.Lit.t list list
      ; mutable sym_vars : Minisat.Lit.t Symbol.Map.t
      ; mutable stack : snapshot list
      ; mutable unsat : bool
      ; mutable interrupted : bool
      ; mutable last_result : [ `Sat | `Unsat | `Unknown ] option
      ; mutable model_assign : bool Symbol.Map.t
      }

    and snapshot =
      { snap_clauses_rev : Minisat.Lit.t list list
      ; snap_next_var : int
      ; snap_sym_vars : Minisat.Lit.t Symbol.Map.t
      }

    type handle = unit

    type optimizer = unit

    type func_decl = string * Ty.t list * Ty.t

    let true_ = Expr.value Value.True

    let false_ = Expr.value Value.False

    let int _ = unsupported "int"

    let real _ = unsupported "real"

    let const name ty = Expr.symbol (Symbol.make_const ty name)

    let var name ty = Expr.symbol (Symbol.make_var ty name)

    let not_ t = Expr.raw_unop Ty.Ty_bool Ty.Unop.Not t

    let and_ t1 t2 = Expr.raw_binop Ty.Ty_bool Ty.Binop.And t1 t2

    let or_ t1 t2 = Expr.raw_binop Ty.Ty_bool Ty.Binop.Or t1 t2

    let logand ts = Expr.raw_naryop Ty.Ty_bool Ty.Naryop.Logand ts

    let logor ts = Expr.raw_naryop Ty.Ty_bool Ty.Naryop.Logor ts

    let xor t1 t2 = Expr.raw_binop Ty.Ty_bool Ty.Binop.Xor t1 t2

    let implies t1 t2 = Expr.raw_binop Ty.Ty_bool Ty.Binop.Implies t1 t2

    let eq t1 t2 = Expr.raw_relop Ty.Ty_bool Ty.Relop.Eq t1 t2

    let distinct ts = Expr.raw_naryop Ty.Ty_bool Ty.Naryop.Distinct ts

    let ite c t1 t2 = Expr.raw_triop (Expr.return_type t1) Ty.Triop.Ite c t1 t2

    let forall _ _ = unsupported "forall"

    let exists _ _ = unsupported "exists"

    module Types = struct
      let int = Ty.Ty_int

      let real = Ty.Ty_real

      let bool = Ty.Ty_bool

      let string = Ty.Ty_str

      (* [bitv] and [float] must return sorts even though BV/FP ops are
         unsupported: [Mappings.Make] evaluates them eagerly at functor
         instantiation. *)
      let bitv n = Ty.Ty_bitv n

      let array _ _ = unsupported "Types.array"

      let float ebits sbits = Ty.Ty_fp (ebits + sbits)

      let roundingMode = Ty.Ty_roundingMode

      let regexp = Ty.Ty_regexp

      let ty t = Expr.return_type t

      let to_ety ty = ty
    end

    module Interp = struct
      let to_int _ = unsupported "Interp.to_int"

      let to_real _ = unsupported "Interp.to_real"

      let to_bool interp =
        match Expr.view interp with
        | Expr.Val Value.True -> true
        | Expr.Val Value.False -> false
        | _ -> unsupported "Interp.to_bool"

      let to_string _ = unsupported "Interp.to_string"

      let to_bitv _ = unsupported "Interp.to_bitv"

      let to_float _ = unsupported "Interp.to_float"

      let to_array _ = unsupported "Interp.to_array"
    end

    module Int = struct
      let neg _ = unsupported "Int.neg"

      let to_real _ = unsupported "Int.to_real"

      let to_bv _ = unsupported "Int.to_bv"

      let add _ = unsupported "Int.add"

      let sub _ = unsupported "Int.sub"

      let mul _ = unsupported "Int.mul"

      let div _ = unsupported "Int.div"

      let rem _ = unsupported "Int.rem"

      let mod_ _ = unsupported "Int.mod_"

      let pow _ = unsupported "Int.pow"

      let lt _ = unsupported "Int.lt"

      let le _ = unsupported "Int.le"

      let gt _ = unsupported "Int.gt"

      let ge _ = unsupported "Int.ge"
    end

    module Real = struct
      let neg _ = unsupported "Real.neg"

      let to_int _ = unsupported "Real.to_int"

      let add _ = unsupported "Real.add"

      let sub _ = unsupported "Real.sub"

      let mul _ = unsupported "Real.mul"

      let div _ = unsupported "Real.div"

      let pow _ = unsupported "Real.pow"

      let lt _ = unsupported "Real.lt"

      let le _ = unsupported "Real.le"

      let gt _ = unsupported "Real.gt"

      let ge _ = unsupported "Real.ge"
    end

    module String = struct
      let v _ = unsupported "String.v"

      let length _ = unsupported "String.length"

      let to_code _ = unsupported "String.to_code"

      let of_code _ = unsupported "String.of_code"

      let to_int _ = unsupported "String.to_int"

      let of_int _ = unsupported "String.of_int"

      let to_re _ = unsupported "String.to_re"

      let at _ = unsupported "String.at"

      let concat _ = unsupported "String.concat"

      let contains _ = unsupported "String.contains"

      let is_prefix _ = unsupported "String.is_prefix"

      let is_suffix _ ~suffix:_ = unsupported "String.is_suffix"

      let in_re _ = unsupported "String.in_re"

      let lt _ = unsupported "String.lt"

      let le _ = unsupported "String.le"

      let sub _ ~pos:_ ~len:_ = unsupported "String.sub"

      let index_of _ ~sub:_ ~pos:_ = unsupported "String.index_of"

      let last_index_of _ ~sub:_ = unsupported "String.last_index_of"

      let replace _ ~pattern:_ ~with_:_ = unsupported "String.replace"

      let replace_all _ ~pattern:_ ~with_:_ = unsupported "String.replace_all"

      let replace_re _ ~pattern:_ ~with_:_ = unsupported "String.replace_re"

      let replace_re_all _ ~pattern:_ ~with_:_ =
        unsupported "String.replace_re_all"
    end

    module Re = struct
      let allchar _ = unsupported "Re.allchar"

      let all _ = unsupported "Re.all"

      let none _ = unsupported "Re.none"

      let star _ = unsupported "Re.star"

      let plus _ = unsupported "Re.plus"

      let opt _ = unsupported "Re.opt"

      let comp _ = unsupported "Re.comp"

      let range _ = unsupported "Re.range"

      let diff _ = unsupported "Re.diff"

      let inter _ = unsupported "Re.inter"

      let loop ~min:_ ~max:_ _ = unsupported "Re.loop"

      let union _ = unsupported "Re.union"

      let concat _ = unsupported "Re.concat"
    end

    module Bitv = struct
      let v _ = unsupported "Bitv.v"

      let of_z _ = unsupported "Bitv.of_z"

      let neg _ = unsupported "Bitv.neg"

      let lognot _ = unsupported "Bitv.lognot"

      let to_int ~signed:_ = unsupported "Bitv.to_int"

      let add _ = unsupported "Bitv.add"

      let sub _ = unsupported "Bitv.sub"

      let mul _ = unsupported "Bitv.mul"

      let div _ = unsupported "Bitv.div"

      let div_u _ = unsupported "Bitv.div_u"

      let logor _ = unsupported "Bitv.logor"

      let logand _ = unsupported "Bitv.logand"

      let logxor _ = unsupported "Bitv.logxor"

      let shl _ = unsupported "Bitv.shl"

      let ashr _ = unsupported "Bitv.ashr"

      let lshr _ = unsupported "Bitv.lshr"

      let smod _ = unsupported "Bitv.smod"

      let rem _ = unsupported "Bitv.rem"

      let rem_u _ = unsupported "Bitv.rem_u"

      let rotate_left _ = unsupported "Bitv.rotate_left"

      let rotate_right _ = unsupported "Bitv.rotate_right"

      let ext_rotate_left _ = unsupported "Bitv.ext_rotate_left"

      let ext_rotate_right _ = unsupported "Bitv.ext_rotate_right"

      let nego _ = unsupported "Bitv.nego"

      let addo ~signed:_ = unsupported "Bitv.addo"

      let subo ~signed:_ = unsupported "Bitv.subo"

      let mulo ~signed:_ = unsupported "Bitv.mulo"

      let divo _ = unsupported "Bitv.divo"

      let lt _ = unsupported "Bitv.lt"

      let lt_u _ = unsupported "Bitv.lt_u"

      let le _ = unsupported "Bitv.le"

      let le_u _ = unsupported "Bitv.le_u"

      let gt _ = unsupported "Bitv.gt"

      let gt_u _ = unsupported "Bitv.gt_u"

      let ge _ = unsupported "Bitv.ge"

      let ge_u _ = unsupported "Bitv.ge_u"

      let concat _ = unsupported "Bitv.concat"

      let extract _ ~high:_ ~low:_ = unsupported "Bitv.extract"

      let zero_extend _ = unsupported "Bitv.zero_extend"

      let sign_extend _ = unsupported "Bitv.sign_extend"
    end

    module Float = struct
      module Rounding_mode = struct
        let mk name = Expr.symbol (Symbol.make_const Ty.Ty_roundingMode name)

        let rne = mk "roundNearestTiesToEven"

        let rna = mk "roundNearestTiesToAway"

        let rtp = mk "roundTowardPositive"

        let rtn = mk "roundTowardNegative"

        let rtz = mk "roundTowardZero"
      end

      let v _ = unsupported "Float.v"

      let neg _ = unsupported "Float.neg"

      let abs _ = unsupported "Float.abs"

      let sqrt ~rm:_ = unsupported "Float.sqrt"

      let is_normal _ = unsupported "Float.is_normal"

      let is_subnormal _ = unsupported "Float.is_subnormal"

      let is_negative _ = unsupported "Float.is_negative"

      let is_positive _ = unsupported "Float.is_positive"

      let is_infinite _ = unsupported "Float.is_infinite"

      let is_nan _ = unsupported "Float.is_nan"

      let is_zero _ = unsupported "Float.is_zero"

      let round_to_integral ~rm:_ = unsupported "Float.round_to_integral"

      let add ~rm:_ = unsupported "Float.add"

      let sub ~rm:_ = unsupported "Float.sub"

      let mul ~rm:_ = unsupported "Float.mul"

      let div ~rm:_ = unsupported "Float.div"

      let min _ = unsupported "Float.min"

      let max _ = unsupported "Float.max"

      let rem _ = unsupported "Float.rem"

      let fma ~rm:_ = unsupported "Float.fma"

      let eq _ = unsupported "Float.eq"

      let lt _ = unsupported "Float.lt"

      let le _ = unsupported "Float.le"

      let gt _ = unsupported "Float.gt"

      let ge _ = unsupported "Float.ge"

      let to_fp _ _ ~rm:_ = unsupported "Float.to_fp"

      let sbv_to_fp _ _ ~rm:_ = unsupported "Float.sbv_to_fp"

      let ubv_to_fp _ _ ~rm:_ = unsupported "Float.ubv_to_fp"

      let to_ubv _ ~rm:_ = unsupported "Float.to_ubv"

      let to_sbv _ ~rm:_ = unsupported "Float.to_sbv"

      let of_ieee_bv _ = unsupported "Float.of_ieee_bv"

      let to_ieee_bv = None
    end

    module Func = struct
      let make name args ret = (name, args, ret)

      let apply _ _ = unsupported "Func.apply"
    end

    module Arrays = struct
      let select _ _ = unsupported "Arrays.select"

      let store _ _ _ = unsupported "Arrays.store"

      let const = None
    end

    module Adt = struct
      module Cons = struct
        type t = string * (string * Ty.t option) list

        let make name ~fields = (name, fields)
      end

      type t = Cons.t list

      let make _ cons = cons

      let ty _ = unsupported "Adt.ty"

      let constructor _ = unsupported "Adt.constructor"

      let selector _ = unsupported "Adt.selector"

      let tester _ = unsupported "Adt.tester"
    end

    module Model = struct
      let get_symbols model = List.map fst (Symbol.Map.bindings model)

      let rec eval_bool model e =
        let combine2 f a b =
          match (eval_bool model a, eval_bool model b) with
          | Some x, Some y -> Some (f x y)
          | _ -> None
        in
        match Expr.view e with
        | Expr.Val Value.True -> Some true
        | Expr.Val Value.False -> Some false
        | Expr.Symbol sym -> Symbol.Map.find_opt sym model
        | Expr.Unop (_, Ty.Unop.Not, e1) -> Option.map not (eval_bool model e1)
        | Expr.Binop (_, Ty.Binop.And, a, b) -> combine2 (fun x y -> x && y) a b
        | Expr.Binop (_, Ty.Binop.Or, a, b) -> combine2 (fun x y -> x || y) a b
        | Expr.Binop (_, Ty.Binop.Xor, a, b) ->
          combine2 (fun x y -> not (Bool.equal x y)) a b
        | Expr.Binop (_, Ty.Binop.Implies, a, b) ->
          combine2 (fun x y -> (not x) || y) a b
        | Expr.Relop (_, Ty.Relop.Eq, a, b) -> combine2 Bool.equal a b
        | Expr.Relop (_, Ty.Relop.Ne, a, b) ->
          combine2 (fun x y -> not (Bool.equal x y)) a b
        | Expr.Naryop (_, Ty.Naryop.Logand, es) ->
          List.fold_left
            (fun acc e ->
              match (acc, eval_bool model e) with
              | Some x, Some y -> Some (x && y)
              | _ -> None )
            (Some true) es
        | Expr.Naryop (_, Ty.Naryop.Logor, es) ->
          List.fold_left
            (fun acc e ->
              match (acc, eval_bool model e) with
              | Some x, Some y -> Some (x || y)
              | _ -> None )
            (Some false) es
        | Expr.Naryop (_, Ty.Naryop.Distinct, es) ->
          let rec pairwise = function
            | [] | [ _ ] -> Some true
            | a :: (b :: _ as tl) -> (
              match (eval_bool model a, eval_bool model b) with
              | Some x, Some y when not (Bool.equal x y) -> pairwise tl
              | Some _, Some _ -> Some false
              | _ -> None )
          in
          pairwise es
        | Expr.Triop (_, Ty.Triop.Ite, c, a, b) -> (
          match eval_bool model c with
          | Some true -> eval_bool model a
          | Some false -> eval_bool model b
          | None -> None )
        | _ -> None

      let eval ?ctx:_ ?completion model term =
        match eval_bool model term with
        | Some true -> Some (Expr.value Value.True)
        | Some false -> Some (Expr.value Value.False)
        | None -> (
          match completion with
          | Some true -> Some (Expr.value Value.False)
          | _ -> None )
    end

    (* A Bool-only backend: terms are [Expr.t]s, encoded to CNF by Tseitin
       translation at [Solver.add] time. MiniSat has no push/pop or clone,
       so both are implemented by replaying the logged clauses. *)
    module Solver = struct
      exception Encode_unsat

      let live_solvers : solver list ref = ref []

      let fresh_lit s =
        let lit = Minisat.Lit.make s.next_var in
        s.next_var <- s.next_var + 1;
        Minisat.ensure_lit_exists s.msat lit;
        lit

      let raw_add_clause s clause =
        match Minisat.add_clause_l s.msat clause with
        | () -> ()
        | exception Minisat.Unsat ->
          s.unsat <- true;
          raise Encode_unsat

      let add_clause s clause =
        s.clauses_rev <- clause :: s.clauses_rev;
        raw_add_clause s clause

      let replay s =
        s.msat <- Minisat.create ();
        s.unsat <- false;
        List.iter
          (fun clause ->
            match Minisat.add_clause_l s.msat clause with
            | () -> ()
            | exception Minisat.Unsat -> s.unsat <- true )
          (List.rev s.clauses_rev)

      let reset_fields s =
        s.msat <- Minisat.create ();
        s.clauses_rev <- [];
        s.sym_vars <- Symbol.Map.empty;
        s.unsat <- false;
        s.interrupted <- false;
        s.last_result <- None;
        s.model_assign <- Symbol.Map.empty;
        s.true_lit <- Minisat.Lit.make 1;
        s.false_lit <- Minisat.Lit.make 2;
        s.next_var <- 3;
        Minisat.ensure_lit_exists s.msat s.true_lit;
        Minisat.ensure_lit_exists s.msat s.false_lit;
        try
          add_clause s [ s.true_lit ];
          add_clause s [ Minisat.Lit.neg s.false_lit ]
        with Encode_unsat -> ()

      let new_solver () =
        let s =
          { msat = Minisat.create ()
          ; next_var = 1
          ; true_lit = Minisat.Lit.make 1
          ; false_lit = Minisat.Lit.make 2
          ; clauses_rev = []
          ; sym_vars = Symbol.Map.empty
          ; stack = []
          ; unsat = false
          ; interrupted = false
          ; last_result = None
          ; model_assign = Symbol.Map.empty
          }
        in
        reset_fields s;
        live_solvers := s :: !live_solvers;
        s

      let neg = Minisat.Lit.neg

      let mk_and s lits =
        let g = fresh_lit s in
        List.iter (fun a -> add_clause s [ neg g; a ]) lits;
        add_clause s (g :: List.map neg lits);
        g

      let mk_or s lits =
        let g = fresh_lit s in
        add_clause s (neg g :: lits);
        List.iter (fun a -> add_clause s [ g; neg a ]) lits;
        g

      let mk_xor s a b =
        let g = fresh_lit s in
        add_clause s [ neg g; a; b ];
        add_clause s [ neg g; neg a; neg b ];
        add_clause s [ g; neg a; b ];
        add_clause s [ g; a; neg b ];
        g

      let mk_eq s a b =
        let g = fresh_lit s in
        add_clause s [ neg g; neg a; b ];
        add_clause s [ neg g; a; neg b ];
        add_clause s [ g; neg a; neg b ];
        add_clause s [ g; a; b ];
        g

      let mk_ite s c a b =
        let g = fresh_lit s in
        add_clause s [ neg g; neg c; a ];
        add_clause s [ neg g; c; b ];
        add_clause s [ g; neg c; neg a ];
        add_clause s [ g; c; neg b ];
        g

      let rec encode s e =
        match Expr.view e with
        | Expr.Val Value.True -> s.true_lit
        | Expr.Val Value.False -> s.false_lit
        | Expr.Val _ -> unsupported "value"
        | Expr.Symbol sym -> (
          if not (Ty.equal (Symbol.type_of sym) Ty.Ty_bool) then
            unsupported "non-Bool symbol";
          match Symbol.Map.find_opt sym s.sym_vars with
          | Some lit -> lit
          | None ->
            let lit = fresh_lit s in
            s.sym_vars <- Symbol.Map.add sym lit s.sym_vars;
            lit )
        | Expr.Unop (_, Ty.Unop.Not, e1) -> mk_and s [ neg (encode s e1) ]
        | Expr.Binop (_, Ty.Binop.And, a, b) ->
          mk_and s [ encode s a; encode s b ]
        | Expr.Binop (_, Ty.Binop.Or, a, b) ->
          mk_or s [ encode s a; encode s b ]
        | Expr.Binop (_, Ty.Binop.Xor, a, b) ->
          mk_xor s (encode s a) (encode s b)
        | Expr.Binop (_, Ty.Binop.Implies, a, b) ->
          mk_or s [ neg (encode s a); encode s b ]
        | Expr.Naryop (_, Ty.Naryop.Logand, es) ->
          mk_and s (List.map (encode s) es)
        | Expr.Naryop (_, Ty.Naryop.Logor, es) ->
          mk_or s (List.map (encode s) es)
        | Expr.Naryop (_, Ty.Naryop.Distinct, es) ->
          let lits = List.map (encode s) es in
          let rec pairwise = function
            | [] | [ _ ] -> []
            | a :: (b :: _ as tl) -> mk_xor s a b :: pairwise tl
          in
          mk_and s (pairwise lits)
        | Expr.Relop (_, Ty.Relop.Eq, a, b)
          when Ty.equal (Expr.return_type a) Ty.Ty_bool
               && Ty.equal (Expr.return_type b) Ty.Ty_bool ->
          mk_eq s (encode s a) (encode s b)
        | Expr.Relop (_, Ty.Relop.Ne, a, b)
          when Ty.equal (Expr.return_type a) Ty.Ty_bool
               && Ty.equal (Expr.return_type b) Ty.Ty_bool ->
          mk_xor s (encode s a) (encode s b)
        | Expr.Triop (_, Ty.Triop.Ite, c, a, b)
          when Ty.equal (Expr.return_type a) Ty.Ty_bool
               && Ty.equal (Expr.return_type b) Ty.Ty_bool ->
          mk_ite s (encode s c) (encode s a) (encode s b)
        | Expr.Binop (_, op, _, _) ->
          unsupported (Fmt.str "Binop.%a" Ty.Binop.pp op)
        | Expr.Unop (_, op, _) -> unsupported (Fmt.str "Unop.%a" Ty.Unop.pp op)
        | Expr.Relop (_, op, _, _) ->
          unsupported (Fmt.str "Relop.%a" Ty.Relop.pp op)
        | Expr.Naryop (_, op, _) ->
          unsupported (Fmt.str "Naryop.%a" Ty.Naryop.pp op)
        | Expr.Triop (_, op, _, _, _) ->
          unsupported (Fmt.str "Triop.%a" Ty.Triop.pp op)
        | Expr.Cvtop (_, op, _) ->
          unsupported (Fmt.str "Cvtop.%a" Ty.Cvtop.pp op)
        | Expr.App _ -> unsupported "Func.apply"
        | Expr.Ptr _ -> unsupported "Ptr"
        | Expr.List _ -> unsupported "List"
        | Expr.Extract _ -> unsupported "Extract"
        | Expr.Concat _ -> unsupported "Concat"
        | Expr.Binder (b, _, _) ->
          unsupported
            ( match b with
            | Binder.Forall -> "forall"
            | Binder.Exists -> "exists"
            | Binder.Let_in -> "let" )

      let compute_assign s =
        Symbol.Map.fold
          (fun sym lit acc ->
            let v =
              match Minisat.value s.msat lit with
              | Minisat.V_true -> true
              | _ -> false
            in
            Symbol.Map.add sym v acc )
          s.sym_vars Symbol.Map.empty

      let make ?params:_ ?logic:_ () = new_solver ()

      let clone s =
        let c = new_solver () in
        c.clauses_rev <- s.clauses_rev;
        c.next_var <- s.next_var;
        c.sym_vars <- s.sym_vars;
        c.stack <- s.stack;
        replay c;
        c.last_result <- s.last_result;
        c.model_assign <- s.model_assign;
        c

      let push s =
        let snap =
          { snap_clauses_rev = s.clauses_rev
          ; snap_next_var = s.next_var
          ; snap_sym_vars = s.sym_vars
          }
        in
        s.stack <- snap :: s.stack;
        s.last_result <- None

      let pop s n =
        for _ = 1 to n do
          match s.stack with
          | [] -> invalid_state "pop on empty solver stack"
          | snap :: tl ->
            s.stack <- tl;
            s.clauses_rev <- snap.snap_clauses_rev;
            s.next_var <- snap.snap_next_var;
            s.sym_vars <- snap.snap_sym_vars;
            replay s;
            s.last_result <- None;
            s.model_assign <- Symbol.Map.empty
        done

      let reset s =
        s.stack <- [];
        reset_fields s

      let add ?ctx:_ s terms =
        s.last_result <- None;
        try
          List.iter
            (fun e ->
              let lit = encode s e in
              add_clause s [ lit ] )
            terms
        with Encode_unsat -> ()

      let check ?ctx:_ s ~assumptions =
        s.interrupted <- false;
        Internals.was_interrupted := false;
        if s.unsat then `Unsat
        else
          try
            let lits = List.map (encode s) assumptions in
            Minisat.solve ~assumptions:(Array.of_list lits) s.msat;
            s.last_result <- Some `Sat;
            s.model_assign <- compute_assign s;
            `Sat
          with
          | Encode_unsat ->
            s.last_result <- Some `Unsat;
            `Unsat
          | Minisat.Unsat ->
            if s.interrupted then (
              s.interrupted <- false;
              Minisat.clear_interrupt s.msat;
              s.last_result <- Some `Unknown;
              `Unknown )
            else (
              s.last_result <- Some `Unsat;
              `Unsat )

      let model s =
        match s.last_result with Some `Sat -> Some s.model_assign | _ -> None

      let add_simplifier s = s

      let interrupt () =
        Internals.was_interrupted := true;
        List.iter
          (fun s ->
            s.interrupted <- true;
            Minisat.interrupt s.msat )
          !live_solvers

      let get_statistics _ = Statistics.Map.empty

      let pp_statistics _fmt _solver = ()
    end

    module Optimizer = struct
      let make _ = unsupported "Optimizer.make"

      let push _ = unsupported "Optimizer.push"

      let pop _ = unsupported "Optimizer.pop"

      let add _ = unsupported "Optimizer.add"

      let check _ = unsupported "Optimizer.check"

      let model _ = unsupported "Optimizer.model"

      let maximize _ _ = unsupported "Optimizer.maximize"

      let minimize _ _ = unsupported "Optimizer.minimize"

      let interrupt _ = unsupported "Optimizer.interrupt"

      let get_statistics _ = unsupported "Optimizer.get_statistics"

      let pp_statistics _ = unsupported "Optimizer.pp_statistics"
    end

    module Smtlib = struct
      let pp ?name:_ ?logic:_ ?status:_ _fmt _ = unsupported "Smtlib.pp"
    end
  end

  let is_available = true

  include Make ()
end

include Mappings.Make (M)
