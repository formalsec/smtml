(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(* Backend for Yices 2, built on the OCaml bindings from
   https://github.com/SRI-CSL/yices2_ocaml_bindings (findlib library [yices2]). *)

include Mappings_intf

module M = struct
  module Y = Yices2.High.Make (Yices2.High.ExceptionsErrorHandling)
  module HT = Yices2.High.Types

  let () = Y.Global.init ()

  let unsupported name =
    Fmt.failwith "Yices2_mappings: %s is not supported by Yices 2" name

  module Make () = struct
    module Internals = struct
      let name = "yices2"

      let caches_consts = false

      let is_available = true

      let was_interrupted = ref false
    end

    type ty = Y.Type.t

    type term = Y.Term.t

    type interp = Y.Model.t * HT.yval_ref

    type model = Y.Model.t

    type solver =
      { ctx : Y.Context.t
      ; mutable model : Y.Model.t option
      ; (* Yices refuses to [push] a context whose current status is UNSAT.
           We keep track of pushes that could not be performed so that the
           matching pops are also skipped. Assertions made in those virtual
           levels are ignored: the context is already unsatisfiable. *)
        mutable deferred_pushes : int
      }

    type handle = unit

    type optimizer = unit

    type func_decl = Y.Term.t

    let true_ = Y.Term.true0 ()

    let false_ = Y.Term.false0 ()

    let int i = Y.Term.Arith.mpz i

    let real r = Y.Term.Arith.parse_float (Float.to_string r)

    (* Yices terms are identified by their internal id, so the [name] argument
       is only informative. We do not attach it to the Yices term name table:
       names are global to the process, while several [Fresh.Make] instances may
       reuse the same smtml symbol names. *)
    let const _name ty = Y.Term.new_uninterpreted ty

    let var _name ty = Y.Term.new_variable ty

    let not_ = Y.Term.not1

    let and_ = Y.Term.and2

    let or_ = Y.Term.or2

    let logand = function [] -> true_ | ts -> Y.Term.andN ts

    let logor = function [] -> false_ | ts -> Y.Term.orN ts

    let xor = Y.Term.xor2

    let implies = Y.Term.implies

    let eq = Y.Term.eq

    let distinct = Y.Term.distinct

    let ite = Y.Term.ite

    let forall = Y.Term.forall

    let exists = Y.Term.exists

    (* Extracts an OCaml integer from an arithmetic constant term, if [t] is
       indeed an integer constant. Used to implement [pow], since Yices only
       supports constant exponents. *)
    let as_int_const t =
      match try Some (Y.Term.rational_const_value t) with _ -> None with
      | Some q when Z.equal (Q.den q) Z.one ->
        let z = Q.num q in
        if Z.fits_int z then Some (Z.to_int z) else None
      | Some _ | None -> None

    let arith_pow t1 t2 =
      match as_int_const t2 with
      | Some n when n >= 0 -> Y.Term.Arith.power t1 n
      | Some _ | None -> unsupported __FUNCTION__

    module Types = struct
      let int = Y.Type.int ()

      let real = Y.Type.real ()

      let bool = Y.Type.bool ()

      (* Yices 2 has no string, floating-point, regular-expression, or
         rounding-mode theories. We still need to provide types for them so that
         the generic encoding layer can be initialised (it eagerly builds a few
         uninterpreted function declarations). Any actual operation on these
         theories fails in the corresponding module below. *)
      let string = Y.Type.new_uninterpreted ()

      let bitv n = Y.Type.bv n

      let array idx elem = Y.Type.func [ idx ] elem

      let float_types : (int * int, ty) Hashtbl.t = Hashtbl.create 4

      let float e s =
        match Hashtbl.find_opt float_types (e, s) with
        | Some ty -> ty
        | None ->
          let ty = Y.Type.new_uninterpreted () in
          Hashtbl.add float_types (e, s) ty;
          ty

      let roundingMode = Y.Type.new_uninterpreted ()

      let regexp = Y.Type.new_uninterpreted ()

      let ty t = Y.Term.type_of_term t

      let rec to_ety t =
        match Y.Type.reveal t with
        | HT.Bool -> Ty.Ty_bool
        | HT.Int -> Ty.Ty_int
        | HT.Real -> Ty.Ty_real
        | HT.BV n -> Ty.Ty_bitv n
        | HT.Fun { dom = [ idx ]; codom } ->
          Ty.Ty_array (to_ety idx, to_ety codom)
        | HT.Scalar _ | HT.Uninterpreted _ | HT.Tuple _ | HT.Fun _ ->
          unsupported __FUNCTION__
    end

    module Interp = struct
      let bits_to_z bits =
        let _, z =
          List.fold_left
            (fun (i, acc) b ->
              (i + 1, if b then Z.logor acc (Z.shift_left Z.one i) else acc) )
            (0, Z.zero) bits
        in
        z

      let to_int (model, v) = Y.Model.val_get_mpz model v

      let to_real (model, v) = Q.to_float (Y.Model.val_get_mpq model v)

      let to_bool (model, v) = Y.Model.val_get_bool model v

      let to_string _ = unsupported __FUNCTION__

      let to_bitv (model, v) _n = bits_to_z (Y.Model.val_get_bv model v)

      let to_float _ _ _ = unsupported __FUNCTION__

      (* Yices represents arrays as functions with a default value. *)
      let to_array (model, v) =
        try
          let default, mappings = Y.Model.val_expand_function model v in
          let entries =
            List.filter_map
              (fun mapping ->
                match Y.Model.val_expand_mapping model mapping with
                | { HT.args = [ index ]; value } ->
                  Some ((model, index), (model, value))
                | { HT.args = _; value = _ } -> None )
              mappings
          in
          Some ((model, default), entries)
        with _ -> None
    end

    module Int = struct
      let zero = Y.Term.Arith.mpz Z.zero

      let neg = Y.Term.Arith.neg

      (* Yices does not distinguish between integer and real sorts: integers are
         a subtype of reals. *)
      let to_real t = t

      let to_bv _ _ = unsupported __FUNCTION__

      let add = Y.Term.Arith.add

      let sub = Y.Term.Arith.sub

      let mul = Y.Term.Arith.mul

      let div = Y.Term.Arith.idiv

      (* SMT-LIB [rem] has the sign of the dividend, while Yices' [imod]
         (Euclidean) is always non-negative. *)
      let rem t1 t2 =
        Y.Term.ite (Y.Term.Arith.geq t1 zero) (Y.Term.Arith.imod t1 t2)
          (Y.Term.Arith.neg (Y.Term.Arith.imod (Y.Term.Arith.neg t1) t2))

      let mod_ = Y.Term.Arith.imod

      let pow = arith_pow

      let lt = Y.Term.Arith.lt

      let le = Y.Term.Arith.leq

      let gt = Y.Term.Arith.gt

      let ge = Y.Term.Arith.geq
    end

    module Real = struct
      let neg = Y.Term.Arith.neg

      (* SMT-LIB's [to_int] is the floor operation. *)
      let to_int = Y.Term.Arith.floor

      let add = Y.Term.Arith.add

      let sub = Y.Term.Arith.sub

      let mul = Y.Term.Arith.mul

      let div = Y.Term.Arith.division

      let pow = arith_pow

      let lt = Y.Term.Arith.lt

      let le = Y.Term.Arith.leq

      let gt = Y.Term.Arith.gt

      let ge = Y.Term.Arith.geq
    end

    module String = struct
      let v _ = unsupported __FUNCTION__

      let length _ = unsupported __FUNCTION__

      let to_code _ = unsupported __FUNCTION__

      let of_code _ = unsupported __FUNCTION__

      let to_int _ = unsupported __FUNCTION__

      let of_int _ = unsupported __FUNCTION__

      let to_re _ = unsupported __FUNCTION__

      let at _ ~pos:_ = unsupported __FUNCTION__

      let concat _ = unsupported __FUNCTION__

      let contains _ ~sub:_ = unsupported __FUNCTION__

      let is_prefix _ ~prefix:_ = unsupported __FUNCTION__

      let is_suffix _ ~suffix:_ = unsupported __FUNCTION__

      let in_re _ _ = unsupported __FUNCTION__

      let lt _ _ = unsupported __FUNCTION__

      let le _ _ = unsupported __FUNCTION__

      let sub _ ~pos:_ ~len:_ = unsupported __FUNCTION__

      let index_of _ ~sub:_ ~pos:_ = unsupported __FUNCTION__

      let last_index_of _ ~sub:_ = unsupported __FUNCTION__

      let replace _ ~pattern:_ ~with_:_ = unsupported __FUNCTION__

      let replace_all _ ~pattern:_ ~with_:_ = unsupported __FUNCTION__

      let replace_re _ ~pattern:_ ~with_:_ = unsupported __FUNCTION__

      let replace_re_all _ ~pattern:_ ~with_:_ = unsupported __FUNCTION__
    end

    module Re = struct
      let all () = unsupported __FUNCTION__

      let allchar () = unsupported __FUNCTION__

      let none () = unsupported __FUNCTION__

      let star _ = unsupported __FUNCTION__

      let plus _ = unsupported __FUNCTION__

      let opt _ = unsupported __FUNCTION__

      let comp _ = unsupported __FUNCTION__

      let range _ _ = unsupported __FUNCTION__

      let diff _ _ = unsupported __FUNCTION__

      let inter _ _ = unsupported __FUNCTION__

      let loop ~min:_ ~max:_ _ = unsupported __FUNCTION__

      let union _ = unsupported __FUNCTION__

      let concat _ = unsupported __FUNCTION__
    end

    module Bitv = struct
      let v s bitwidth = Y.Term.BV.bvconst_mpz ~width:bitwidth (Z.of_string s)

      let of_z v bitwidth = Y.Term.BV.bvconst_mpz ~width:bitwidth v

      let neg = Y.Term.BV.bvneg

      let lognot = Y.Term.BV.bvnot

      let to_int ~signed:_ _ = unsupported __FUNCTION__

      let add = Y.Term.BV.bvadd

      let sub = Y.Term.BV.bvsub

      let mul = Y.Term.BV.bvmul

      let div = Y.Term.BV.bvsdiv

      let div_u = Y.Term.BV.bvdiv

      let logor t1 t2 = Y.Term.BV.bvor [ t1; t2 ]

      let logand t1 t2 = Y.Term.BV.bvand [ t1; t2 ]

      let logxor t1 t2 = Y.Term.BV.bvxor [ t1; t2 ]

      let shl = Y.Term.BV.bvshl

      let ashr = Y.Term.BV.bvashr

      let lshr = Y.Term.BV.bvlshr

      let smod = Y.Term.BV.bvsmod

      let rem = Y.Term.BV.bvsrem

      let rem_u = Y.Term.BV.bvrem

      let rotate_left n t = Y.Term.BV.rotate_left t n

      let rotate_right n t = Y.Term.BV.rotate_right t n

      let ext_rotate_left _ _ = unsupported __FUNCTION__

      let ext_rotate_right _ _ = unsupported __FUNCTION__

      let nego _ = unsupported __FUNCTION__

      let addo ~signed:_ _ _ = unsupported __FUNCTION__

      let subo ~signed:_ _ _ = unsupported __FUNCTION__

      let mulo ~signed:_ _ _ = unsupported __FUNCTION__

      let divo _ _ = unsupported __FUNCTION__

      let lt = Y.Term.BV.bvslt

      let lt_u = Y.Term.BV.bvlt

      let le = Y.Term.BV.bvsle

      let le_u = Y.Term.BV.bvle

      let gt = Y.Term.BV.bvsgt

      let gt_u = Y.Term.BV.bvgt

      let ge = Y.Term.BV.bvsge

      let ge_u = Y.Term.BV.bvge

      let concat = Y.Term.BV.bvconcat2

      let extract t ~high ~low = Y.Term.BV.bvextract t low high

      let zero_extend n t = Y.Term.BV.zero_extend t n

      let sign_extend n t = Y.Term.BV.sign_extend t n
    end

    module Float = struct
      module Rounding_mode = struct
        (* Dummy constants of the placeholder rounding-mode type. Every actual
           floating-point operation below fails, so these are never used in a
           meaningful formula. *)
        let rne = Y.Term.new_uninterpreted Types.roundingMode

        let rna = Y.Term.new_uninterpreted Types.roundingMode

        let rtp = Y.Term.new_uninterpreted Types.roundingMode

        let rtn = Y.Term.new_uninterpreted Types.roundingMode

        let rtz = Y.Term.new_uninterpreted Types.roundingMode
      end

      let v _ _ _ = unsupported __FUNCTION__

      let neg _ = unsupported __FUNCTION__

      let abs _ = unsupported __FUNCTION__

      let sqrt ~rm:_ _ = unsupported __FUNCTION__

      let is_normal _ = unsupported __FUNCTION__

      let is_subnormal _ = unsupported __FUNCTION__

      let is_negative _ = unsupported __FUNCTION__

      let is_positive _ = unsupported __FUNCTION__

      let is_infinite _ = unsupported __FUNCTION__

      let is_nan _ = unsupported __FUNCTION__

      let is_zero _ = unsupported __FUNCTION__

      let round_to_integral ~rm:_ _ = unsupported __FUNCTION__

      let add ~rm:_ _ _ = unsupported __FUNCTION__

      let sub ~rm:_ _ _ = unsupported __FUNCTION__

      let mul ~rm:_ _ _ = unsupported __FUNCTION__

      let div ~rm:_ _ _ = unsupported __FUNCTION__

      let min _ _ = unsupported __FUNCTION__

      let max _ _ = unsupported __FUNCTION__

      let rem _ _ = unsupported __FUNCTION__

      let fma ~rm:_ _ _ _ = unsupported __FUNCTION__

      let eq _ _ = unsupported __FUNCTION__

      let lt _ _ = unsupported __FUNCTION__

      let le _ _ = unsupported __FUNCTION__

      let gt _ _ = unsupported __FUNCTION__

      let ge _ _ = unsupported __FUNCTION__

      let to_fp _ _ ~rm:_ _ = unsupported __FUNCTION__

      let sbv_to_fp _ _ ~rm:_ _ = unsupported __FUNCTION__

      let ubv_to_fp _ _ ~rm:_ _ = unsupported __FUNCTION__

      let to_ubv _ ~rm:_ _ = unsupported __FUNCTION__

      let to_sbv _ ~rm:_ _ = unsupported __FUNCTION__

      let of_ieee_bv _ _ _ = unsupported __FUNCTION__

      let to_ieee_bv = None
    end

    module Func = struct
      let make _name args ret = Y.Term.new_uninterpreted (Y.Type.func args ret)

      let apply f args = Y.Term.application f args
    end

    module Arrays = struct
      let select a i = Y.Term.application a [ i ]

      let store a i v = Y.Term.update a [ i ] v

      (* Yices represents a constant array as a lambda ignoring its index. *)
      let const =
        Some (fun idx_ty v -> Y.Term.lambda [ Y.Term.new_variable idx_ty ] v)
    end

    module Adt = struct
      module Cons = struct
        type t = [ `Adt_constructor ]

        let make _ ~fields:_ = unsupported __FUNCTION__
      end

      type t = [ `Adt ]

      let make _ _ = unsupported __FUNCTION__

      let ty _ = unsupported __FUNCTION__

      let constructor _ _ = unsupported __FUNCTION__

      let selector _ _ = unsupported __FUNCTION__

      let tester _ _ = unsupported __FUNCTION__
    end

    module Model = struct
      let get_symbols _ = unsupported __FUNCTION__

      let eval ?ctx:_ ?completion:_ model term =
        let value t = try Some (Y.Model.get_value model t) with _ -> None in
        match value term with
        | Some v -> Some (model, v)
        | None -> (
          let as_term =
            try Some (Y.Model.get_value_as_term model term) with _ -> None
          in
          match as_term with
          | Some t -> Option.map (fun v -> (model, v)) (value t)
          | None -> None )
    end

    module Solver = struct
      let set_param (type a) (param : a Params.param) (_v : a) : unit =
        match param with
        | Timeout -> ()
        | Model -> ()
        | Unsat_core -> ()
        | Ematching -> ()
        | Parallel -> ()
        | Num_threads -> ()
        | Debug -> ()
        | Random_seed -> ()

      let set_params (params : Params.t) =
        List.iter
          (fun (Params.P (p, v)) -> set_param p v)
          (Params.to_list params)

      let make_context ?logic () =
        match logic with
        | None | Some Logic.ALL -> Y.Context.malloc ()
        | Some logic -> (
          let logic = Fmt.str "%a" Logic.pp logic in
          try
            let config = Y.Config.malloc () in
            Y.Config.default ~logic config;
            Y.Context.malloc ~config ()
          with _ ->
            (* Yices does not support every SMT-LIB logic (e.g. QF_FP and
               QF_S); fall back to its default configuration. *)
            Y.Context.malloc () )

      let make ?params ?logic () =
        Option.iter set_params params;
        { ctx = make_context ?logic (); model = None; deferred_pushes = 0 }

      let clone _ = unsupported __FUNCTION__

      let push s =
        s.model <- None;
        match Y.Context.status s.ctx with
        | `STATUS_UNSAT -> (
          try Y.Context.push s.ctx
          with _ -> s.deferred_pushes <- s.deferred_pushes + 1 )
        | `STATUS_ERROR | `STATUS_IDLE | `STATUS_INTERRUPTED | `STATUS_SEARCHING
        | `STATUS_UNKNOWN | `STATUS_SAT ->
          Y.Context.push s.ctx

      let pop s n =
        s.model <- None;
        let rec pop n =
          if n <= 0 then ()
          else if s.deferred_pushes > 0 then begin
            s.deferred_pushes <- s.deferred_pushes - 1;
            pop (n - 1)
          end
          else begin
            Y.Context.pop s.ctx;
            pop (n - 1)
          end
        in
        pop n

      let reset s =
        s.model <- None;
        s.deferred_pushes <- 0;
        Y.Context.reset s.ctx

      let add ?ctx:_ s ts =
        s.model <- None;
        if ts <> [] && s.deferred_pushes = 0 then
          Y.Context.assert_formulas s.ctx ts

      (* Always use [check_with_assumptions], even with an empty list of
         assumptions: it clears the assumptions of the previous check, whereas
         [Context.check] would return the (possibly assumption-dependent)
         cached status. *)
      let check ?ctx:_ s ~assumptions =
        let status = Y.Context.check_with_assumptions s.ctx assumptions in
        match status with
        | `STATUS_SAT ->
          s.model <- Some (Y.Context.get_model s.ctx);
          `Sat
        | `STATUS_UNSAT ->
          s.model <- None;
          `Unsat
        | `STATUS_INTERRUPTED ->
          Internals.was_interrupted := true;
          s.model <- None;
          `Unknown
        | `STATUS_ERROR | `STATUS_IDLE | `STATUS_SEARCHING | `STATUS_UNKNOWN ->
          s.model <- None;
          `Unknown

      let model s = s.model

      let add_simplifier s = s

      let interrupt () = Internals.was_interrupted := true

      let get_statistics _ = Statistics.Map.empty

      let pp_statistics _ _ = ()
    end

    module Optimizer = struct
      let make () = unsupported __FUNCTION__

      let push _ = unsupported __FUNCTION__

      let pop _ = unsupported __FUNCTION__

      let add _ _ = unsupported __FUNCTION__

      let check _ = unsupported __FUNCTION__

      let model _ = unsupported __FUNCTION__

      let maximize _ _ = unsupported __FUNCTION__

      let minimize _ _ = unsupported __FUNCTION__

      let interrupt () = unsupported __FUNCTION__

      let get_statistics _ = unsupported __FUNCTION__

      let pp_statistics _ _ = unsupported __FUNCTION__
    end

    module Smtlib = struct
      let pp ?name:_ ?logic:_ ?status:_ _fmt _ = unsupported __FUNCTION__
    end
  end

  include Make ()

  let is_available = Internals.is_available
end

include Mappings.Make (M)
