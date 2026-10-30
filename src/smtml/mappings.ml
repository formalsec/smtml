(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

include Mappings_intf

module Make (M_with_make : M_with_make) : S_with_fresh = struct
  module Mappings : M_with_make = M_with_make

  module Make_ (M : M) : S = struct
    open Ty
    module Smap = Symbol.Map

    module Emap = Map.Make (struct
      type t = Expr.t

      let compare = Expr.compare
    end)

    (* Number of encoding memo entries kept per context. Bounds the memory used
       by the cache for long-running solvers; once exceeded, new expressions are
       still encoded, but no longer memoized.

       Can be overridden with [SMTML_MAX_MEMO_ENTRIES]; setting it to [0]
       disables encoding memoization entirely (used by the micro-benchmarks to
       measure its effect). *)
    let default_max_memo_entries = 1_000_000

    let max_memo_entries =
      match Bos.OS.Env.var "SMTML_MAX_MEMO_ENTRIES" with
      | None -> default_max_memo_entries
      | Some s -> (
        match int_of_string_opt s with
        | Some n when n >= 0 -> n
        | Some _ | None -> default_max_memo_entries )

    let unsupported ?(solver = M.Internals.name) feature =
      raise
        (Solver_error.E
           (Solver_error.make (Solver_error.Unsupported { solver; feature })) )

    let invalid_state msg =
      raise (Solver_error.E (Solver_error.make (Solver_error.Invalid_state msg)))

    type symbol_ctx =
      { syms : (M.term, M.func_decl) decl Smap.t
      ; memo : M.term Emap.t
      ; memo_size : int
      }

    let empty_ctx = { syms = Smap.empty; memo = Emap.empty; memo_size = 0 }

    let with_syms (ctx : symbol_ctx) syms = { ctx with syms }

    let add_memo (ctx : symbol_ctx) e term =
      if ctx.memo_size >= max_memo_entries then ctx
      else
        { ctx with
          memo = Emap.add e term ctx.memo
        ; memo_size = ctx.memo_size + 1
        }

    module Encoder = struct
      let i8 = M.Types.bitv 8

      let i32 = M.Types.bitv 32

      let i64 = M.Types.bitv 64

      let f32 = M.Types.float 8 24

      let f64 = M.Types.float 11 53

      let real2str =
        M.Func.make "real_to_string " [ M.Types.real ] M.Types.string

      let str2real =
        M.Func.make "string_to_real" [ M.Types.string ] M.Types.real

      let str_trim = M.Func.make "string_trim" [ M.Types.string ] M.Types.string

      let f32_to_i32 = M.Func.make "f32_to_i32" [ f32 ] i32

      let f64_to_i64 = M.Func.make "f64_to_i64" [ f64 ] i64

      let rec get_type ty =
        match ty with
        | Ty_int -> M.Types.int
        | Ty_real -> M.Types.real
        | Ty_bool -> M.Types.bool
        | Ty_str -> M.Types.string
        | Ty_bitv 8 -> i8
        | Ty_bitv 32 -> i32
        | Ty_bitv 64 -> i64
        | Ty_bitv n -> M.Types.bitv n
        | Ty_fp 32 -> f32
        | Ty_fp 64 -> f64
        | Ty_roundingMode -> M.Types.roundingMode
        | Ty_regexp -> M.Types.regexp
        | Ty_array (idx, elem) -> M.Types.array (get_type idx) (get_type elem)
        | (Ty_fp _ | Ty_list | Ty_app | Ty_unit | Ty_none) as ty ->
          unsupported (Fmt.str "theory '%a'" Ty.pp ty)

      let make_symbol (ctx : symbol_ctx) (s : Symbol.t) : symbol_ctx * M.term =
        let name =
          match s.name with Simple name -> name | _ -> assert false
        in
        if M.Internals.caches_consts then
          let sym = M.const name (get_type s.ty) in
          (with_syms ctx (Smap.add s (Sym sym) ctx.syms), sym)
        else
          match Smap.find_opt s ctx.syms with
          | Some (Sym sym) -> (ctx, sym)
          | Some (Func _) | None ->
            let sym = M.const name (get_type s.ty) in
            (with_syms ctx (Smap.add s (Sym sym) ctx.syms), sym)

      let make_var (ctx : symbol_ctx) (s : Symbol.t) : symbol_ctx * M.term =
        let name =
          match s.name with Simple name -> name | _ -> assert false
        in
        match Smap.find_opt s ctx.syms with
        | Some (Sym sym) -> (ctx, sym)
        | Some (Func _) | None ->
          let var = M.var name (get_type (Symbol.type_of s)) in
          (with_syms ctx (Smap.add s (Sym var) ctx.syms), var)

      module Bool_impl = struct
        let true_ = M.true_

        let false_ = M.false_

        let[@inline] unop op t =
          match op with
          | Unop.Not -> M.not_ t
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Unop.pp op

        let binop op t1 t2 =
          match op with
          | Binop.And -> M.and_ t1 t2
          | Or -> M.or_ t1 t2
          | Xor -> M.xor t1 t2
          | Implies -> M.implies t1 t2
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Binop.pp op

        let triop op t1 t2 t3 =
          match op with
          | Triop.Ite -> M.ite t1 t2 t3
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Triop.pp op

        let relop op e1 e2 =
          match op with
          | Relop.Eq -> M.eq e1 e2
          | Ne -> M.distinct [ e1; e2 ]
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Relop.pp op

        let naryop op l =
          match op with
          | Naryop.Logand -> M.logand l
          | Logor -> M.logor l
          | Distinct -> M.distinct l
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Naryop.pp op

        let cvtop op _e =
          Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
            __FUNCTION__ Cvtop.pp op
      end

      module Int_impl = struct
        let v i = M.int i [@@inline]

        let unop op t =
          match op with
          | Unop.Neg -> M.Int.neg t
          | Abs -> M.ite (M.Int.lt t (M.int Z.zero)) (M.Int.neg t) t
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Unop.pp op

        let binop op t1 t2 =
          match op with
          | Binop.Add -> M.Int.add t1 t2
          | Sub -> M.Int.sub t1 t2
          | Mul -> M.Int.mul t1 t2
          | Div -> M.Int.div t1 t2
          | Rem -> M.Int.rem t1 t2
          | Mod -> M.Int.mod_ t1 t2
          | Pow -> M.Int.pow t1 t2
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Binop.pp op

        let relop op t1 t2 =
          match op with
          | Relop.Eq -> M.eq t1 t2
          | Ne -> M.distinct [ t1; t2 ]
          | Lt -> M.Int.lt t1 t2
          | Le -> M.Int.le t1 t2
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Relop.pp op

        let cvtop op e =
          match op with
          | Cvtop.Reinterpret_float -> M.Real.to_int e
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Cvtop.pp op
      end

      module Real_impl = struct
        let v f = M.real f [@@inline]

        let unop op e =
          let open M in
          match op with
          | Unop.Neg -> Real.neg e
          | Abs -> ite (Real.gt e (real 0.)) e (Real.neg e)
          | Sqrt -> Real.pow e (v 0.5)
          | Ceil ->
            let x_int = M.Real.to_int e in
            ite (eq (Int.to_real x_int) e) x_int (Int.add x_int (int Z.one))
          | Floor -> Real.to_int e
          | Nearest | Is_nan | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Unop.pp op

        let binop op e1 e2 =
          match op with
          | Binop.Add -> M.Real.add e1 e2
          | Sub -> M.Real.sub e1 e2
          | Mul -> M.Real.mul e1 e2
          | Div -> M.Real.div e1 e2
          | Pow -> M.Real.pow e1 e2
          | Min -> M.ite (M.Real.le e1 e2) e1 e2
          | Max -> M.ite (M.Real.ge e1 e2) e1 e2
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Binop.pp op

        let relop op e1 e2 =
          match op with
          | Relop.Eq -> M.eq e1 e2
          | Ne -> M.distinct [ e1; e2 ]
          | Lt -> M.Real.lt e1 e2
          | Le -> M.Real.le e1 e2
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Relop.pp op

        let cvtop op e =
          match op with
          | Cvtop.ToString -> M.Func.apply real2str [ e ]
          | OfString -> M.Func.apply str2real [ e ]
          | Reinterpret_int -> M.Int.to_real e
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Cvtop.pp op
      end

      module String_impl = struct
        let v s = M.String.v s [@@inline]

        let unop op e =
          match op with
          | Unop.Length -> M.String.length e
          | Trim -> M.Func.apply str_trim [ e ]
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Unop.pp op

        let binop op e1 e2 =
          match op with
          | Binop.At -> M.String.at e1 ~pos:e2
          | String_contains -> M.String.contains e1 ~sub:e2
          | String_prefix -> M.String.is_prefix e1 ~prefix:e2
          | String_suffix -> M.String.is_suffix e1 ~suffix:e2
          | String_in_re -> M.String.in_re e1 e2
          | String_last_index -> M.String.last_index_of e1 ~sub:e2
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Binop.pp op

        let triop op e1 e2 e3 =
          match op with
          | Triop.String_extract -> M.String.sub e1 ~pos:e2 ~len:e3
          | String_index -> M.String.index_of e1 ~sub:e2 ~pos:e3
          | String_replace -> M.String.replace e1 ~pattern:e2 ~with_:e3
          | String_replace_all -> M.String.replace_all e1 ~pattern:e2 ~with_:e3
          | String_replace_re -> M.String.replace_re e1 ~pattern:e2 ~with_:e3
          | String_replace_re_all ->
            M.String.replace_re_all e1 ~pattern:e2 ~with_:e3
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Triop.pp op

        let relop op e1 e2 =
          match op with
          | Relop.Eq -> M.eq e1 e2
          | Ne -> M.distinct [ e1; e2 ]
          | Lt -> M.String.lt e1 e2
          | Le -> M.String.le e1 e2
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Relop.pp op

        let cvtop = function
          | Cvtop.String_to_code -> M.String.to_code
          | String_from_code -> M.String.of_code
          | String_to_int -> M.String.to_int
          | String_from_int -> M.String.of_int
          | String_to_re -> M.String.to_re
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Cvtop.pp op

        let naryop op es =
          match op with
          | Naryop.Concat -> M.String.concat es
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Naryop.pp op
      end

      module Regexp_impl = struct
        let unop op e =
          match op with
          | Unop.Regexp_star -> M.Re.star e
          | Regexp_plus -> M.Re.plus e
          | Regexp_opt -> M.Re.opt e
          | Regexp_comp -> M.Re.comp e
          | Regexp_loop (min, max) -> M.Re.loop ~min ~max e
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Unop.pp op

        let binop op e1 e2 =
          match op with
          | Binop.Regexp_range -> M.Re.range e1 e2
          | Regexp_inter -> M.Re.inter e1 e2
          | Regexp_diff -> M.Re.diff e1 e2
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Binop.pp op

        let naryop op es =
          match op with
          | Naryop.Concat -> M.Re.concat es
          | Regexp_union -> M.Re.union es
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Naryop.pp op
      end

      module Bitv_impl = struct
        open M

        let v bv = Bitv.of_z (Bitvector.to_signed bv) (Bitvector.numbits bv)

        (* Stolen from @krtab in OCamlPro/owi#195 *)
        let clz bitwidth n =
          let rec loop (lb : int) (ub : int) =
            if ub = lb + 1 then
              v @@ Bitvector.make (Z.of_int (bitwidth - ub)) bitwidth
            else
              let mid = (lb + ub) / 2 in
              let pow_two_mid =
                Bitvector.shl
                  (Bitvector.make Z.one bitwidth)
                  (Bitvector.make (Z.of_int mid) bitwidth)
              in
              ite (Bitv.lt_u n (v pow_two_mid)) (loop lb mid) (loop mid ub)
          in
          M.ite
            (M.eq n (v @@ Bitvector.make Z.zero bitwidth))
            (v @@ Bitvector.make (Z.of_int bitwidth) bitwidth)
            (loop 0 bitwidth)

        (* Stolen from @krtab in OCamlPro/owi #195 *)
        let ctz bitwidth n =
          let zero = v @@ Bitvector.make Z.zero bitwidth in
          let rec loop (lb : int) (ub : int) =
            if ub = lb + 1 then v (Bitvector.make (Z.of_int lb) bitwidth)
            else
              let mid = (lb + ub) / 2 in
              let pow_two_mid =
                Bitvector.shl
                  (Bitvector.make Z.one bitwidth)
                  (Bitvector.make (Z.of_int mid) bitwidth)
              in
              M.ite
                (eq (Bitv.rem n (v pow_two_mid)) zero)
                (loop mid ub) (loop lb mid)
          in
          ite (eq n zero)
            (v (Bitvector.make (Z.of_int bitwidth) bitwidth))
            (loop 0 bitwidth)

        let popcnt bitwidth n =
          let rec loop (next : int) count =
            if next = bitwidth then count
            else
              (* We shift the original number so that the current bit to test is on the right. *)
              let shifted =
                Bitv.lshr n (v @@ Bitvector.make (Z.of_int next) bitwidth)
              in
              (* We compute the remainder of the shifted number *)
              let remainder =
                Bitv.rem_u shifted (v @@ Bitvector.make (Z.of_int 2) bitwidth)
              in
              (* The remainder is either 0 or 1, we add it directly to the count *)
              let count = Bitv.add count remainder in
              let next = succ next in
              loop next count
          in
          loop 0 (v @@ Bitvector.make Z.zero bitwidth)

        let unop bitwidth op t =
          match op with
          | Unop.Clz -> clz bitwidth t
          | Ctz -> ctz bitwidth t
          | Popcnt -> popcnt bitwidth t
          | Neg -> Bitv.neg t
          | Not -> Bitv.lognot t
          | Rotl n -> Bitv.rotate_left n t
          | Rotr n -> Bitv.rotate_right n t
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Unop.pp op

        (* Shifts in Wasm (and in [Eval]) reduce the shift amount modulo the bit
           width, unlike the SMT-LIB [bvshl]/[bvashr]/[bvlshr] which saturate. *)
        let normalize_shift bitwidth n =
          if bitwidth land (bitwidth - 1) = 0 then
            Bitv.logand n
              (v @@ Bitvector.make (Z.of_int (bitwidth - 1)) bitwidth)
          else Bitv.rem_u n (v @@ Bitvector.make (Z.of_int bitwidth) bitwidth)

        let binop bitwidth op t1 t2 =
          match op with
          | Binop.Add -> Bitv.add t1 t2
          | Sub -> Bitv.sub t1 t2
          | Mul -> Bitv.mul t1 t2
          | Div -> Bitv.div t1 t2
          | DivU -> Bitv.div_u t1 t2
          | And -> Bitv.logand t1 t2
          | Xor -> Bitv.logxor t1 t2
          | Or -> Bitv.logor t1 t2
          | Shl -> Bitv.shl t1 (normalize_shift bitwidth t2)
          | ShrA -> Bitv.ashr t1 (normalize_shift bitwidth t2)
          | ShrL -> Bitv.lshr t1 (normalize_shift bitwidth t2)
          | Rem -> Bitv.rem t1 t2
          | RemU -> Bitv.rem_u t1 t2
          | Mod -> Bitv.smod t1 t2
          | Bvshl -> Bitv.shl t1 t2
          | Bvashr -> Bitv.ashr t1 t2
          | Bvlshr -> Bitv.lshr t1 t2
          | Ext_rotl -> Bitv.ext_rotate_left t1 t2
          | Ext_rotr -> Bitv.ext_rotate_right t1 t2
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Binop.pp op

        let triop op _ _ _ =
          Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
            __FUNCTION__ Triop.pp op

        let relop op e1 e2 =
          match op with
          | Relop.Eq -> M.eq e1 e2
          | Ne -> M.distinct [ e1; e2 ]
          | Lt -> Bitv.lt e1 e2
          | LtU -> Bitv.lt_u e1 e2
          | Le -> Bitv.le e1 e2
          | LeU -> Bitv.le_u e1 e2

        let to_ieee_bv bitwidth t =
          match M.Float.to_ieee_bv with
          | Some to_ieee_bv -> to_ieee_bv t
          | None ->
            begin match bitwidth with
            | 32 -> Func.apply f32_to_i32 [ t ]
            | 64 -> Func.apply f64_to_i64 [ t ]
            | _ ->
              Fmt.failwith "%s: unsupported bitwidth size of '%d'" __FUNCTION__
                bitwidth
            end

        (* Saturating truncation cannot be expressed through
           [fp.to_sbv]/[fp.to_ubv] alone: SMT-LIB leaves them unspecified for
           NaN and for values out of range. Every bound used below is a power of
           two, hence exactly representable in both binary32 and binary64. *)
        let trunc_sat_s bitwidth ~eb ~sb e =
          let zero = v @@ Bitvector.make Z.zero bitwidth in
          let min_bv =
            v
            @@ Bitvector.make
                 (Z.neg (Z.shift_left Z.one (bitwidth - 1)))
                 bitwidth
          in
          let max_bv =
            v
            @@ Bitvector.make
                 (Z.pred (Z.shift_left Z.one (bitwidth - 1)))
                 bitwidth
          in
          let bound = 2. ** float_of_int (bitwidth - 1) in
          let min_fp = Float.v (-.bound) eb sb in
          let upper_fp = Float.v bound eb sb in
          M.ite (Float.is_nan e) zero
            (M.ite (Float.le e min_fp) min_bv
               (M.ite (Float.ge e upper_fp) max_bv
                  (Float.to_sbv bitwidth ~rm:Float.Rounding_mode.rtz e) ) )

        let trunc_sat_u bitwidth ~eb ~sb e =
          let zero = v @@ Bitvector.make Z.zero bitwidth in
          let max_bv =
            v @@ Bitvector.make (Z.pred (Z.shift_left Z.one bitwidth)) bitwidth
          in
          let zero_fp = Float.v 0.0 eb sb in
          let upper_fp = Float.v (2. ** float_of_int bitwidth) eb sb in
          (* [not (e > +0.0)] covers NaN, -oo, every negative value, and ±0.0. *)
          M.ite
            (M.not_ (Float.gt e zero_fp))
            zero
            (M.ite (Float.ge e upper_fp) max_bv
               (Float.to_ubv bitwidth ~rm:Float.Rounding_mode.rtz e) )

        let cvtop bitwidth op e =
          match op with
          | Cvtop.WrapI64 -> Bitv.extract e ~high:(bitwidth - 1) ~low:0
          | Sign_extend n -> Bitv.sign_extend n e
          | Zero_extend n -> Bitv.zero_extend n e
          | TruncSF32 | TruncSF64 ->
            Float.to_sbv bitwidth ~rm:Float.Rounding_mode.rtz e
          | TruncUF32 | TruncUF64 ->
            Float.to_ubv bitwidth ~rm:Float.Rounding_mode.rtz e
          | Trunc_sat_f32_s -> trunc_sat_s bitwidth ~eb:8 ~sb:24 e
          | Trunc_sat_f64_s -> trunc_sat_s bitwidth ~eb:11 ~sb:53 e
          | Trunc_sat_f32_u -> trunc_sat_u bitwidth ~eb:8 ~sb:24 e
          | Trunc_sat_f64_u -> trunc_sat_u bitwidth ~eb:11 ~sb:53 e
          | Reinterpret_float -> to_ieee_bv bitwidth e
          | ToBool -> M.distinct [ e; v @@ Bitvector.make Z.zero bitwidth ]
          | OfBool ->
            M.ite e
              (v @@ Bitvector.make Z.one bitwidth)
              (v @@ Bitvector.make Z.zero bitwidth)
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Cvtop.pp op
      end

      module type Float_sig = sig
        type elt

        val eb : int

        val sb : int

        val nan : unit -> M.term

        val v : elt -> M.term
        (* TODO: *)
        (* val to_string : Z3.FuncDecl.func_decl *)
        (* val of_string : Z3.FuncDecl.func_decl *)
      end

      module Float_impl (F : Float_sig) = struct
        open M
        include F

        let unop op e =
          match op with
          | Unop.Neg -> Float.neg e
          | Abs -> Float.abs e
          | Sqrt -> Float.sqrt ~rm:Float.Rounding_mode.rne e
          | Is_normal -> Float.is_normal e
          | Is_subnormal -> Float.is_subnormal e
          | Is_negative -> Float.is_negative e
          | Is_positive -> Float.is_positive e
          | Is_infinite -> Float.is_infinite e
          | Is_nan -> Float.is_nan e
          | Is_zero -> Float.is_zero e
          | Ceil -> Float.round_to_integral ~rm:Float.Rounding_mode.rtp e
          | Floor -> Float.round_to_integral ~rm:Float.Rounding_mode.rtn e
          | Trunc -> Float.round_to_integral ~rm:Float.Rounding_mode.rtz e
          | Nearest -> Float.round_to_integral ~rm:Float.Rounding_mode.rne e
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Unop.pp op

        let binop op e1 e2 =
          match op with
          | Binop.Add -> Float.add ~rm:Float.Rounding_mode.rne e1 e2
          | Sub -> Float.sub ~rm:Float.Rounding_mode.rne e1 e2
          | Mul -> Float.mul ~rm:Float.Rounding_mode.rne e1 e2
          | Div -> Float.div ~rm:Float.Rounding_mode.rne e1 e2
          (* SMT-LIB [fp.min]/[fp.max]: NaN operands are ignored and the sign of
             a zero result is left unspecified. *)
          | Fp_min -> Float.min e1 e2
          | Fp_max -> Float.max e1 e2
          (* Wasm / IEEE 754-2019 [minimum]/[maximum]: propagate NaN and order
             [-0.0 < +0.0]. *)
          | Min ->
            M.ite
              (M.or_ (Float.is_nan e1) (Float.is_nan e2))
              (F.nan ())
              (M.ite
                 (M.and_ (Float.is_zero e1) (Float.is_zero e2))
                 (M.ite (Float.is_negative e1) e1 e2)
                 (Float.min e1 e2) )
          | Max ->
            M.ite
              (M.or_ (Float.is_nan e1) (Float.is_nan e2))
              (F.nan ())
              (M.ite
                 (M.and_ (Float.is_zero e1) (Float.is_zero e2))
                 (M.ite (Float.is_positive e1) e1 e2)
                 (Float.max e1 e2) )
          | Rem -> Float.rem e1 e2
          | Copysign ->
            (* The sign is taken from [is_negative], the only sign information
               observable on an SMT-LIB floating-point value. NaN payloads are
               collapsed by the [FloatingPoint] sort, so the sign of a NaN
               operand is not recoverable and the positive branch is always
               taken, unlike Wasm which copies the NaN's sign bit. *)
            let abs_float = Float.abs e1 in
            M.ite (Float.is_negative e2) (Float.neg abs_float) abs_float
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Binop.pp op

        let triop op _ _ _ =
          Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
            __FUNCTION__ Triop.pp op

        let relop op e1 e2 =
          match op with
          | Relop.Eq -> Float.eq e1 e2
          | Ne -> not_ @@ Float.eq e1 e2
          | Lt -> Float.lt e1 e2
          | Le -> Float.le e1 e2
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Relop.pp op

        let cvtop op e =
          match op with
          | Cvtop.PromoteF32 | DemoteF64 ->
            Float.to_fp eb sb ~rm:Float.Rounding_mode.rne e
          | ConvertSI32 | ConvertSI64 ->
            Float.sbv_to_fp eb sb ~rm:Float.Rounding_mode.rne e
          | ConvertUI32 | ConvertUI64 ->
            Float.ubv_to_fp eb sb ~rm:Float.Rounding_mode.rne e
          | Reinterpret_int -> Float.of_ieee_bv eb sb e
          | ToString ->
            (* TODO: FuncDecl.apply to_string [ e ] *)
            Fmt.failwith {|%s: Unsupported operator "ToString"|} __MODULE__
          | OfString ->
            (* TODO: FuncDecl.apply of_string [ e ] *)
            Fmt.failwith {|%s: Unsupported operator "OfString"|} __MODULE__
          | _ ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Cvtop.pp op
      end

      module Float32_impl = Float_impl (struct
        type elt = int32

        let eb = 8

        let sb = 24

        let v f = M.Float.v (Int32.float_of_bits f) eb sb

        let nan () = v (Int32.bits_of_float Float.nan)

        (* TODO: *)
        (* let to_string = *)
        (*   Z3.FuncDecl.mk_func_decl_s ctx "F32ToString" [ fp32_sort ] str_sort *)
        (* let of_string = *)
        (*   Z3.FuncDecl.mk_func_decl_s ctx "StringToF32" [ str_sort ] fp32_sort *)
      end)

      module Float64_impl = Float_impl (struct
        type elt = int64

        let eb = 11

        let sb = 53

        let v f = M.Float.v (Int64.float_of_bits f) eb sb

        let nan () = v (Int64.bits_of_float Float.nan)

        (* TODO: *)
        (* let to_string = *)
        (*   Z3.FuncDecl.mk_func_decl_s ctx "F64ToString" [ fp64_sort ] str_sort *)
        (* let of_string = *)
        (*   Z3.FuncDecl.mk_func_decl_s ctx "StringToF64" [ str_sort ] fp64_sort *)
      end)

      module Array_impl = struct
        let unop idx_ty op t =
          match op with
          | Unop.Array_const -> (
            match M.Arrays.const with
            | Some const -> const idx_ty t
            | None -> unsupported "constant arrays" )
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Unop.pp op

        let binop op t1 t2 =
          match op with
          | Binop.Select -> M.Arrays.select t1 t2
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Binop.pp op

        let triop op t1 t2 t3 =
          match op with
          | Triop.Store -> M.Arrays.store t1 t2 t3
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Triop.pp op

        let relop op t1 t2 =
          match op with
          | Relop.Eq -> M.eq t1 t2
          | Ne -> M.distinct [ t1; t2 ]
          | op ->
            Fmt.failwith {|%s: Unsupported %s operator "%a"|} __MODULE__
              __FUNCTION__ Relop.pp op
      end

      let rec v (value : Value.t) : M.term =
        match value with
        | True -> Bool_impl.true_
        | False -> Bool_impl.false_
        | Int v -> Int_impl.v v
        | Real v -> Real_impl.v v
        | Str v -> String_impl.v v
        | Num (F32 x) -> Float32_impl.v x
        | Num (F64 x) -> Float64_impl.v x
        | Bitv bv -> Bitv_impl.v bv
        | Re_none -> M.Re.none ()
        | Re_all -> M.Re.all ()
        | Re_allchar -> M.Re.allchar ()
        | Array { ty = Ty_array (idx, _); default; entries } -> (
          match M.Arrays.const with
          | Some const ->
            (* [entries] bind distinct indices, so the stores commute *)
            List.fold_left
              (fun a (i, e) -> M.Arrays.store a (v i) (v e))
              (const (get_type idx) (v default))
              entries
          | None ->
            Fmt.failwith "%s doesn't support encoding const array values: '%a'"
              M.Internals.name Value.pp value )
        | List _ | App _ | Array _ | Unit | Nothing ->
          Fmt.failwith "Unsupported encoding of value '%a'" Value.pp value

      let unop ty op t =
        match ty with
        | Ty.Ty_int -> Int_impl.unop op t
        | Ty_real -> Real_impl.unop op t
        | Ty_bool -> Bool_impl.unop op t
        | Ty_str -> String_impl.unop op t
        | Ty_regexp -> Regexp_impl.unop op t
        | Ty_bitv bitwidth -> Bitv_impl.unop bitwidth op t
        | Ty_fp 32 -> Float32_impl.unop op t
        | Ty_fp 64 -> Float64_impl.unop op t
        | Ty_array (idx, _) -> Array_impl.unop (get_type idx) op t
        | Ty_fp _ | Ty_list | Ty_app | Ty_unit | Ty_none | Ty_roundingMode ->
          Fmt.failwith "Unsupported encoding of unary operators for theory '%a'"
            Ty.pp ty

      let binop ty op t1 t2 =
        (* [Select]'s type is the array's element type, not the array type
           itself, so it can't be dispatched on [ty] like every other binop. *)
        match op with
        | Binop.Select -> Array_impl.binop op t1 t2
        | _ -> (
          match ty with
          | Ty.Ty_int -> Int_impl.binop op t1 t2
          | Ty_real -> Real_impl.binop op t1 t2
          | Ty_bool -> Bool_impl.binop op t1 t2
          | Ty_str -> String_impl.binop op t1 t2
          | Ty_regexp -> Regexp_impl.binop op t1 t2
          | Ty_bitv bitwidth -> Bitv_impl.binop bitwidth op t1 t2
          | Ty_fp 32 -> Float32_impl.binop op t1 t2
          | Ty_fp 64 -> Float64_impl.binop op t1 t2
          | Ty_fp _ | Ty_list | Ty_app | Ty_array _ | Ty_unit | Ty_none
          | Ty_roundingMode ->
            Fmt.failwith
              "Unsupported encoding of binary operators for theory '%a'" Ty.pp
              ty )

      let triop ty op t1 t2 t3 =
        match ty with
        | Ty.Ty_bool -> Bool_impl.triop op t1 t2 t3
        | Ty_str -> String_impl.triop op t1 t2 t3
        | Ty_bitv _bitwidth -> Bitv_impl.triop op t1 t2 t3
        | Ty_fp 32 -> Float32_impl.triop op t1 t2 t3
        | Ty_fp 64 -> Float64_impl.triop op t1 t2 t3
        | Ty_array _ -> Array_impl.triop op t1 t2 t3
        | Ty_int | Ty_real | Ty_fp _ | Ty_list | Ty_app | Ty_unit | Ty_none
        | Ty_regexp | Ty_roundingMode ->
          Fmt.failwith
            "Unsupported encoding of ternary operators for theory '%a'" Ty.pp ty

      let relop ty op t1 t2 =
        match ty with
        | Ty.Ty_int -> Int_impl.relop op t1 t2
        | Ty_real -> Real_impl.relop op t1 t2
        | Ty_bool -> Bool_impl.relop op t1 t2
        | Ty_str -> String_impl.relop op t1 t2
        | Ty_bitv _bitwidth -> Bitv_impl.relop op t1 t2
        | Ty_fp 32 -> Float32_impl.relop op t1 t2
        | Ty_fp 64 -> Float64_impl.relop op t1 t2
        | Ty_array _ -> Array_impl.relop op t1 t2
        | Ty_fp _ | Ty_list | Ty_app | Ty_unit | Ty_none | Ty_regexp
        | Ty_roundingMode ->
          Fmt.failwith "Unsupported encoding of relop operators for theory '%a'"
            Ty.pp ty

      let cvtop ty op t =
        match ty with
        | Ty.Ty_int -> Int_impl.cvtop op t
        | Ty_real -> Real_impl.cvtop op t
        | Ty_bool -> Bool_impl.cvtop op t
        | Ty_str -> String_impl.cvtop op t
        | Ty_bitv bitwidth -> Bitv_impl.cvtop bitwidth op t
        | Ty_fp 32 -> Float32_impl.cvtop op t
        | Ty_fp 64 -> Float64_impl.cvtop op t
        | Ty_fp _ | Ty_list | Ty_app | Ty_array _ | Ty_unit | Ty_none
        | Ty_regexp | Ty_roundingMode ->
          Fmt.failwith
            "Unsupported encoding of convert operators for theory '%a'" Ty.pp ty

      let naryop ty op ts =
        match ty with
        | Ty.Ty_str -> String_impl.naryop op ts
        | Ty_bool -> Bool_impl.naryop op ts
        | Ty_regexp -> Regexp_impl.naryop op ts
        | ty ->
          Fmt.failwith "Unsupported encoding of n-ary operators for theory '%a'"
            Ty.pp ty ty

      let get_rounding_mode ctx rm =
        match Expr.view rm with
        | Symbol { name = Simple ("roundNearestTiesToEven" | "RNE"); _ } ->
          (ctx, M.Float.Rounding_mode.rne)
        | Symbol { name = Simple ("roundNearestTiesToAway" | "RNA"); _ } ->
          (ctx, M.Float.Rounding_mode.rna)
        | Symbol { name = Simple ("roundTowardPositive" | "RTP"); _ } ->
          (ctx, M.Float.Rounding_mode.rtp)
        | Symbol { name = Simple ("roundTowardNegative" | "RTN"); _ } ->
          (ctx, M.Float.Rounding_mode.rtn)
        | Symbol { name = Simple ("roundTowardZero" | "RTZ"); _ } ->
          (ctx, M.Float.Rounding_mode.rtz)
        | Symbol rm -> make_symbol ctx rm
        | _ -> Fmt.failwith "unknown rouding mode: %a" Expr.pp rm

      let rec encode_expr ctx (hte : Expr.t) : symbol_ctx * M.term =
        match Emap.find_opt hte ctx.memo with
        | Some term -> (ctx, term)
        | None ->
          let ctx, term = encode_expr_uncached ctx hte in
          (add_memo ctx hte term, term)

      and encode_expr_uncached ctx (hte : Expr.t) : symbol_ctx * M.term =
        match Expr.view hte with
        | Val value -> (ctx, v value)
        | Ptr { base; offset } ->
          let base = v (Bitv base) in
          let ctx, offset = encode_expr ctx offset in
          (ctx, binop (Ty_bitv 32) Add base offset)
        | Symbol sym ->
          begin match sym.namespace with
          | Var -> make_var ctx sym
          | _ -> make_symbol ctx sym
          end
          (* FIXME: add a way to support building these expressions without apps *)
        | App ({ name = Simple "fp.add"; _ }, [ rm; a; b ]) ->
          let ctx, a = encode_expr ctx a in
          let ctx, b = encode_expr ctx b in
          let ctx, rm = get_rounding_mode ctx rm in
          (ctx, M.Float.add ~rm a b)
        | App ({ name = Simple "fp.sub"; _ }, [ rm; a; b ]) ->
          let ctx, a = encode_expr ctx a in
          let ctx, b = encode_expr ctx b in
          let ctx, rm = get_rounding_mode ctx rm in
          (ctx, M.Float.sub ~rm a b)
        | App ({ name = Simple "fp.mul"; _ }, [ rm; a; b ]) ->
          let ctx, a = encode_expr ctx a in
          let ctx, b = encode_expr ctx b in
          let ctx, rm = get_rounding_mode ctx rm in
          (ctx, M.Float.mul ~rm a b)
        | App ({ name = Simple "fp.div"; _ }, [ rm; a; b ]) ->
          let ctx, a = encode_expr ctx a in
          let ctx, b = encode_expr ctx b in
          let ctx, rm = get_rounding_mode ctx rm in
          (ctx, M.Float.div ~rm a b)
        | App ({ name = Simple "fp.fma"; _ }, [ rm; a; b; c ]) ->
          let ctx, a = encode_expr ctx a in
          let ctx, b = encode_expr ctx b in
          let ctx, c = encode_expr ctx c in
          let ctx, rm = get_rounding_mode ctx rm in
          (ctx, M.Float.fma ~rm a b c)
        | App ({ name = Simple "fp.sqrt"; _ }, [ rm; a ]) ->
          let ctx, a = encode_expr ctx a in
          let ctx, rm = get_rounding_mode ctx rm in
          (ctx, M.Float.sqrt ~rm a)
        | App ({ name = Simple "fp.roundToIntegral"; _ }, [ rm; a ]) ->
          let ctx, a = encode_expr ctx a in
          let ctx, rm = get_rounding_mode ctx rm in
          (ctx, M.Float.round_to_integral ~rm a)
        | App (sym, args) ->
          let name =
            match Symbol.name sym with
            | Simple name -> name
            | Indexed _ ->
              Fmt.failwith "Unsupported uninterpreted application of: %a"
                Symbol.pp sym
          in
          let ty = get_type @@ Symbol.type_of sym in
          let tys = List.map (fun e -> get_type @@ Expr.ty e) args in
          let ctx, arguments = encode_exprs ctx args in
          let ctx, func =
            match Smap.find_opt sym ctx.syms with
            | Some (Func func) -> (ctx, func)
            | Some (Sym _) -> assert false
            | None ->
              let func = M.Func.make name tys ty in
              (with_syms ctx (Smap.add sym (Func func) ctx.syms), func)
          in
          let term = M.Func.apply func arguments in
          (ctx, term)
        | Unop (ty, op, e) ->
          let ctx, e = encode_expr ctx e in
          (ctx, unop ty op e)
        | Binop (ty, op, e1, e2) ->
          let ctx, e1 = encode_expr ctx e1 in
          let ctx, e2 = encode_expr ctx e2 in
          (ctx, binop ty op e1 e2)
        | Triop (ty, op, e1, e2, e3) ->
          let ctx, e1 = encode_expr ctx e1 in
          let ctx, e2 = encode_expr ctx e2 in
          let ctx, e3 = encode_expr ctx e3 in
          (ctx, triop ty op e1 e2 e3)
        | Relop (ty, op, e1, e2) ->
          let ctx, e1 = encode_expr ctx e1 in
          let ctx, e2 = encode_expr ctx e2 in
          (ctx, relop ty op e1 e2)
        | Cvtop (ty, op, e) ->
          let ctx, e = encode_expr ctx e in
          (ctx, cvtop ty op e)
        | Naryop (ty, op, es) ->
          let ctx, es =
            List.fold_left
              (fun (ctx, es) e ->
                let ctx, e = encode_expr ctx e in
                (ctx, e :: es) )
              (ctx, []) es
          in
          (* This is needed so arguments don't end up out of order in the operator *)
          let es = List.rev es in
          (ctx, naryop ty op es)
        | Extract (e, high, low) ->
          let ctx, e = encode_expr ctx e in
          (ctx, M.Bitv.extract e ~high ~low)
        | Concat (e1, e2) ->
          let ctx, e1 = encode_expr ctx e1 in
          let ctx, e2 = encode_expr ctx e2 in
          (ctx, M.Bitv.concat e1 e2)
        | Binder (Forall, vars, body) ->
          let ctx, vars = encode_exprs ctx vars in
          let ctx, body = encode_expr ctx body in
          (ctx, M.forall vars body)
        | Binder (Exists, vars, body) ->
          let ctx, vars = encode_exprs ctx vars in
          let ctx, body = encode_expr ctx body in
          (ctx, M.exists vars body)
        | List _ | Binder _ ->
          Fmt.failwith "Cannot encode expression: %a" Expr.pp hte

      and encode_exprs ctx (es : Expr.t list) : symbol_ctx * M.term list =
        let ctx, exprs =
          List.fold_left
            (fun (ctx, es) e ->
              let ctx, e = encode_expr ctx e in
              (ctx, e :: es) )
            (ctx, []) es
        in
        (ctx, List.rev exprs)

      let rec value_of_interp ty v =
        match ty with
        | Ty_int -> Value.Int (M.Interp.to_int v)
        | Ty_real -> Value.Real (M.Interp.to_real v)
        | Ty_bool -> if M.Interp.to_bool v then Value.True else Value.False
        | Ty_str ->
          let str = M.Interp.to_string v in
          Value.Str str
        | Ty_bitv 1 ->
          (* TODO: this is problematic, bv[1] read as a boolean: different
             types. *)
          let b = M.Interp.to_bitv v 1 in
          if Z.equal b Z.one then Value.True
          else (
            assert (Z.equal b Z.zero);
            Value.False )
        | Ty_bitv m -> Value.Bitv (Bitvector.make (M.Interp.to_bitv v m) m)
        | Ty_fp 32 ->
          let float = M.Interp.to_float v 8 24 in
          Value.Num (F32 (Int32.bits_of_float float))
        | Ty_fp 64 ->
          let float = M.Interp.to_float v 11 53 in
          Value.Num (F64 (Int64.bits_of_float float))
        | Ty_array _ -> (
          match array_of_interp ty v with
          | Some v -> v
          | None ->
            unsupported (Fmt.str "model completion for theory '%a'" Ty.pp ty) )
        | Ty_fp _ | Ty_list | Ty_app | Ty_unit | Ty_none | Ty_regexp
        | Ty_roundingMode ->
          unsupported (Fmt.str "model completion for theory '%a'" Ty.pp ty)

      (* [None] when the solver can't decompose the array value [v] *)
      and array_of_interp ty v =
        match ty with
        | Ty_array (idx, elem) ->
          let open Option.Syntax in
          let* default, entries = M.Interp.to_array v in
          let* default = arr_entry_of_interp elem default in
          let+ entries =
            List.fold_left
              (fun acc (i, e) ->
                let* acc in
                let* i = arr_entry_of_interp idx i in
                let+ e = arr_entry_of_interp elem e in
                (i, e) :: acc )
              (Some []) entries
          in
          Value.array ty ~default (List.rev entries)
        | _ -> assert false

      (* One-bit components are kept as bit-vectors so that they match the
         array's type. *)
      and arr_entry_of_interp ty v =
        match ty with
        | Ty_bitv 1 ->
          Some (Value.Bitv (Bitvector.make (M.Interp.to_bitv v 1) 1))
        | Ty_array _ -> array_of_interp ty v
        | _ -> Some (value_of_interp ty v)

      let eval_term ?ctx model term =
        match M.Model.eval ?ctx ~completion:true model term with
        | Some v -> v
        | None -> invalid_state "value_of_term: unable to fetch solver value"

      let value_of_term ?ctx model ty term =
        value_of_interp ty (eval_term ?ctx model term)
    end

    type model =
      { model : M.model
      ; ctx : symbol_ctx
      }

    type solver =
      { solver : M.solver
      ; ctx : symbol_ctx Stack.t
      ; mutable last_ctx :
          symbol_ctx option (* Used to save last check-sat ctx *)
      ; mutable assumptions :
          Expr.t list (* Assumptions added before the last `check_sat` *)
      ; mutable unchecked_assumptions :
          Expr.t list (* Assumptions added after the last `check_sat` *)
      ; mutable last_assumptions : Expr.t list
          (* Assumptions from the last `check_sat` *)
      }

    type handle = M.handle

    type optimize =
      { opt : M.optimizer
      ; ctx : symbol_ctx Stack.t
      }

    let value ({ model = m; ctx } : model) (c : Expr.t) : Value.t =
      let ctx, e = Encoder.encode_expr ctx c in
      Encoder.value_of_term ~ctx:ctx.syms m (Expr.return_type c) e

    let values_of_model ?symbols ({ model; ctx } as model0) =
      let m = Hashtbl.create 512 in
      ( match symbols with
      | Some symbols ->
        List.iter
          (fun sym ->
            match Smap.find_opt sym ctx.syms with
            | Some (Func _) ->
              (* TODO: support models/values for uninterpreted functions *)
              ()
            | Some (Sym _) | None ->
              let v = value model0 (Expr.symbol sym) in
              Hashtbl.add m sym v )
          symbols
      | None ->
        Smap.iter
          (fun (sym : Symbol.t) decl ->
            match decl with
            | Func _ ->
              (* TODO: support models/values for uninterpreted functions *)
              ()
            | Sym term when match sym.ty with Ty_array _ -> true | _ -> false
              -> (
              match
                Encoder.array_of_interp sym.ty
                  (Encoder.eval_term ~ctx:ctx.syms model term)
              with
              | Some v -> Hashtbl.add m sym v
              | None ->
                (* TODO: should this be a crash? *)
                () )
            | Sym term ->
              let v = Encoder.value_of_term ~ctx:ctx.syms model sym.ty term in
              Hashtbl.add m sym v )
          ctx.syms );
      m

    let set_debug _ = ()

    module Smtlib = struct
      let pp ?name ?logic ?status fmt htes =
        (* FIXME: I don't know if encoding with the empty map is ok :\ *)
        let _, terms = Encoder.encode_exprs empty_ctx htes in
        M.Smtlib.pp ?name ?logic ?status fmt terms
    end

    module Solver = struct
      let make ?params ?logic () =
        let ctx = Stack.create () in
        Stack.push empty_ctx ctx;
        { solver = M.Solver.make ?params ?logic ()
        ; ctx
        ; last_ctx = None
        ; assumptions = []
        ; unchecked_assumptions = []
        ; last_assumptions = []
        }

      let clone
        { solver
        ; ctx
        ; last_ctx
        ; assumptions
        ; unchecked_assumptions
        ; last_assumptions
        } =
        { solver = M.Solver.clone solver
        ; ctx = Stack.copy ctx
        ; last_ctx
        ; assumptions
        ; unchecked_assumptions
        ; last_assumptions
        }

      let push { solver; ctx; _ } =
        match Stack.top_opt ctx with
        | None -> Fmt.failwith "Solver.push: invalid solver stack state"
        | Some top ->
          Stack.push top ctx;
          M.Solver.push solver

      let pop { solver; ctx; _ } n =
        match Stack.pop_opt ctx with
        | None -> Fmt.failwith "Solver.pop: stack is empty"
        | Some _ -> M.Solver.pop solver n

      let reset (s : solver) =
        Stack.clear s.ctx;
        Stack.push empty_ctx s.ctx;
        s.last_ctx <- None;
        s.assumptions <- [];
        s.unchecked_assumptions <- [];
        s.last_assumptions <- [];
        M.Solver.reset s.solver

      let add (s : solver) (exprs : Expr.t list) =
        match Stack.top_opt s.ctx with
        | None -> Fmt.failwith "Solver.add: current solver context not found"
        | Some ctx ->
          if Option.is_some Utils.query_log_path then
            s.unchecked_assumptions <-
              List.rev_append exprs s.unchecked_assumptions;
          let ctx, exprs = Encoder.encode_exprs ctx exprs in
          let (_ : symbol_ctx option) = Stack.pop_opt s.ctx in
          Stack.push ctx s.ctx;
          M.Solver.add s.solver ~ctx:ctx.syms exprs

      let check (s : solver) ~assumptions =
        match Stack.top_opt s.ctx with
        | None -> Fmt.failwith "Solver.check: invalid solver stack state"
        | Some ctx ->
          if Option.is_some Utils.query_log_path then (
            s.assumptions <- s.unchecked_assumptions @ s.assumptions;
            s.unchecked_assumptions <- [];
            s.last_assumptions <- assumptions );
          let ctx, encoded_assuptions = Encoder.encode_exprs ctx assumptions in
          s.last_ctx <- Some ctx;
          let usage_before =
            if Option.is_some Utils.perf_log_path then
              Some (Mtime_clock.counter ())
            else None
          in
          let res =
            Utils.check_log_query
              (fun () ->
                M.Solver.check s.solver ~ctx:ctx.syms
                  ~assumptions:encoded_assuptions )
              M.Internals.name (List.rev assumptions)
          in
          Option.iter
            (fun usage_before ->
              Utils.add_check_sat_and_commit
                (Mtime.Span.to_float_ns (Mtime_clock.count usage_before) *. 1e-9) )
            usage_before;
          res

      let model { solver; last_ctx; assumptions; last_assumptions; _ } =
        match last_ctx with
        | Some ctx ->
          Utils.model_log_query
            (fun () ->
              M.Solver.model solver |> Option.map (fun m -> { model = m; ctx }) )
            M.Internals.name
            (List.rev_append assumptions (List.rev last_assumptions))
        | None ->
          Fmt.failwith "model: Trying to fetch model before check-sat call"

      let add_simplifier s =
        { s with solver = M.Solver.add_simplifier s.solver }

      let interrupt _ = M.Solver.interrupt ()

      let was_interrupted _ = !M.Internals.was_interrupted

      let get_statistics { solver; _ } = M.Solver.get_statistics solver
    end

    module Optimizer = struct
      let make () =
        let ctx = Stack.create () in
        Stack.push empty_ctx ctx;
        { opt = M.Optimizer.make (); ctx }

      let push { opt; _ } = M.Optimizer.push opt

      let pop { opt; _ } = M.Optimizer.pop opt

      let add (o : optimize) exprs =
        match Stack.top_opt o.ctx with
        | None -> invalid_state "current solver context not found"
        | Some ctx ->
          let ctx, exprs = Encoder.encode_exprs ctx exprs in
          let (_ : symbol_ctx option) = Stack.pop_opt o.ctx in
          Stack.push ctx o.ctx;
          M.Optimizer.add o.opt exprs

      let check { opt; _ } = M.Optimizer.check opt

      let model { opt; ctx } =
        match Stack.top_opt ctx with
        | None -> invalid_state "current solver context not found"
        | Some ctx ->
          M.Optimizer.model opt |> Option.map (fun m -> { model = m; ctx })

      let maximize (o : optimize) (expr : Expr.t) =
        match Stack.pop_opt o.ctx with
        | None -> invalid_state "current solver context not found"
        | Some ctx ->
          let ctx, expr = Encoder.encode_expr ctx expr in
          Stack.push ctx o.ctx;
          M.Optimizer.maximize o.opt expr

      let minimize (o : optimize) (expr : Expr.t) =
        match Stack.pop_opt o.ctx with
        | None -> invalid_state "current solver context not found"
        | Some ctx ->
          let ctx, expr = Encoder.encode_expr ctx expr in
          Stack.push ctx o.ctx;
          M.Optimizer.minimize o.opt expr

      let interrupt _ = M.Optimizer.interrupt ()

      let get_statistics { opt; _ } = M.Optimizer.get_statistics opt
    end
  end

  module Fresh = struct
    module Make () = Make_ (M_with_make.Make ())
  end

  let is_available = M_with_make.is_available

  include Make_ (M_with_make)
end
