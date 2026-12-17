(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by Hichem Rami Ait El Hara *)

module M = struct
  module A = Colibri2_stdlib.Std.A
  module Scheduler = Colibri2_solver.Scheduler
  module Context = Colibri2_stdlib.Context
  module Ground = Colibri2_core.Ground
  module IArray = Colibri2_popop_lib.IArray
  module Egraph = Colibri2_core.Egraph
  module ConstSet = Colibri2_core.Expr.Term.Const.S
  module ConstMap = Colibri2_core.Expr.Term.Const.M
  module DExpr = Dolmen_std.Expr
  module DTy = DExpr.Ty
  module DTerm = DExpr.Term
  module DBuiltin = Dolmen_std.Builtin
  module DM = Dolmen_model
  module C2V = Colibri2_core.Value

  module Make () : Mappings_intf.M = struct
    include Dolmenexpr_to_expr.DolmenIntf

    module Internals = struct
      let name = "colibri2"

      let caches_consts = false

      let is_available = true

      let was_interrupted = ref false
    end

    type handle

    type status =
      [ `Sat of model
      | `Unknown of model
      | `Search
      | `Unsat
      | `StepLimitReached
      ]

    type solver =
      { mutable scheduler : Scheduler.t
      ; mutable pushpop : Scheduler.bp list
      ; mutable state : status
      ; mutable status_colibri :
          [ `No | `Sat | `Unsat | `Unknown | `StepLimitReached ] Context.Ref.t
      ; timeout : float option
      }

    type optimizer

    module Solver = struct
      let mk_scheduler () =
        let scheduler = Scheduler.new_solver ~learning:false () in
        Scheduler.init_theories ~theories:Colibri2_default_theories.theories
          scheduler;
        scheduler

      let set_param (type a) (param : a Params.param) (v : a) : unit =
        match param with
        | Timeout -> ()
        | Model -> ()
        | Unsat_core -> ()
        | Ematching -> ()
        | Parallel -> ()
        | Num_threads -> ()
        | Debug -> Colibri2_stdlib.Debug.set_info_flags v
        | Random_seed -> ()

      let set_params (params : Params.t) =
        List.iter
          (fun (Params.P (p, v)) -> set_param p v)
          (Params.to_list params)

      let make ?params ?logic:_ () =
        Option.iter set_params params;
        let timeout =
          let open Option.Syntax in
          let* params in
          let timeout = Params.get params Timeout in
          if timeout <= 0 || timeout = Params.default_value Timeout then None
          else Some (float timeout /. 1000.)
        in
        let scheduler = mk_scheduler () in
        let ctx = Scheduler.get_context scheduler in
        { scheduler
        ; pushpop = []
        ; state = `Search
        ; status_colibri = Context.Ref.create ctx `No
        ; timeout
        }

      let clone { pushpop; state; status_colibri; timeout; _ } =
        let scheduler = mk_scheduler () in
        { scheduler; pushpop; state; status_colibri; timeout }

      let push st = st.pushpop <- Scheduler.push st.scheduler :: st.pushpop

      let rec pop st i =
        assert (0 <= i);
        match (i, st.pushpop) with
        | 0, _ -> ()
        | _, [] -> assert false
        | 1, bp :: l ->
          st.pushpop <- l;
          Scheduler.pop_to st.scheduler bp
        | n, _ :: l ->
          st.pushpop <- l;
          pop st (n - 1)

      let reset s =
        let scheduler = mk_scheduler () in
        let ctx = Scheduler.get_context scheduler in
        s.scheduler <- scheduler;
        s.pushpop <- [];
        s.state <- `Search;
        s.status_colibri <- Context.Ref.create ctx `No

      let new_assertion env e =
        let n = Colibri2_core.Ground.convert env e in
        Colibri2_core.Egraph.register env n;
        Colibri2_theories_bool.Boolean.set_true env n

      let syms_from_ctx ctx =
        Option.fold ~none:ConstSet.empty
          ~some:(fun ctx ->
            Symbol.Map.fold
              (fun _ (d : (term, func_decl) Mappings_intf.decl) acc ->
                match d with
                | Sym { term_descr = Cst c; _ } -> ConstSet.add c acc
                | _ -> acc
                (* Skipping uninterpreted functions because we don't support their
                 models yet *) )
              ctx ConstSet.empty )
          ctx

      let add ?ctx:_ s es =
        Scheduler.add_assertion s.scheduler (fun d ->
          List.iter (fun e -> new_assertion d e) es )

      let rec cvalue_to_dvalue (ty : DTy.t) v =
        match ty with
        | { ty_descr = TyApp ({ builtin = DBuiltin.Prop T; _ }, _); _ } -> (
          match C2V.value Colibri2_theories_bool.Boolean.BoolValue.key v with
          | Some b -> DM.Bool.mk b
          | None -> assert false )
        | { ty_descr = TyApp ({ builtin = DBuiltin.Arith Int; _ }, _); _ } -> (
          match C2V.value Colibri2_theories_LRA.RealValue.key v with
          | Some a when A.is_integer a -> DM.Int.mk (A.to_z a)
          | _ -> assert false )
        | { ty_descr = TyApp ({ builtin = DBuiltin.Arith Real; _ }, _); _ } -> (
          match C2V.value Colibri2_theories_LRA.RealValue.key v with
          | Some a -> DM.Real.mk (Colibri2_stdlib.Std.Q.to_q (A.floor_q a))
          | _ -> assert false )
        | { ty_descr = TyApp ({ builtin = DBuiltin.Bitv (T { n }); _ }, _); _ }
          -> (
          match C2V.value Colibri2_theories_LRA.RealValue.key v with
          | Some a -> DM.Bitv.mk n (A.to_z a)
          | _ -> assert false )
        | { ty_descr = TyApp ({ builtin = DBuiltin.Float (T _); _ }, _); _ }
          -> (
          match C2V.value Colibri2_theories_fp.Fp_value.key v with
          | Some f ->
            let module F = Colibri2_theories_fp.F in
            DM.Fp.mk (Farith.F.of_bits ~mw:(F.mw f) ~ew:(F.ew f) (F.to_bits f))
          | _ -> assert false )
        | { ty_descr =
              TyApp ({ builtin = DBuiltin.Array T; _ }, [ idx_ty; elem_ty ])
          ; _
          } -> (
          let module Dseq_array_value = Colibri2_theories_Dseq.Dseq_array_value
          in
          match C2V.value Dseq_array_value.key v with
          | Some { default; map; _ } ->
            mk_array idx_ty elem_ty (cvalue_to_dvalue elem_ty default) map
          | None -> assert false )
        | _ -> assert false

      and mk_array idx_ty elem_ty default vals =
        C2V.PT.fold
          (fun i e acc ->
            DM.Array.store acc
              (cvalue_to_dvalue idx_ty i)
              (cvalue_to_dvalue elem_ty e) )
          vals (DM.Array.const default)

      let mk_model syms d : model =
        ConstSet.fold_left
          (fun acc c ->
            let e = DExpr.Term.of_cst c in
            let v = Colibri2_core.Interp.interp d e in
            ConstMap.add c (cvalue_to_dvalue (DTerm.Const.ty c) v) acc )
          ConstMap.empty syms

      let satisfiability syms s = function
        | `Sat d ->
          let m = mk_model syms d in
          s.state <- `Sat m;
          `Sat
        | `Unknown d ->
          let m = mk_model syms d in
          s.state <- `Unknown m;
          `Unknown
        | `UnknownUnsat ->
          s.state <- `StepLimitReached;
          `Unknown
        | `Unsat -> `Unsat

      (* Colibri2 only has a step limit, checked between steps. On timeout, the
         [SIGALRM] handler lowers it to 0 so that the scheduler stops by itself
         at the next step, in a consistent state.

         The timer and the handler are global: timed checks are not
         thread-safe, they should not be run in parallel or alongside another
         use of [ITIMER_REAL]. *)
      let check_sat s =
        match s.timeout with
        | None -> Scheduler.check_sat s.scheduler
        | Some timeout ->
          let old_handler =
            Sys.signal Sys.sigalrm
              (Sys.Signal_handle
                 (fun _ -> Scheduler.set_hard_step_limit s.scheduler 0) )
          in
          let set_timer t =
            let _ : Unix.interval_timer_status =
              Unix.setitimer ITIMER_REAL { it_value = t; it_interval = 0. }
            in
            ()
          in
          set_timer timeout;
          Fun.protect
            ~finally:(fun () ->
              set_timer 0.;
              Sys.set_signal Sys.sigalrm old_handler;
              Scheduler.set_hard_step_limit s.scheduler max_int )
            (fun () ->
              try Scheduler.check_sat s.scheduler
              with Scheduler.ReachStepLimit -> `UnknownUnsat )

      let check ?ctx s ~assumptions =
        match assumptions with
        | [] -> satisfiability (syms_from_ctx ctx) s @@ check_sat s
        | _ ->
          let bp = Scheduler.push s.scheduler in
          add s assumptions;
          let res = satisfiability (syms_from_ctx ctx) s @@ check_sat s in
          Scheduler.pop_to s.scheduler bp;
          res

      let model s : model option =
        match s.state with
        | `Sat m | `Unknown m -> Some m
        | `StepLimitReached | `Search -> None
        | `Unsat -> assert false

      let add_simplifier s = s

      let interrupt _ = ()

      let get_statistics _ = Statistics.Map.empty

      let pp_statistics _fmt _solver = ()
    end

    module Optimizer = struct
      let make () = assert false

      let push _opt = assert false

      let pop _opt = assert false

      let add _opt _terms = assert false

      let check _opt = assert false

      let model _opt = assert false

      let maximize _opt _term = assert false

      let minimize _opt _term = assert false

      let interrupt () = assert false

      let get_statistics _opt = assert false

      let pp_statistics _fmt _opt = assert false
    end
  end

  include Make ()

  let is_available = Internals.is_available
end

module M' : Mappings_intf.M_with_make = M

include Mappings.Make (M)
