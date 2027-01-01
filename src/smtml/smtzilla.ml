(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by Hichem Rami Ait El Hara *)

open Smtzilla_utils
open Mappings_intf

let mappings_of_name name : (module Mappings.S_with_fresh) option =
  match Solver_type.of_string name with
  | Ok Z3_solver -> Some (module Z3_mappings)
  | Ok Bitwuzla_solver -> Some (module Bitwuzla_mappings)
  | Ok
      ( Colibri2_solver | Cvc5_solver | Altergo_solver | Smtzilla_solver
      | Minisat_solver )
  | Error _ ->
    None

let is_solver_available name =
  match mappings_of_name name with
  | Some (module M) -> M.is_available
  | None -> false

let available_models : ((string * Regression_model.t) list, string) result =
  let env_var = "MODEL_FILE_PATH" in
  let models =
    match Bos.OS.Env.var env_var with
    | None -> Ok Regression_model_default.default_models
    | Some path -> (
      let open Smtml_prelude.Result.Syntax in
      match
        let* path = Fpath.of_string path in
        let* path = Bos.OS.File.must_exist path in
        let* content = Bos.OS.File.read path in
        Regression_model.read_models_from_string content
      with
      | Ok models -> Ok models
      | Error (`Msg msg) ->
        Fmt.error "SMTZilla: failed to load the model: %s" msg )
  in
  match models with
  | Ok (([] | [ _ ]) as models) ->
    Fmt.error
      "SMTZilla: the loaded model must be trained on at least two solvers, \
       got: [%a]"
      Fmt.(list ~sep:comma string)
      (List.map fst models)
  | Ok models as ok -> (
    match
      List.find_opt (fun (name, _) -> not (is_solver_available name)) models
    with
    | Some (name, _) ->
      Fmt.error "SMTZilla: the solver %s used by the model is not available"
        name
    | None -> ok )
  | Error _ as err -> err

let get_models () =
  match available_models with
  | Ok models -> models
  | Error msg ->
    raise (Solver_error.E (Solver_error.make (Solver_error.Solver msg)))

module Fresh = struct
  module Make () = struct
    type solver_instance =
      | SolverInst :
          (module S_with_fresh with type solver = 's) * 's
          -> solver_instance

    type stmt =
      | Assertions of Expr.t list
      | Push
      | Pop of int

    type solver =
      { solver_instances : (string, solver_instance) Hashtbl.t
      ; mutable expr_acc : Expr.t list
      ; mutable stmts : stmt list
      ; mutable last_solver : string option
      ; params : Params.t option
      ; logic : Logic.t option
      ; simplifier : bool
          (* Whether to call [add_simplifier] on solver instances, used only
             for z3 *)
      }

    type model =
      | Model :
          (module S with type solver = 's and type model = 'm) * 's * 'm
          -> model

    type optimize = unit

    type handle = unit

    module Solver = struct
      let make ?params ?logic () =
        let (_ : (string * Regression_model.t) list) = get_models () in
        { solver_instances = Hashtbl.create 16
        ; expr_acc = []
        ; stmts = []
        ; last_solver = None
        ; params
        ; logic
        ; simplifier = false
        }

      let add s new_exprs =
        Hashtbl.iter
          (fun _ (SolverInst ((module S), instance)) ->
            S.Solver.add instance new_exprs )
          s.solver_instances;
        s.expr_acc <- List.rev_append new_exprs s.expr_acc;
        s.stmts <- Assertions new_exprs :: s.stmts

      let get_best_solver exprs : string =
        let feats = Feature_extraction.extract_feats exprs in
        let scores =
          List.map
            (fun (name, model) ->
              let score = Regression_model.predict feats model in
              (score, name) )
            (get_models ())
        in
        let name = Regression_model.choose_best scores in
        Log.info (fun k -> k "Selected solver %s" name);
        name

      let init_solver_instance (module S : Mappings.S_with_fresh) :
        (module Mappings.S_with_fresh) =
        let module New = struct
          module Fresh = S.Fresh

          let is_available = S.is_available

          include S.Fresh.Make ()
        end in
        (module New : Mappings.S_with_fresh)

      let get_solver_instance s name =
        match Hashtbl.find_opt s.solver_instances name with
        | Some s -> s
        | None ->
          let (module S) : (module Mappings.S_with_fresh) =
            match mappings_of_name name with
            | Some m -> init_solver_instance m
            | None ->
              (* [available_models] only keeps models of available solvers *)
              assert false
          in
          let instance = S.Solver.make ?params:s.params ?logic:s.logic () in
          let instance =
            if s.simplifier then S.Solver.add_simplifier instance else instance
          in
          List.iter
            (function
              | Assertions exprs -> S.Solver.add instance exprs
              | Push -> S.Solver.push instance
              | Pop n -> S.Solver.pop instance n )
            (List.rev s.stmts);
          let solver_inst = SolverInst ((module S), instance) in
          Hashtbl.add s.solver_instances name solver_inst;
          solver_inst
      (* TODO: Need to move some declarations around to be able to use
        `Solver_type.t` instead of strings, mayba SMTZilla should not be
        one of the solver types? *)

      let check s ~assumptions =
        let best_solver_name =
          (* TODO: (s.expr_acc @ assumptions) is not really correct as
            s.expr_acc does not take into account pushes and pops.  *)
          match s.expr_acc @ assumptions with
          | [] ->
            (* If the query is empty, its trivially sat and there are no
               features to extract, just use the first available solver *)
            let name =
              match s.last_solver with
              | Some name -> name
              | None -> (
                (* TODO: this is probably unreachable. More generally empty
                   queries should return the last result without even reaching
                   the solver *)
                match get_models () with
                | (name, _) :: _ -> name
                | [] -> assert false )
            in
            name
          | exprs -> get_best_solver exprs
        in
        s.last_solver <- Some best_solver_name;
        let (SolverInst ((module S), solver_inst)) =
          get_solver_instance s best_solver_name
        in
        S.Solver.check solver_inst ~assumptions

      let model s =
        match s.last_solver with
        | None -> None
        | Some name -> (
          match Hashtbl.find_opt s.solver_instances name with
          | None -> assert false
          | Some (SolverInst ((module S), s)) -> (
            match S.Solver.model s with
            | Some m -> Some (Model ((module S), s, m))
            | None -> None ) )

      let push s =
        Hashtbl.iter
          (fun _ (SolverInst ((module S), instance)) -> S.Solver.push instance)
          s.solver_instances;
        s.stmts <- Push :: s.stmts

      let pop s n =
        Hashtbl.iter
          (fun _ (SolverInst ((module S), instance)) -> S.Solver.pop instance n)
          s.solver_instances;
        s.stmts <- Pop n :: s.stmts

      let reset s =
        (* just recreate the solvers instead of relying on their reset
           functions, notably since bitwuzla doesn't support reset *)
        Hashtbl.reset s.solver_instances;
        s.expr_acc <- [];
        s.stmts <- [];
        s.last_solver <- None

      let clone_solver_inst s (SolverInst ((module S), _)) =
        let (module NewS) = init_solver_instance (module S) in
        let new_inst = NewS.Solver.make ?params:s.params ?logic:s.logic () in
        let new_inst =
          if s.simplifier then NewS.Solver.add_simplifier new_inst else new_inst
        in
        SolverInst ((module NewS), new_inst)

      let clone s =
        let solver_instances = Hashtbl.create 16 in
        Hashtbl.iter
          (fun name (SolverInst ((module S), inst)) ->
            let (SolverInst ((module NewS), new_inst)) =
              clone_solver_inst s (SolverInst ((module S), inst))
            in
            (* Add previously added statements *)
            List.iter
              (function
                | Assertions exprs -> NewS.Solver.add new_inst exprs
                | Push -> NewS.Solver.push new_inst
                | Pop n -> NewS.Solver.pop new_inst n )
              (List.rev s.stmts);
            Hashtbl.add solver_instances name
              (SolverInst ((module NewS), new_inst)) )
          s.solver_instances;
        { s with solver_instances; stmts = s.stmts }

      let interrupt s =
        Hashtbl.iter
          (fun _ (SolverInst ((module S), instance)) ->
            S.Solver.interrupt instance )
          s.solver_instances

      (* TODO: unsure about this, but since only "Z3" supports interrupt,
         it is the only one for which `was_interrupted` returns `true`.  *)
      let was_interrupted s =
        Hashtbl.fold
          (fun _ (SolverInst ((module S), instance)) b ->
            b || S.Solver.was_interrupted instance )
          s.solver_instances false

      let add_simplifier s =
        Hashtbl.filter_map_inplace
          (fun _ (SolverInst ((module S), instance)) ->
            let instance = S.Solver.add_simplifier instance in
            Some (SolverInst ((module S), instance)) )
          s.solver_instances;
        { s with simplifier = true }

      let get_statistics s =
        Hashtbl.fold
          (fun _ (SolverInst ((module S), instance)) acc ->
            Statistics.merge (S.Solver.get_statistics instance) acc )
          s.solver_instances Statistics.Map.empty
    end

    let value (Model ((module S), _, m)) expr = S.value m expr

    let values_of_model ?symbols (Model ((module S), _, m)) =
      S.values_of_model ?symbols m

    let set_debug _ = ()

    let die () =
      raise
        (Solver_error.E
           (Solver_error.make
              (Solver_error.Unsupported
                 { solver = "smtzilla"; feature = "this operation" } ) ) )

    module Optimizer = struct
      let make _ = die ()

      let push _ = die ()

      let pop _ = die ()

      let add _ = die ()

      let check _ = die ()

      let model _ = die ()

      let maximize _ = die ()

      let minimize _ = die ()

      let interrupt _ = die ()

      let get_statistics _ = die ()
    end

    module Smtlib = struct
      let pp ?name:_ ?logic:_ ?status:_ _fmt _ = die ()
    end
  end
end

let is_available = Result.is_ok available_models

include Fresh.Make ()
