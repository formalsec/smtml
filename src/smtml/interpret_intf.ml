(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** {1 Execution State and Interpreter Interface} *)

(** Represents the execution state of the interpreter *)
type 'a state =
  { stmts : Ast.Script.t  (** The script being executed *)
  ; smap : (string, Ty.t) Hashtbl.t  (** A mapping of variable names to types *)
  ; solver : 'a  (** The underlying solver instance *)
  ; expected_status : [ `Sat | `Unsat | `Unknown ] option
      (** The status of the execution*)
  }

(** {2 Interpreter Interface} *)
module type S = sig
  (** The type representing a solver *)
  type solver

  (** The type representing the execution state of interpreter *)
  type exec_state

  (** Initializes execution with an optional state.

      [timeout] is the time limit of each solver check, in milliseconds. It is
      only used when a new solver is created, i.e. when [state] is not given: a
      reused [state] keeps the timeout its solver was created with. *)
  val start :
       ?state:exec_state
    -> ?quiet:bool
    -> ?timeout:int
    -> no_strict_status:bool
    -> Ast.Script.t
    -> exec_state
end

(** {2 Interpreter functor interface} *)
module type Intf = sig
  (** Functor for creating a solver execution module *)
  module Make (Solver : Solver_intf.S) :
    S with type solver = Solver.t and type exec_state = Solver.t state
end
