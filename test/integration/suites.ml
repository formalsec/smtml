(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Aggregates the per-solver integration test modules under the [solver.]
    prefix. Adding a solver backend means registering it here. *)

open Smtml_test.Test_harness

let tests : unit Alcotest.test list =
  List.concat
    [ register "solver.z3" Test_solver_z3.tests
    ; register "solver.bitwuzla" Test_solver_bitwuzla.tests
    ; register "solver.cvc5" Test_solver_cvc5.tests
    ; register "solver.colibri2" Test_solver_colibri2.tests
    ; register "solver.alt_ergo" Test_solver_altergo.tests
    ; register "solver.minisat" Test_solver_minisat.tests
    ]
