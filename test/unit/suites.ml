(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Aggregates every unit test module in this directory under the [unit.]
    prefix. Adding a unit test module means registering it here. *)

open Smtml_test.Test_harness

let tests : unit Alcotest.test list =
  List.concat
    [ register "unit.array" Test_array.tests
    ; register "unit.bitvector" Test_bitvector.tests
    ; register "unit.eval" Test_eval.tests
    ; register "unit.expr" Test_expr.tests
    ; register "unit.extract_bits" Test_extract_bits.tests
    ; register "unit.lru" Test_lru.tests
    ; register "unit.model" Test_model.tests
    ; register "unit.smtlib_pp" Test_smtlib_pp.tests
    ; register "unit.solver_error" Test_solver_error.tests
    ; register "unit.statistics" Test_statistics.tests
    ; register "unit.typed_bool" Test_typed_bool.tests
    ; register "unit.parse" Test_parse.tests
    ]
