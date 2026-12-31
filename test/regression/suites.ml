(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Aggregates every regression test module in this directory under the
    [regression.] prefix. Adding a regression test means registering it here
    (directly, or via [Test_regression] for single-solver cases). *)

open Smtml_test.Test_harness

let tests : unit Alcotest.test list =
  List.concat
    [ register "regression" Test_regression.tests
    ; register "regression" Test_cross_solver.tests
    ]
