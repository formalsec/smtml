(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Single executable aggregating all Alcotest suites.

    Suites are gathered by the per-directory aggregators
    ([Smtml_unit_tests.Suites], [Smtml_test_solver.Suites] and
    [Smtml_regression_tests.Suites]) under the [unit.], [solver.] and
    [regression.] prefixes. Register new test modules there, not here.

    Not Alcotest suites, hence not part of this binary: the cram CLI tests under
    [test/cli], the fuzzers under [test/fuzz], the mdx tests, and the
    collections-C benchmark harness under [test/benchmarks] (a dataset-driven
    executable, run manually). *)

let suites : unit Alcotest.test list =
  List.concat
    [ Smtml_unit_tests.Suites.tests
    ; Smtml_test_solver.Suites.tests
    ; Smtml_regression_tests.Suites.tests
    ]

let () = Alcotest.run "smtml" suites
