(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml
open Smtml_test_solver

let is_available () =
  Alcotest.(check bool) "Yices 2 is_available" true Yices2_mappings.is_available

let () =
  let module Yices2 = Test_solver.Make (Yices2_mappings) in
  Alcotest.run "Yices 2"
    [ ("is_available", [ Alcotest.test_case "is_available" `Quick is_available ])
    ; Yices2.test_params
    ; Yices2.test_cached
    ; Yices2.test_lia
    ; Yices2.test_bv
    ; Yices2.test_array
    ; Yices2.test_array_model
    ; Yices2.test_array_const
    ; Yices2.test_uninterpreted
    ; Yices2.test_extract
    ; Yices2.test_typed_api_consistency
    ]
