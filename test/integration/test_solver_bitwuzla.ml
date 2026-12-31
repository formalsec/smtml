(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let is_available () =
  Alcotest.(check bool)
    "Bitwuzla is_available" true Bitwuzla_mappings.is_available

let tests =
  if not Bitwuzla_mappings.is_available then Smtml_test.Test_harness.unavailable
  else
    let module Bitwuzla = Test_solver.Make (Bitwuzla_mappings) in
    [ ("is_available", [ Alcotest.test_case "is_available" `Quick is_available ])
    ; Bitwuzla.test_params
    ; Bitwuzla.test_bv
    ; Bitwuzla.test_array
    ; Bitwuzla.test_array_model
    ; ( "test_bv_ext_rotate"
      , [ Alcotest.test_case "test_bv_ext_rotate" `Quick
            (Bitwuzla.with_solver Bitwuzla.test_bv_ext_rotate)
        ] )
    ; Bitwuzla.test_fp
    ; Bitwuzla.test_extract
    ; Bitwuzla.test_typed_api_consistency
    ; Bitwuzla.test_wasm_semantics
    ]
