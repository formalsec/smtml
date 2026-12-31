(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let is_available () =
  Alcotest.(check bool)
    "Colibri2 is_available" true Colibri2_mappings.is_available

let tests =
  if not Colibri2_mappings.is_available then Smtml_test.Test_harness.unavailable
  else
    let module C2 = Test_solver.Make (Colibri2_mappings) in
    [ ("is_available", [ Alcotest.test_case "is_available" `Quick is_available ])
    ; C2.test_params
    ; C2.test_cached
    ; C2.test_bv
    ; C2.test_array
    ; C2.test_array_model
      (* ; C2.test_array_const *)
      (* Disabled because of a Colibri2 bug. *)
    ; C2.test_fp
    ; C2.test_lia
    ; C2.test_extract
    ; C2.test_typed_api_consistency
    ]
