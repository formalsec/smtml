(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let test_diagnostics_empty () =
  let diagnostics = Parse.Smtlib.diagnostics "(check-sat)\n" in
  Alcotest.(check int) "no diagnostics" 0 (List.length diagnostics)

let test_diagnostics_unclosed () =
  match Parse.Smtlib.diagnostics "(assert (> x 5)" with
  | [] ->
    Alcotest.fail "expected a diagnostic for an unclosed parenthesised expr"
  | diagnostic :: _ ->
    Alcotest.(check int) "start line" 1 diagnostic.start_line;
    Alcotest.(check bool)
      "has a message" true
      (String.length diagnostic.message > 0)

let test_diagnostics_from_string_roundtrip () =
  (* A well-formed script parses to zero diagnostics. *)
  let script =
    {|(declare-const x Int)
      (assert (= x 42))
      (check-sat)|}
  in
  Alcotest.(check int)
    "well-formed" 0
    (List.length (Parse.Smtlib.diagnostics script))

let () =
  Alcotest.run "parse"
    [ ( "diagnostics"
      , [ Alcotest.test_case "empty" `Quick test_diagnostics_empty
        ; Alcotest.test_case "unclosed" `Quick test_diagnostics_unclosed
        ; Alcotest.test_case "roundtrip" `Quick
            test_diagnostics_from_string_roundtrip
        ] )
    ]
