(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let kind_name (kind : Parse.Smtlib.Diagnostic.kind) =
  match kind with
  | Syntax -> "syntax"
  | Lexing -> "lexing"
  | Unsupported -> "unsupported"

let contains ~sub s =
  let n = String.length s in
  let m = String.length sub in
  let rec go i =
    if i + m > n then false
    else if String.sub s i m = sub then true
    else go (i + 1)
  in
  go 0

let test_diagnostics_empty () =
  match Parse.Smtlib.diagnostics "(check-sat)\n" with
  | [] -> ()
  | diagnostics ->
    Alcotest.failf "expected no diagnostics, got %d" (List.length diagnostics)

let test_diagnostics_unclosed () =
  match Parse.Smtlib.diagnostics "(assert (> x 5)" with
  | [ diagnostic ] ->
    Alcotest.(check int) "start line" 1 diagnostic.start_line;
    Alcotest.(check string) "kind" "syntax" (kind_name diagnostic.kind);
    Alcotest.(check bool)
      "has a message" true
      (String.length diagnostic.message > 0)
  | diagnostics ->
    Alcotest.failf "expected 1 diagnostic, got %d" (List.length diagnostics)

let test_diagnostics_multiple () =
  let script = ")\n)\n" in
  let diagnostics = Parse.Smtlib.diagnostics script in
  Alcotest.(check int) "two diagnostics" 2 (List.length diagnostics);
  match diagnostics with
  | [ first; second ] ->
    Alcotest.(check int) "first line" 1 first.start_line;
    Alcotest.(check int) "second line" 2 second.start_line;
    Alcotest.(check string) "first kind" "syntax" (kind_name first.kind);
    Alcotest.(check string) "second kind" "syntax" (kind_name second.kind)
  | _ -> Alcotest.fail "expected 2 diagnostics"

let test_diagnostics_unsupported () =
  let script =
    {|(declare-sort S 0)
      (define-fun f ((x Int)) Int x)
      (assert (! true :named a))
      (get-proof)
      (get-unsat-core)
      (get-unsat-assumptions)|}
  in
  let diagnostics = Parse.Smtlib.diagnostics script in
  Alcotest.(check int) "six diagnostics" 6 (List.length diagnostics);
  List.iter
    (fun (diagnostic : Parse.Smtlib.Diagnostic.t) ->
      Alcotest.(check string) "kind" "unsupported" (kind_name diagnostic.kind) )
    diagnostics;
  let messages =
    List.map
      (fun (diagnostic : Parse.Smtlib.Diagnostic.t) -> diagnostic.message)
      diagnostics
  in
  let expected_substrings =
    [ "declare-sort"
    ; "define-fun"
    ; "(! ...)"
    ; "get-proof"
    ; "get-unsat-core"
    ; "get-unsat-assumptions"
    ]
  in
  List.iteri
    (fun index substring ->
      let message = List.nth messages index in
      Alcotest.(check bool)
        (Fmt.str "message %d mentions %s" index substring)
        true
        (contains ~sub:substring message) )
    expected_substrings

let test_diagnostics_indexed_unsupported () =
  let script =
    {|(declare-const x (_ BitVec 8))
      (assert (= ((_ sign_extend 8) x) x))|}
  in
  match Parse.Smtlib.diagnostics script with
  | [ diagnostic ] ->
    Alcotest.(check string) "kind" "unsupported" (kind_name diagnostic.kind);
    Alcotest.(check int) "line" 2 diagnostic.start_line;
    Alcotest.(check bool)
      "mentions sign_extend" true
      (contains ~sub:"sign_extend" diagnostic.message)
  | diagnostics ->
    Alcotest.failf "expected 1 diagnostic, got %d" (List.length diagnostics)

let test_diagnostics_mixed_recovery () =
  let script = ")\n(get-proof)\n" in
  match Parse.Smtlib.diagnostics script with
  | [ first; second ] ->
    Alcotest.(check string) "first kind" "syntax" (kind_name first.kind);
    Alcotest.(check int) "first line" 1 first.start_line;
    Alcotest.(check string) "second kind" "unsupported" (kind_name second.kind);
    Alcotest.(check int) "second line" 2 second.start_line
  | diagnostics ->
    Alcotest.failf "expected 2 diagnostics, got %d" (List.length diagnostics)

let test_diagnostics_no_sort_registration () =
  ( match Parse.Smtlib.diagnostics "(define-sort A () Int)" with
  | [] -> ()
  | diagnostics ->
    Alcotest.failf "expected no diagnostics, got %d" (List.length diagnostics)
  );
  match Parse.Smtlib.from_string "(declare-const x A)" with
  | Error (`Msg err) -> Alcotest.failf "unexpected parse error: %s" err
  | Ok [ Ast.Declare_const { sort; _ } ] ->
    Alcotest.(check bool)
      "A was not registered by diagnostics" true
      (Ty.equal (Symbol.type_of sort) Ty_none)
  | Ok _ -> Alcotest.fail "expected a single declare-const"

let test_diagnostics_roundtrip () =
  let script =
    {|(declare-const x Int)
      (assert (= x 42))
      (check-sat)|}
  in
  match Parse.Smtlib.diagnostics script with
  | [] -> ()
  | diagnostics ->
    Alcotest.failf "expected no diagnostics, got %d" (List.length diagnostics)

let () =
  Alcotest.run "parse"
    [ ( "diagnostics"
      , [ Alcotest.test_case "empty" `Quick test_diagnostics_empty
        ; Alcotest.test_case "unclosed" `Quick test_diagnostics_unclosed
        ; Alcotest.test_case "multiple" `Quick test_diagnostics_multiple
        ; Alcotest.test_case "unsupported" `Quick test_diagnostics_unsupported
        ; Alcotest.test_case "indexed-unsupported" `Quick
            test_diagnostics_indexed_unsupported
        ; Alcotest.test_case "mixed-recovery" `Quick
            test_diagnostics_mixed_recovery
        ; Alcotest.test_case "no-sort-registration" `Quick
            test_diagnostics_no_sort_registration
        ; Alcotest.test_case "roundtrip" `Quick test_diagnostics_roundtrip
        ] )
    ]
