(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let is_available () =
  Alcotest.(check bool)
    "MiniSat is_available" true Minisat_mappings.is_available

let bool_sym name = Typed.const Typed.Types.bool name

let sym_of_bool_expr (e : bool Typed.expr) =
  match Expr.view (e :> Expr.t) with
  | Expr.Symbol s -> s
  | _ -> Alcotest.fail "expected a symbol"

let test_sat_model solver_module =
  let module Solver = (val solver_module : Solver_intf.S) in
  let solver = Solver.create () in
  let p = bool_sym "p" in
  let q = bool_sym "q" in
  Solver.add solver [ (p :> Expr.t); (Typed.Bool.implies p q :> Expr.t) ];
  Alcotest.(check Smtml_test.Test_harness.sat_testable)
    "sat" `Sat (Solver.check solver []);
  match Solver.model solver with
  | None -> Alcotest.fail "expected a model"
  | Some m -> (
    match Model.evaluate m (sym_of_bool_expr p) with
    | Some v when Value.equal v Value.True -> ()
    | Some _ -> Alcotest.fail "model has the wrong value for p"
    | None -> Alcotest.fail "model is missing p" )

let test_unsat_push_pop solver_module =
  let module Solver = (val solver_module : Solver_intf.S) in
  let solver = Solver.create () in
  let p = bool_sym "p" in
  Solver.add solver [ (p :> Expr.t) ];
  Solver.push solver;
  Solver.add solver [ (Typed.Bool.not p :> Expr.t) ];
  Alcotest.(check Smtml_test.Test_harness.sat_testable)
    "unsat under push" `Unsat (Solver.check solver []);
  Solver.pop solver 1;
  Alcotest.(check Smtml_test.Test_harness.sat_testable)
    "sat after pop" `Sat (Solver.check solver [])

let test_assumptions solver_module =
  let module Solver = (val solver_module : Solver_intf.S) in
  let solver = Solver.create () in
  let p = bool_sym "p" in
  let q = bool_sym "q" in
  Solver.add solver [ (Typed.Bool.implies p q :> Expr.t) ];
  Alcotest.(check Smtml_test.Test_harness.sat_testable)
    "unsat under assumptions" `Unsat
    (Solver.check solver [ (p :> Expr.t); (Typed.Bool.not q :> Expr.t) ]);
  Alcotest.(check Smtml_test.Test_harness.sat_testable)
    "sat under assumption" `Sat
    (Solver.check solver [ (p :> Expr.t) ])

let test_bool_ops solver_module =
  let module Solver = (val solver_module : Solver_intf.S) in
  let solver = Solver.create () in
  let p = bool_sym "p" in
  let q = bool_sym "q" in
  Solver.add solver
    [ (Typed.Bool.xor p q :> Expr.t)
    ; (Typed.Bool.eq p Typed.Bool.true_ :> Expr.t)
    ];
  Alcotest.(check Smtml_test.Test_harness.sat_testable)
    "xor/eq sat" `Sat (Solver.check solver []);
  Solver.push solver;
  Solver.add solver
    [ (Typed.Bool.ite q Typed.Bool.true_ Typed.Bool.false_ :> Expr.t) ];
  Alcotest.(check Smtml_test.Test_harness.sat_testable)
    "ite unsat" `Unsat (Solver.check solver []);
  Solver.pop solver 1;
  Alcotest.(check Smtml_test.Test_harness.sat_testable)
    "sat after pop" `Sat (Solver.check solver [])

let test_unsupported_int solver_module =
  let module Solver = (val solver_module : Solver_intf.S) in
  let solver = Solver.create () in
  let x = Typed.const Typed.Types.int "x" in
  let y = Typed.const Typed.Types.int "y" in
  match Solver.add solver [ (Typed.Int.add x y :> Expr.t) ] with
  | () -> Alcotest.fail "expected an Unsupported solver error"
  | exception Solver_error.E error ->
    Alcotest.(check bool)
      "Int.add is unsupported by minisat" true
      ( match error.kind with
      | Solver_error.Unsupported { solver = "minisat"; feature = "Int.add" } ->
        true
      | _ -> false )

let tests =
  if not Minisat_mappings.is_available then Smtml_test.Test_harness.unavailable
  else
    let module M = Test_solver.Make (Minisat_mappings) in
    [ ("is_available", [ Alcotest.test_case "is_available" `Quick is_available ])
    ; M.test_params
    ; ( "bool"
      , [ Alcotest.test_case "sat model" `Quick (M.with_solver test_sat_model)
        ; Alcotest.test_case "unsat push/pop" `Quick
            (M.with_solver test_unsat_push_pop)
        ; Alcotest.test_case "assumptions" `Quick
            (M.with_solver test_assumptions)
        ; Alcotest.test_case "bool ops" `Quick (M.with_solver test_bool_ops)
        ; Alcotest.test_case "unsupported int" `Quick
            (M.with_solver test_unsupported_int)
        ] )
    ]
