(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Cross-solver regression tests: the same problem must get the same answer
    from every solver that supports it. Each case creates its solvers when it
    runs and skips unless every solver it needs is installed. *)

open Smtml
module CVC5 = Solver.Batch (Cvc5_mappings)
module Bitwuzla = Solver.Batch (Bitwuzla_mappings)
module Z3 = Solver.Batch (Z3_mappings)
module Altergo = Solver.Batch (Altergo_mappings)
module Colibri2 = Solver.Batch (Colibri2_mappings)

(* Exact-status assertions: an `Unknown answer fails these just like the
   opposite status does. Never collapse `Unknown into a boolean. *)
let assert_sat = Smtml_test.Test_harness.assert_sat

let assert_unsat = Smtml_test.Test_harness.assert_unsat

(* Issue 654: reinterpreted float negation through cvc5. *)
let test_issue_654 () =
  let y = Typed.Float32.symbol (Symbol.make_const (Ty.Ty_fp 32) "y") in
  let expr =
    Typed.Float32.neg (Typed.Float32.add (Typed.Float32.of_float 42.) y)
  in
  let expr = Typed.Bitv32.reinterpret_f32 expr in
  let expr = Typed.Bitv32.lt expr Typed.Bitv32.one in
  let solver = CVC5.create () in
  assert_sat ~f:"cvc5 sat" (CVC5.check solver [ (expr :> Expr.t) ])

(* Issue 662, part 1: exists x != 0 is sat for cvc5 and bitwuzla. *)
let test_issue_662_exists () =
  let open Typed in
  let x = Typed.var Types.bitv32 "x" in
  let expr =
    Typed.Bool.exists [ x ] (Typed.Bool.not (Bitv32.eq x Bitv32.zero))
  in
  let cvc5 = CVC5.create () in
  let bitwuzla = Bitwuzla.create () in
  assert_sat ~f:"cvc5 sat" (CVC5.check cvc5 [ (expr :> Expr.t) ]);
  assert_sat ~f:"bitwuzla sat" (Bitwuzla.check bitwuzla [ (expr :> Expr.t) ])

(* Issue 662, part 2: forall x, 1 < x is unsat for cvc5, bitwuzla and z3. *)
let test_issue_662_forall () =
  let open Typed in
  let x = Typed.var Types.bitv32 "x" in
  let expr = Typed.Bool.forall [ x ] (Bitv32.lt Bitv32.one x) in
  let cvc5 = CVC5.create () in
  let bitwuzla = Bitwuzla.create () in
  let z3 = Z3.create () in
  assert_unsat ~f:"cvc5 unsat" (CVC5.check cvc5 [ (expr :> Expr.t) ]);
  assert_unsat ~f:"bitwuzla unsat"
    (Bitwuzla.check bitwuzla [ (expr :> Expr.t) ]);
  assert_unsat ~f:"z3 unsat" (Z3.check z3 [ (expr :> Expr.t) ])

(* Issue 662 (variant): forall x y z, x < y && y < z => x < z is a valid
   formula, so checking it is sat for z3 and alt-ergo; colibri2 may answer
   unknown instead. *)
let test_issue_662_1 () =
  let x = Typed.var Typed.Types.bitv32 "x" in
  let y = Typed.var Typed.Types.bitv32 "y" in
  let z = Typed.var Typed.Types.bitv32 "z" in
  let expr =
    Typed.Bool.and_ (Typed.Bitv32.lt x y) (Typed.Bitv32.lt y z) |> fun e ->
    Typed.Bool.implies e (Typed.Bitv32.lt x z) |> fun e ->
    Typed.Bool.forall [ x; y; z ] e
  in
  let z3 = Z3.create () in
  let altergo = Altergo.create () in
  let colibri2 = Colibri2.create () in
  assert_sat ~f:"z3 sat" (Z3.check z3 [ (expr :> Expr.t) ]);
  assert_sat ~f:"alt-ergo sat" (Altergo.check altergo [ (expr :> Expr.t) ]);
  (* Colibri2 may answer `Unknown here (see the original regression script);
     only an `Unsat answer is a failure. *)
  Alcotest.(check bool)
    "colibri2 sat or unknown" true
    ( match Colibri2.check colibri2 [ (expr :> Expr.t) ] with
    | `Sat | `Unknown -> true
    | `Unsat -> false )

let skip_unless = Smtml_test.Test_harness.skip_unless

let tests =
  [ ( "issue_654"
    , [ Alcotest.test_case "test_reinterpret_f32_lt" `Slow
          (skip_unless Cvc5_mappings.is_available test_issue_654)
      ] )
  ; ( "issue_662"
    , [ Alcotest.test_case "exists_not_zero_sat" `Slow
          (skip_unless
             (Cvc5_mappings.is_available && Bitwuzla_mappings.is_available)
             test_issue_662_exists )
      ; Alcotest.test_case "forall_one_lt_unsat" `Slow
          (skip_unless
             ( Cvc5_mappings.is_available && Bitwuzla_mappings.is_available
             && Z3_mappings.is_available )
             test_issue_662_forall )
      ] )
  ; ( "issue_662_1"
    , [ Alcotest.test_case "forall_transitivity_valid" `Slow
          (skip_unless
             ( Z3_mappings.is_available && Altergo_mappings.is_available
             && Colibri2_mappings.is_available )
             test_issue_662_1 )
      ] )
  ]
