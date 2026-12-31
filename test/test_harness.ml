(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml
open Expr

let pp_sat fmt = function
  | `Sat -> Fmt.string fmt "sat"
  | `Unsat -> Fmt.string fmt "unsat"
  | `Unknown -> Fmt.string fmt "unknown"

let equal_sat a b =
  match (a, b) with
  | `Sat, `Sat | `Unsat, `Unsat | `Unknown, `Unknown -> true
  | _ -> false

let sat_testable = Alcotest.testable pp_sat equal_sat

let expr_testable = Alcotest.testable Expr.pp Expr.equal

let assert_expected_sat ?f expected result =
  let msg = match f with Some s -> s | None -> "sat check" in
  Alcotest.check sat_testable msg expected result

let assert_sat ?f result = assert_expected_sat ?f `Sat result

let assert_unsat ?f result = assert_expected_sat ?f `Unsat result

let check a b = Alcotest.check expr_testable "expression equality" b a

(** The contract every test library's aggregator module must satisfy: a single
    [tests] value listing its Alcotest suites. *)
module type Suite = sig
  val tests : unit Alcotest.test list
end

(** Prefix every suite name, e.g. [prefix "unit.eval" suites] turns a suite
    [( "Int_test.unop", cases )] into [( "unit.eval.Int_test.unop", cases )]. *)
let prefix p = List.map (fun (name, cases) -> (p ^ "." ^ name, cases))

(** Register a test module's suites under [name]: a single suite takes the name
    [name] itself, dropping its inner name; several suites are each prefixed
    with [name]. Used by the generated aggregators. *)
let register name = function
  | [ (_, cases) ] -> [ (name, cases) ]
  | suites -> prefix name suites

(** Run [f] when [cond] holds, otherwise skip the test case. Use for cases that
    need one or more optional solver backends. *)
let skip_unless cond f () = if cond then f () else Alcotest.skip ()

(** A one-case suite that reports as skipped, for solver test suites whose
    backend is not installed. Keeps the suite visible in test listings and
    reports instead of silently vanishing. *)
let unavailable : unit Alcotest.test list =
  [ ( "unavailable"
    , [ Alcotest.test_case "not installed" `Quick (fun () -> Alcotest.skip ()) ]
    )
  ]

module Infix = struct
  let true_ = value True

  let false_ = value False

  let int x = value (Int (Z.of_int x))

  let real x = value (Real x)

  let string x = value (Str x)

  let int8 x = value (Bitv (Bitvector.of_int8 x))

  let int32 x = value (Bitv (Bitvector.of_int32 x))

  let int64 x = value (Bitv (Bitvector.of_int64 x))

  let float32 x = value (Num (F32 (Int32.bits_of_float x)))

  let float64 x = value (Num (F64 (Int64.bits_of_float x)))

  let list x = value (List x)

  let app x = value (App (x, []))

  let symbol name ty = symbol (Symbol.make_const ty name)

  let ( = ) i1 i2 = relop Ty_bool Eq i1 i2

  let ( <> ) i1 i2 = relop Ty_bool Ne i1 i2

  let ( && ) b1 b2 = binop Ty_bool And b1 b2

  let ( || ) b1 b2 = binop Ty_bool Or b1 b2

  let ( => ) b1 b2 = binop Ty_bool Implies b1 b2

  module Int = struct
    let ( ~- ) i = unop Ty_int Neg i

    let ( + ) i1 i2 = binop Ty_int Add i1 i2

    let ( - ) i1 i2 = binop Ty_int Sub i1 i2

    let ( * ) i1 i2 = binop Ty_int Mul i1 i2

    let ( / ) i1 i2 = binop Ty_int Div i1 i2

    let ( % ) i1 i2 = binop Ty_int Rem i1 i2

    let ( ** ) i1 i2 = binop Ty_int Pow i1 i2

    let ( < ) i1 i2 = relop Ty_int Lt i1 i2

    let ( <= ) i1 i2 = relop Ty_int Le i1 i2

    let to_real i = cvtop Ty_real Reinterpret_int i
  end
end
