(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let test_smtlib_pp () =
  let x = Expr.symbol @@ Symbol.make_const Ty_int "x" in
  let y = Expr.symbol @@ Symbol.make_const Ty_int "y" in
  let script =
    Ast.Script.of_exprs
      [ Expr.relop Ty_int Eq
          (Expr.binop Ty_int Add x y)
          (Expr.value (Value.Int (Z.of_int 30)))
      ; Expr.relop Ty_int Lt
          (Expr.binop Ty_int Mul (Expr.value (Value.Int (Z.of_int 2))) y)
          x
      ; Expr.relop Ty_int Lt (Expr.value (Value.Int (Z.of_int 10))) y
      ]
  in
  let expected =
    "(declare-const x Int)\n\
     (declare-const y Int)\n\
     (assert (= (+ x y) 30))\n\
     (assert (< (* 2 y) x))\n\
     (assert (< 10 y))\n\
     (check-sat)\n"
  in
  Alcotest.(check string)
    "smtlib printing" expected
    (Fmt.str "@[<v>%a@]@." Ast.Script.pp script)

let tests =
  [ ("smtlib_pp", [ Alcotest.test_case "test_smtlib_pp" `Quick test_smtlib_pp ])
  ]
