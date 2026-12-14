(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml
open Smtml_test.Test_harness

let pp_op fmt = function
  | `Unop op -> Ty.Unop.pp fmt op
  | `Binop op -> Ty.Binop.pp fmt op
  | `Relop op -> Ty.Relop.pp fmt op
  | `Triop op -> Ty.Triop.pp fmt op
  | `Cvtop op -> Ty.Cvtop.pp fmt op
  | `Naryop op -> Ty.Naryop.pp fmt op

let _with_type_error f =
  try f ()
  with Eval.Eval_error (`Type_error { index; value; ty; op; _ }) ->
    Alcotest.failf
      "type error: operator %a.%a argument %d got unexpected value %a" Ty.pp ty
      pp_op op index Value.pp value

let test_hc () =
  let open Infix in
  let length0 = Expr.Hc.length () in
  let ty = Ty.Ty_bitv 32 in
  Alcotest.(check bool)
    "symbol x == symbol x" true
    (symbol "x" ty == symbol "x" ty);
  Alcotest.(check bool)
    "symbol x != symbol y" true
    (symbol "x" ty != symbol "y" ty);
  let left_a = symbol "x" ty in
  let right_a = symbol "y" ty in
  let left_b = symbol "x" ty in
  let right_b = symbol "y" ty in
  let a = Expr.binop ty Add left_a right_a in
  let b = Expr.binop ty Add left_b right_b in
  Alcotest.(check bool) "a == b" true (a == b);
  Alcotest.(check int) "hashcons count" 3 (Expr.Hc.length () - length0)

let test_unop_int () =
  let open Infix in
  let ty = Ty.Ty_int in
  check (Expr.unop ty Neg (int 1)) (int ~-1);
  check (Expr.unop ty Abs (int ~-1)) (int 1);
  let x = symbol "x" ty in
  check (Expr.unop ty Neg (Expr.unop ty Neg x)) x

let test_unop_real () =
  let open Infix in
  let ty = Ty.Ty_real in
  check (Expr.unop ty Neg (real 1.0)) (real (-1.0));
  check (Expr.unop ty Abs (real 1.0)) (real 1.0);
  check (Expr.unop ty Sqrt (real 4.0)) (real 2.0);
  check (Expr.unop ty Nearest (real 0.504)) (real 1.0);
  check (Expr.unop ty Ceil (real 0.3)) (real 1.0);
  check (Expr.unop ty Floor (real 0.7)) (real 0.0);
  check (Expr.unop ty Trunc (real 1.504)) (real 1.0);
  check (Expr.unop ty Is_nan (real Float.nan)) true_

let test_unop_string () =
  let open Infix in
  let ty = Ty.Ty_str in
  check (Expr.unop ty Length (string "abc")) (int 3);
  check (Expr.unop ty Trim (string " abc\t\n")) (string "abc")

let test_unop_bool () =
  let ty = Ty.Ty_bool in
  check (Expr.unop ty Not (Expr.value True)) (Expr.value False);
  let x = Expr.symbol (Symbol.make_const ty "x") in
  check (Expr.unop ty Not (Expr.unop ty Not x)) x

let test_unop_list () =
  let open Infix in
  let ty = Ty.Ty_list in
  let vlist = list [ Int (Z.of_int 1); Int (Z.of_int 2); Int (Z.of_int 3) ] in
  let x = symbol "x" Ty_int in
  let y = symbol "y" Ty_int in
  let slist = Expr.list [ x; y ] in
  check (Expr.unop ty Head vlist) (int 1);
  check (Expr.unop ty Tail vlist) (list [ Int (Z.of_int 2); Int (Z.of_int 3) ]);
  check (Expr.unop ty Length vlist) (int 3);
  check
    (Expr.unop ty Reverse vlist)
    (list [ Int (Z.of_int 3); Int (Z.of_int 2); Int (Z.of_int 1) ]);
  check (Expr.unop ty Head slist) x;
  check (Expr.unop ty Tail slist) (Expr.list [ y ]);
  check (Expr.unop ty Length slist) (int 2);
  check (Expr.unop ty Reverse (Expr.unop ty Reverse slist)) slist

let test_unop_i32 () =
  let open Infix in
  let ty = Ty.Ty_bitv 32 in
  check (Expr.unop ty Neg (int32 1l)) (int32 (-1l));
  check (Expr.unop ty Not (int32 (-1l))) (int32 0l)

let test_unop_i64 () =
  let open Infix in
  let ty = Ty.Ty_bitv 64 in
  check (Expr.unop ty Neg (int64 1L)) (int64 (-1L));
  check (Expr.unop ty Not (int64 (-1L))) (int64 0L)

let test_unop_f32 () =
  let open Infix in
  let ty = Ty.Ty_fp 32 in
  check (Expr.unop ty Trunc (float32 0.75)) (float32 0.0)

let test_unop_f64 () =
  let open Infix in
  let ty = Ty.Ty_fp 64 in
  check (Expr.unop ty Trunc (float64 0.75)) (float64 0.0)

let test_unop =
  [ Alcotest.test_case "test_unop_int" `Quick test_unop_int
  ; Alcotest.test_case "test_unop_real" `Quick test_unop_real
  ; Alcotest.test_case "test_unop_string" `Quick test_unop_string
  ; Alcotest.test_case "test_unop_bool" `Quick test_unop_bool
  ; Alcotest.test_case "test_unop_list" `Quick test_unop_list
  ; Alcotest.test_case "test_unop_i32" `Quick test_unop_i32
  ; Alcotest.test_case "test_unop_i64" `Quick test_unop_i64
  ; Alcotest.test_case "test_unop_f32" `Quick test_unop_f32
  ; Alcotest.test_case "test_unop_f64" `Quick test_unop_f64
  ]

let test_binop_int () =
  let open Infix in
  let ty = Ty.Ty_int in
  check (Expr.binop ty Add (int 0) (int 42)) (int 42);
  check (Expr.binop ty Sub (int 0) (int 1)) (int (-1));
  check (Expr.binop ty Mul (int 2) (int 21)) (int 42);
  check (Expr.binop ty Div (int 84) (int 2)) (int 42);
  check (Expr.binop ty Rem (int 0) (int 1)) (int 0);
  check (Expr.binop ty Pow (int 2) (int 2)) (int 4);
  check (Expr.binop ty Min (int 2) (int 4)) (int 2);
  check (Expr.binop ty Max (int 2) (int 4)) (int 4);
  check (Expr.binop ty And (int 1) (int 0)) (int 0);
  check (Expr.binop ty Or (int 0) (int 1)) (int 1);
  check (Expr.binop ty Xor (int 1) (int 1)) (int 0);
  check (Expr.binop ty Shl (int 1) (int 2)) (int 4);
  check (Expr.binop ty ShrA (int 4) (int 2)) (int 1);
  check (Expr.binop ty ShrA (int (-4)) (int 2)) (int (-1))

let test_binop_real () =
  let open Infix in
  let ty = Ty.Ty_real in
  check (Expr.binop ty Add (real 0.0) (real 42.0)) (real 42.0);
  check (Expr.binop ty Sub (real 0.0) (real 1.0)) (real (-1.0));
  check (Expr.binop ty Mul (real 2.0) (real 21.0)) (real 42.0);
  check (Expr.binop ty Div (real 84.0) (real 2.0)) (real 42.0);
  check (Expr.binop ty Rem (real 0.0) (real 1.0)) (real 0.0);
  check (Expr.binop ty Min (real 2.0) (real 4.0)) (real 2.0);
  check (Expr.binop ty Max (real 2.0) (real 4.0)) (real 4.0)

let test_binop_string () =
  let open Infix in
  let ty = Ty.Ty_str in
  check (Expr.binop ty At (string "abc") (int 0)) (string "a");
  check (Expr.binop ty String_prefix (string "ab") (string "abcd")) true_;
  check (Expr.binop ty String_suffix (string "ab") (string "abcd")) false_;
  check (Expr.binop ty String_contains (string "abcd") (string "bc")) true_

let test_binop_list () =
  let open Infix in
  let ty = Ty.Ty_list in
  let clist = list [ Int (Z.of_int 0); Int (Z.of_int 1); Int (Z.of_int 2) ] in
  check (Expr.binop Ty_list At clist (int 0)) (int 0);
  check
    (Expr.binop Ty_list List_cons (int 0)
       (list [ Int (Z.of_int 1); Int (Z.of_int 2) ]) )
    clist;
  check
    (Expr.binop Ty_list List_append
       (list [ Int (Z.of_int 0); Int (Z.of_int 1) ])
       (list [ Int (Z.of_int 2) ]) )
    clist;
  let slist2 = Expr.list [ int 0; int 1 ] in
  let slist3 = Expr.list [ int 0; int 1; int 2 ] in
  check (Expr.binop ty At slist3 (int 0)) (int 0);
  check (Expr.binop ty List_append slist2 (list [ Int (Z.of_int 2) ])) slist3;
  check (Expr.binop ty List_cons (int 0) (Expr.list [ int 1; int 2 ])) slist3

let test_binop_i32 () =
  let open Infix in
  let ptr = Expr.ptr 8390670l (int32 2l) in
  check (Expr.binop (Ty_bitv 32) Rem ptr (int32 1l)) (int32 0l);
  check (Expr.binop (Ty_bitv 32) Add (int32 0l) (int32 1l)) (int32 1l);
  check (Expr.binop (Ty_bitv 32) Sub (int32 1l) (int32 0l)) (int32 1l);
  let x = Expr.binop (Ty_bitv 32) Mul (int32 2l) (int32 2l) in
  check (Expr.binop (Ty_bitv 32) Div x (int32 2l)) (int32 2l);
  check (Expr.binop (Ty_bitv 32) Rem (int32 10l) (int32 7l)) (int32 3l);
  check (Expr.binop (Ty_bitv 32) And (int32 1l) (int32 0l)) (int32 0l);
  check (Expr.binop (Ty_bitv 32) Or (int32 0l) (int32 1l)) (int32 1l);
  check (Expr.binop (Ty_bitv 32) Xor (int32 1l) (int32 1l)) (int32 0l);
  check (Expr.binop (Ty_bitv 32) Shl (int32 1l) (int32 2l)) (int32 4l);
  check (Expr.binop (Ty_bitv 32) ShrA (int32 4l) (int32 2l)) (int32 1l);
  check
    (Expr.binop (Ty_bitv 32) Ext_rotl (int32 Int32.min_int) (int32 2l))
    (int32 2l);
  check
    Expr.(binop (Ty_bitv 32) Ext_rotr (int32 2l) (int32 2l))
    (int32 Int32.min_int)

let test_binop_i64 () =
  let open Infix in
  check (Expr.binop (Ty_bitv 64) Add (int64 0L) (int64 1L)) (int64 1L);
  check (Expr.binop (Ty_bitv 64) Sub (int64 1L) (int64 0L)) (int64 1L);
  let x = Expr.binop (Ty_bitv 64) Mul (int64 2L) (int64 2L) in
  check (Expr.binop (Ty_bitv 64) Div x (int64 2L)) (int64 2L);
  check (Expr.binop (Ty_bitv 64) Rem (int64 10L) (int64 7L)) (int64 3L);
  check (Expr.binop (Ty_bitv 64) And (int64 1L) (int64 0L)) (int64 0L);
  check (Expr.binop (Ty_bitv 64) Or (int64 0L) (int64 1L)) (int64 1L);
  check (Expr.binop (Ty_bitv 64) Xor (int64 1L) (int64 1L)) (int64 0L);
  check (Expr.binop (Ty_bitv 64) Shl (int64 1L) (int64 2L)) (int64 4L);
  check (Expr.binop (Ty_bitv 64) ShrA (int64 4L) (int64 2L)) (int64 1L);
  check
    (Expr.binop (Ty_bitv 64) Ext_rotl (int64 Int64.min_int) (int64 2L))
    (int64 2L);
  check
    (Expr.binop (Ty_bitv 64) Ext_rotr (int64 2L) (int64 2L))
    (int64 Int64.min_int)

let test_binop_f32 () =
  let open Infix in
  let ty = Ty.Ty_fp 32 in
  check (Expr.binop ty Copysign (float32 (-4.2)) (float32 2.0)) (float32 4.2);
  check (Expr.binop ty Copysign (float32 4.2) (float32 (-2.0))) (float32 (-4.2));
  check (Expr.binop ty Copysign (float32 4.2) (float32 2.0)) (float32 4.2);
  check
    (Expr.binop ty Copysign (float32 (-4.2)) (float32 (-2.0)))
    (float32 (-4.2));
  let x = symbol "x" ty
  and zero = float32 0. in
  check (Expr.binop ty Add x (float32 (-0.))) x;
  check (Expr.binop ty Add x zero) (Expr.raw_binop ty Add x zero)

let test_binop_f64 () =
  let open Infix in
  let ty = Ty.Ty_fp 64 in
  check (Expr.binop ty Copysign (float64 (-4.2)) (float64 2.0)) (float64 4.2);
  check (Expr.binop ty Copysign (float64 4.2) (float64 (-2.0))) (float64 (-4.2));
  check (Expr.binop ty Copysign (float64 4.2) (float64 2.0)) (float64 4.2);
  check
    (Expr.binop ty Copysign (float64 (-4.2)) (float64 (-2.0)))
    (float64 (-4.2));
  let x = symbol "x" ty
  and zero = float64 0. in
  check (Expr.binop ty Add x (float64 (-0.))) x;
  check (Expr.binop ty Add x zero) (Expr.raw_binop ty Add x zero)

let test_binop_ptr () =
  let open Infix in
  let p0 = Expr.ptr 0l (int32 0l) in
  let p1 = Expr.binop (Ty_bitv 32) Add p0 (int32 4l) in
  check p1 (Expr.ptr 0l (int32 4l));
  check (Expr.binop (Ty_bitv 32) Sub p1 p0) (int32 4l);
  check (Expr.binop (Ty_bitv 32) Sub p1 (int32 4l)) p0;
  check (Expr.binop (Ty_bitv 32) Add (int32 4l) p0) p1

let test_binop_simplifications () =
  let open Infix in
  let x = symbol "x" (Ty_bitv 32) in
  let zero = int32 0l in
  let binop32 = Expr.binop (Ty_bitv 32) in
  check (binop32 And x zero = zero && binop32 And zero x = zero) true_;
  check (binop32 Or zero x = x) (binop32 Or x zero = x);
  check
    (binop32 Sub (binop32 Sub x (int32 1l)) (int32 1l))
    (binop32 Sub x (int32 2l));
  check
    (binop32 Mul (binop32 Mul x (int32 2l)) (int32 2l))
    (binop32 Mul x (int32 4l));
  check
    (binop32 Mul (int32 2l) (binop32 Mul x (int32 2l)))
    (binop32 Mul (int32 4l) x)

let test_binop =
  [ Alcotest.test_case "test_binop_int" `Quick test_binop_int
  ; Alcotest.test_case "test_binop_real" `Quick test_binop_real
  ; Alcotest.test_case "test_binop_string" `Quick test_binop_string
  ; Alcotest.test_case "test_binop_list" `Quick test_binop_list
  ; Alcotest.test_case "test_binop_i32" `Quick test_binop_i32
  ; Alcotest.test_case "test_binop_i64" `Quick test_binop_i64
  ; Alcotest.test_case "test_binop_f32" `Quick test_binop_f32
  ; Alcotest.test_case "test_binop_f64" `Quick test_binop_f64
  ; Alcotest.test_case "test_binop_ptr" `Quick test_binop_ptr
  ; Alcotest.test_case "test_binop_simplifications" `Quick
      test_binop_simplifications
  ]

let test_relop_bool () =
  let open Infix in
  let ty = Ty.Ty_bool in
  check (Expr.relop ty Eq (int 0) (int 0)) true_;
  check (Expr.relop ty Ne (int 0) (int 0)) false_;
  check (Expr.relop ty Eq (real 0.0) (real 0.0)) true_;
  check (Expr.relop ty Ne (real 0.0) (real 0.0)) false_;
  check (Expr.relop ty Eq (int32 0l) (int32 0l)) true_;
  check (Expr.relop ty Ne (int32 0l) (int32 0l)) false_;
  check (Expr.relop ty Eq (int64 0L) (int64 0L)) true_;
  check (Expr.relop ty Ne (int64 0L) (int64 0L)) false_

let test_relop_int () =
  let open Infix in
  let ty = Ty.Ty_int in
  check (Expr.relop ty Lt (int 0) (int 1)) true_;
  check (Expr.relop ty Le (int 0) (int 1)) true_;
  check (Expr.relop ty Lt (int 1) (int 0)) false_;
  check (Expr.relop ty Le (int 1) (int 0)) false_

let test_relop_real () =
  let open Infix in
  let ty = Ty.Ty_real in
  let x = symbol "x" ty in
  check (Expr.relop Ty_bool Ne (real Float.nan) x) true_;
  check (Expr.relop Ty_bool Eq x (real Float.nan)) false_;
  check (Expr.relop ty Lt (real 0.0) (real 1.0)) true_;
  check (Expr.relop ty Le (real 0.0) (real 1.0)) true_;
  check (Expr.relop ty Lt (real 1.0) (real 0.0)) false_;
  check (Expr.relop ty Le (real 1.0) (real 0.0)) false_

let test_relop_string () =
  let open Infix in
  let ty = Ty.Ty_str in
  check (Expr.relop ty Lt (string "a") (string "b")) true_;
  check (Expr.relop ty Le (string "a") (string "b")) true_;
  check (Expr.relop ty Lt (string "b") (string "a")) false_;
  check (Expr.relop ty Le (string "b") (string "a")) false_;
  check (Expr.relop ty Eq (string "a") (string "a")) true_;
  check (Expr.relop ty Ne (string "a") (string "a")) false_;
  check (Expr.relop ty Eq (string "a") (string "b")) false_;
  check (Expr.relop ty Ne (string "a") (string "b")) true_

let test_relop_i32 () =
  let open Infix in
  let ty = Ty.Ty_bitv 32 in
  check (Expr.relop ty Lt (int32 0l) (int32 1l)) true_;
  check (Expr.relop ty LtU (int32 (-1l)) (int32 0l)) false_;
  check (Expr.relop ty Le (int32 0l) (int32 1l)) true_;
  check (Expr.relop ty LeU (int32 (-1l)) (int32 0l)) false_;
  check (Expr.relop ty Lt (int32 0l) (int32 1l)) true_;
  check (Expr.relop ty LtU (int32 (-1l)) (int32 0l)) false_;
  check (Expr.relop ty Le (int32 0l) (int32 1l)) true_;
  check (Expr.relop ty LeU (int32 (-1l)) (int32 0l)) false_

let test_relop_i64 () =
  let open Infix in
  let ty = Ty.Ty_bitv 64 in
  check (Expr.relop ty Lt (int64 0L) (int64 1L)) true_;
  check (Expr.relop ty LtU (int64 (-1L)) (int64 0L)) false_;
  check (Expr.relop ty Le (int64 0L) (int64 1L)) true_;
  check (Expr.relop ty LeU (int64 (-1L)) (int64 0L)) false_;
  check (Expr.relop ty Lt (int64 0L) (int64 1L)) true_;
  check (Expr.relop ty LtU (int64 (-1L)) (int64 0L)) false_;
  check (Expr.relop ty Le (int64 0L) (int64 1L)) true_;
  check (Expr.relop ty LeU (int64 (-1L)) (int64 0L)) false_

let test_relop_f32 () =
  let open Infix in
  let ty = Ty.Ty_fp 32 in
  let nan0 = float32 Float.nan in
  let nan1 = float32 Float.nan in
  check nan0 nan1;
  check (Expr.relop ty Eq nan0 nan1) false_;
  check (Expr.relop ty Lt (float32 0.0) (float32 1.0)) true_;
  check (Expr.relop ty Le (float32 0.0) (float32 1.0)) true_;
  check (Expr.relop ty Lt (float32 1.0) (float32 0.0)) false_;
  check (Expr.relop ty Le (float32 1.0) (float32 0.0)) false_

let test_relop_f64 () =
  let open Infix in
  let ty = Ty.Ty_fp 64 in
  check (Expr.relop ty Lt (float64 0.0) (float64 1.0)) true_;
  check (Expr.relop ty Le (float64 0.0) (float64 1.0)) true_;
  check (Expr.relop ty Lt (float64 1.0) (float64 0.0)) false_;
  check (Expr.relop ty Le (float64 1.0) (float64 0.0)) false_

let test_relop_app () =
  let open Infix in
  let ty = Ty.Ty_bool in
  check
    (Expr.relop ty Eq (app (`Op "undefined")) (app (`Op "undefined")))
    (Expr.value True);
  check
    (Expr.relop ty Ne (app (`Op "undefined")) (app (`Op "undefined")))
    (Expr.value False);
  check (Expr.relop ty Eq (app (`Op "undefined")) (int 1)) (Expr.value False);
  check (Expr.relop ty Ne (int 1) (app (`Op "undefined"))) (Expr.value True)

let test_relop_ptr () =
  let open Infix in
  let ty = Ty.Ty_bitv 32 in
  let p0 = Expr.ptr 0l (int32 0l) in
  let p1 = Expr.ptr 4l (int32 0l) in
  check (Expr.relop Ty_bool Eq p0 p0) true_;
  check (Expr.relop Ty_bool Eq p0 p1) false_;
  check (Expr.relop Ty_bool Ne p0 p0) false_;
  check (Expr.relop Ty_bool Ne p0 p1) true_;
  check (Expr.relop ty LtU p0 p0) false_;
  check (Expr.relop ty LeU p0 p1) true_;
  check (Expr.relop ty LeU p0 p0) true_;
  check (Expr.relop ty LtU p1 p0) false_;
  check (Expr.relop ty Le p0 (int32 4l)) true_;
  check (Expr.relop ty Lt (int32 4l) p0) false_;
  check (Expr.relop ty Lt (int32 4l) p1) false_;
  check (Expr.relop ty Le p1 (int32 4l)) true_

let test_relop_eq () =
  let open Infix in
  check (Expr.relop Ty.Ty_int Eq (int 42) (int 42)) true_

let test_relop =
  [ Alcotest.test_case "test_relop_bool" `Quick test_relop_bool
  ; Alcotest.test_case "test_relop_int" `Quick test_relop_int
  ; Alcotest.test_case "test_relop_real" `Quick test_relop_real
  ; Alcotest.test_case "test_relop_string" `Quick test_relop_string
  ; Alcotest.test_case "test_relop_i32" `Quick test_relop_i32
  ; Alcotest.test_case "test_relop_i64" `Quick test_relop_i64
  ; Alcotest.test_case "test_relop_f32" `Quick test_relop_f32
  ; Alcotest.test_case "test_relop_f64" `Quick test_relop_f64
  ; Alcotest.test_case "test_relop_app" `Quick test_relop_app
  ; Alcotest.test_case "test_relop_ptr" `Quick test_relop_ptr
  ; Alcotest.test_case "test_relop_eq" `Quick test_relop_eq
  ]

let test_triop_bool () =
  let open Infix in
  let ty = Ty.Ty_bool in
  check (Expr.triop ty Ite true_ (int 1) (int 0)) (int 1);
  check (Expr.triop ty Ite false_ (int 1) (int 0)) (int 0)

let test_triop_string () =
  let open Infix in
  let ty = Ty.Ty_str in
  check
    (Expr.triop ty String_extract (string "abcd") (int 1) (int 2))
    (string "bc");
  check
    (Expr.triop ty String_index (string "abcd") (string "bc") (int 0))
    (int 1);
  check
    (Expr.triop ty String_replace (string "abcd") (string "bc") (string "ef"))
    (string "aefd")

let test_triop_list () =
  let open Infix in
  let ty = Ty.Ty_list in
  check
    (Expr.triop ty List_set
       (list [ Int (Z.of_int 0); Int (Z.of_int 1); Int (Z.of_int 2) ])
       (int 1) (int 3) )
    (list [ Int (Z.of_int 0); Int (Z.of_int 3); Int (Z.of_int 2) ])

let test_triop =
  [ Alcotest.test_case "test_triop_bool" `Quick test_triop_bool
  ; Alcotest.test_case "test_triop_string" `Quick test_triop_string
  ; Alcotest.test_case "test_triop_list" `Quick test_triop_list
  ]

let test_cvtop_int () =
  let open Infix in
  let ty = Ty.Ty_int in
  check (Expr.cvtop ty OfBool true_) (int 1);
  check (Expr.cvtop ty OfBool false_) (int 0);
  check (Expr.cvtop ty Reinterpret_float (real 1.)) (int 1)

let test_cvtop_real () =
  let open Infix in
  let ty = Ty.Ty_real in
  check (Expr.cvtop ty ToString (real 1.)) (string "1.");
  check (Expr.cvtop ty OfString (string "1.")) (real 1.);
  check (Expr.cvtop ty Reinterpret_int (int 1)) (real 1.)

let test_cvtop_string () =
  let open Infix in
  let ty = Ty.Ty_str in
  check (Expr.cvtop ty String_to_code (string "a")) (int 97);
  check (Expr.cvtop ty String_from_code (int 97)) (string "a");
  check (Expr.cvtop ty String_to_int (string "42")) (int 42);
  check (Expr.cvtop ty String_from_int (int 42)) (string "42");
  check (Expr.cvtop ty String_to_float (string "1.")) (real 1.)

let test_cvtop_i32 () =
  let open Infix in
  check (Expr.cvtop (Ty_bitv 32) TruncSF32 (float32 8.5)) (int32 8l);
  check (Expr.cvtop (Ty_bitv 32) TruncSF64 (float64 8.5)) (int32 8l);
  let x = Expr.symbol (Symbol.make_const (Ty_bitv 32) "x") in
  let x = Expr.extract x ~high:15 ~low:0 in
  Alcotest.(check bool "ty extract 16" true) (Ty.equal (Expr.ty x) (Ty_bitv 16));
  let x = Expr.cvtop (Ty_bitv 32) (Sign_extend 16) x in
  Alcotest.(check bool "ty sign_extend" true)
    (Ty.equal (Expr.ty x) (Ty_bitv 32))

let test_cvtop_i64 () =
  let open Infix in
  check (Expr.cvtop (Ty_bitv 64) TruncSF32 (float32 8.5)) (int64 8L);
  check (Expr.cvtop (Ty_bitv 64) TruncSF64 (float64 8.5)) (int64 8L)

let test_cvtop_f32 () =
  let open Infix in
  let ty = Ty.Ty_fp 32 in
  check (Expr.cvtop ty ConvertSI32 (int32 8l)) (float32 8.0);
  check (Expr.cvtop ty ConvertSI64 (int64 8L)) (float32 8.0)

let test_cvtop_f64 () =
  let open Infix in
  let ty = Ty.Ty_fp 64 in
  check (Expr.cvtop ty ConvertSI32 (int32 8l)) (float64 8.0);
  check (Expr.cvtop ty ConvertSI64 (int64 8L)) (float64 8.0);
  let demoted = Expr.cvtop (Ty_fp 32) DemoteF64 (symbol "x" ty) in
  check
    (Expr.cvtop ty PromoteF32 demoted)
    (Expr.raw_cvtop ty PromoteF32 demoted)

let test_cvtop =
  [ Alcotest.test_case "test_cvtop_int" `Quick test_cvtop_int
  ; Alcotest.test_case "test_cvtop_real" `Quick test_cvtop_real
  ; Alcotest.test_case "test_cvtop_string" `Quick test_cvtop_string
  ; Alcotest.test_case "test_cvtop_i32" `Quick test_cvtop_i32
  ; Alcotest.test_case "test_cvtop_i64" `Quick test_cvtop_i64
  ; Alcotest.test_case "test_cvtop_f32" `Quick test_cvtop_f32
  ; Alcotest.test_case "test_cvtop_f64" `Quick test_cvtop_f64
  ]

let test_naryop_bool () =
  let open Infix in
  let ty = Ty.Ty_bool in
  check (Expr.naryop ty Logand [ true_; true_; true_ ]) true_;
  check (Expr.naryop ty Logor [ false_; false_; false_ ]) false_;
  check (Expr.naryop ty Logand [ true_; false_; true_ ]) false_;
  check (Expr.naryop ty Logor [ false_; true_; false_ ]) true_

let test_naryop_string () =
  let open Infix in
  let ty = Ty.Ty_str in
  check
    (Expr.naryop ty Concat [ string "a"; string "b"; string "c" ])
    (string "abc");
  check (Expr.naryop ty Concat [ string "abc" ]) (string "abc");
  check (Expr.naryop ty Concat [ string ""; string "" ]) (string "")

let test_naryop =
  [ Alcotest.test_case "test_naryop_bool" `Quick test_naryop_bool
  ; Alcotest.test_case "test_naryop_string" `Quick test_naryop_string
  ]

let test_simplify_assoc () =
  let open Infix in
  let ty = Ty.Ty_int in
  let x = symbol "x" ty in
  let binary = Expr.raw_binop Ty_int Add x (int 10) in
  let sym = Expr.raw_binop Ty_int Add binary (int 3) in
  check (Expr.simplify sym) (Expr.raw_binop Ty_int Add x (int 13));
  let binary = Expr.raw_binop Ty_int Add x (int 10) in
  let sym = Expr.raw_binop Ty_int Add (int 3) binary in
  check (Expr.simplify sym) (Expr.raw_binop Ty_int Add (int 13) x)

let test_simplify_extract_i8 () =
  let open Infix in
  let bv = int32 0xDEADBEEFl in
  let extracted = Expr.extract bv ~high:7 ~low:0 in
  let expected = int8 0xEF in
  check extracted expected

let test_simplify_extract_zero_extend () =
  let open Infix in
  let x = symbol "x" (Ty_bitv 8) in
  let extended = Expr.cvtop (Ty_bitv 32) (Zero_extend 24) x in
  let extracted = Expr.extract extended ~high:7 ~low:0 in
  check extracted x

let test_simplify_extract_sign_extend () =
  let open Infix in
  let x = symbol "x" (Ty_bitv 8) in
  let extended = Expr.cvtop (Ty_bitv 32) (Sign_extend 24) x in
  let extracted = Expr.extract extended ~high:7 ~low:0 in
  check extracted x

let test_simplify_extract_i8_symbol () =
  let open Infix in
  let x = symbol "x" (Ty_bitv 8) in
  let padding = Expr.value (Bitv (Bitvector.make Z.zero 24)) in
  let concated = Expr.concat padding x in
  let extracted = Expr.extract concated ~high:7 ~low:0 in
  check extracted x

let test_simplify_extract_i32_symbol () =
  let open Infix in
  let x = symbol "x" (Ty_bitv 32) in
  let concated = Expr.concat (int32 0l) x in
  let extracted = Expr.extract concated ~high:31 ~low:0 in
  check extracted x

let test_simplify_extend_i32_of_extracted_i8 () =
  let open Infix in
  let bv = int32 0l in
  let extracted = Expr.extract bv ~high:7 ~low:0 in
  let extended = Expr.cvtop (Ty_bitv 32) (Sign_extend 24) extracted in
  let expected = bv in
  check extended expected

let test_simplify_extend_i64_of_extracted_i8 () =
  let open Infix in
  let bv = int32 0l in
  let extracted = Expr.extract bv ~high:7 ~low:0 in
  let extended = Expr.cvtop (Ty_bitv 64) (Sign_extend 56) extracted in
  let expected = int64 0L in
  check extended expected

let test_simplify_extract =
  [ Alcotest.test_case "test_simplify_extract_i8" `Quick
      test_simplify_extract_i8
  ; Alcotest.test_case "test_simplify_extract_zero_extend" `Quick
      test_simplify_extract_zero_extend
  ; Alcotest.test_case "test_simplify_extract_sign_extend" `Quick
      test_simplify_extract_sign_extend
  ; Alcotest.test_case "test_simplify_extract_i8_symbol" `Quick
      test_simplify_extract_i8_symbol
  ; Alcotest.test_case "test_simplify_extract_i32_symbol" `Quick
      test_simplify_extract_i32_symbol
  ; Alcotest.test_case "test_simplify_extend_i32_of_extracted_i8" `Quick
      test_simplify_extend_i32_of_extracted_i8
  ; Alcotest.test_case "test_simplify_extend_i64_of_extracted_i8" `Quick
      test_simplify_extend_i64_of_extracted_i8
  ]

let test_simplify_concat_i32_i32 () =
  let open Infix in
  let a = int32 0xDEADBEEFl in
  let b = int32 0xBADC0FFEl in
  let concated = Expr.concat a b in
  let expected = int64 0xDEADBEEFBADC0FFEL in
  check concated expected

let test_simplify_concat_i32_symbol () =
  let open Infix in
  let x = symbol "x" (Ty_bitv 32) in
  let a = Expr.extract x ~high:7 ~low:0 in
  let b = Expr.extract x ~high:15 ~low:8 in
  let c = Expr.extract x ~high:23 ~low:16 in
  let d = Expr.extract x ~high:31 ~low:24 in
  let concated = Expr.concat d (Expr.concat c (Expr.concat b a)) in
  check concated x

let test_fp_nan_not_geffects () =
  let open Infix in
  let ty = Ty.Ty_fp 32 in
  let x = symbol "x" ty in
  let y = symbol "y" ty in
  let expr = Expr.unop Ty_bool Not (Expr.relop ty Le y x) in
  let expected = Expr.unop Ty_bool Not (Expr.relop ty Le y x) in
  check expr expected

let test_simplify_concat =
  [ Alcotest.test_case "test_simplify_concat_i32_i32" `Quick
      test_simplify_concat_i32_i32
  ; Alcotest.test_case "test_simplify_concat_i32_symbol" `Quick
      test_simplify_concat_i32_symbol
  ]

let test_simplify_reinterpret_int () =
  let open Infix in
  let sym_0 = symbol "symbol_0" (Ty_fp 32) in
  let lhs =
    Expr.binop (Ty_fp 32) Add
      (Expr.cvtop (Ty_fp 32) Reinterpret_int
         (Expr.cvtop (Ty_bitv 32) Reinterpret_float sym_0) )
      (float32 (-0.))
  in
  let sym_1 = symbol "symbol_1" (Ty_fp 32) in
  let rhs =
    Expr.cvtop (Ty_fp 32) Reinterpret_int
      (Expr.cvtop (Ty_bitv 32) Reinterpret_float sym_1)
  in
  let result = Expr.binop (Ty_fp 32) Add lhs rhs in
  let expected = Expr.binop (Ty_fp 32) Add sym_0 sym_1 in
  check result expected

let test_str_contains_empty_rhs () =
  let open Infix in
  let str s = Expr.value (Str s) in
  let s = symbol "x" Ty_str in
  let e = Expr.binop Ty_bool String_contains s (str "") in
  let expected = Expr.value True in
  check e expected

let test_str_prefix_empty_rhs () =
  let open Infix in
  let str s = Expr.value (Str s) in
  let s = symbol "x" Ty_str in
  let e = Expr.binop Ty_bool String_prefix s (str "") in
  let expected = Expr.value True in
  check e expected

let test_str_suffix_empty_rhs () =
  let open Infix in
  let str s = Expr.value (Str s) in
  let s = symbol "x" Ty_str in
  let e = Expr.binop Ty_bool String_suffix s (str "") in
  let expected = Expr.value True in
  check e expected

let test_and_true_rhs () =
  let open Infix in
  let symbol_i name = symbol name Ty_int in
  let s = symbol_i "x" in
  let e = Expr.binop Ty_bool And s (Expr.value True) in
  check e s

let test_and_false_lhs () =
  let open Infix in
  let symbol_i name = symbol name Ty_int in
  let s = symbol_i "x" in
  let e = Expr.binop Ty_bool And (Expr.value False) s in
  check e (Expr.value False)

let test_or_true_rhs () =
  let open Infix in
  let symbol_i name = symbol name Ty_int in
  let s = symbol_i "x" in
  let e = Expr.binop Ty_bool Or s (Expr.value True) in
  check e (Expr.value True)

let test_or_false_rhs () =
  let open Infix in
  let symbol_i name = symbol name Ty_int in
  let s = symbol_i "x" in
  let e = Expr.binop Ty_bool Or s (Expr.value False) in
  check e s

let test_and_fold_constants () =
  let open Infix in
  let x = symbol "x" Ty_int in
  let v1 = Expr.value (Int (Z.of_int 3)) in
  let v2 = Expr.value (Int (Z.of_int 6)) in
  let and_const = Expr.binop Ty_int And x (Expr.binop Ty_int And v1 v2) in
  match (v1.node, v2.node) with
  | Val v1, Val v2 ->
    let folded = Expr.value (Eval.binop Ty_int And v1 v2) in
    let expected = Expr.binop Ty_int And x folded in
    check and_const expected
  | _ -> Alcotest.fail "Expected Val constructors"

let test_ite_same_branches () =
  let open Infix in
  let symbol_i name = symbol name Ty_int in
  let c = symbol_i "cond" in
  let x = symbol_i "x" in
  let e = Expr.triop Ty_int Ite c x x in
  check e x

let test_to_string_of_string () =
  let open Infix in
  let s = symbol "s" Ty_str in
  let e = Expr.cvtop Ty_str ToString (Expr.cvtop Ty_str OfString s) in
  check e s

let test_zero_extend_0 () =
  let open Infix in
  let x = symbol "x" (Ty_bitv 32) in
  let e = Expr.cvtop (Ty_bitv 32) (Zero_extend 0) x in
  check e x

let test_string_to_code_from_code () =
  let open Infix in
  let s = symbol "s" Ty_str in
  let e =
    Expr.cvtop Ty_int String_to_code (Expr.cvtop Ty_str String_from_code s)
  in
  check e s

let test_simplify_normalize =
  [ Alcotest.test_case "test_simplify_reinterpret_int" `Quick
      test_simplify_reinterpret_int
  ; Alcotest.test_case "test_str_contains_empty_rhs" `Quick
      test_str_contains_empty_rhs
  ; Alcotest.test_case "test_str_prefix_empty_rhs" `Quick
      test_str_prefix_empty_rhs
  ; Alcotest.test_case "test_str_suffix_empty_rhs" `Quick
      test_str_suffix_empty_rhs
  ; Alcotest.test_case "test_and_true_rhs" `Quick test_and_true_rhs
  ; Alcotest.test_case "test_and_false_lhs" `Quick test_and_false_lhs
  ; Alcotest.test_case "test_or_true_rhs" `Quick test_or_true_rhs
  ; Alcotest.test_case "test_or_false_rhs" `Quick test_or_false_rhs
  ; Alcotest.test_case "test_and_fold_constants" `Quick test_and_fold_constants
  ; Alcotest.test_case "test_ite_same_branches" `Quick test_ite_same_branches
  ; Alcotest.test_case "test_to_string_of_string" `Quick
      test_to_string_of_string
  ; Alcotest.test_case "test_zero_extend_0" `Quick test_zero_extend_0
  ; Alcotest.test_case "test_string_to_code_from_code" `Quick
      test_string_to_code_from_code
  ]

let test_simplify_ptr () =
  let open Infix in
  let expected = Expr.ptr 8389648l (int32 16l) in
  let ptr = Expr.ptr 8389648l (int32 0l) in
  let ptr = Expr.cvtop (Ty_bitv 64) (Zero_extend 32) ptr in
  let ptr = Expr.binop (Ty_bitv 64) Add ptr (int64 16L) in
  let real = Expr.cvtop (Ty_bitv 32) WrapI64 ptr in
  check expected real

let test_simplify_unop =
  let test_simplify_not_bool_or () =
    let open Infix in
    let ty = Ty.Ty_bool in
    let x = symbol "x" ty in
    let y = symbol "y" ty in
    let expected =
      Expr.binop ty And (Expr.unop ty Not x) (Expr.unop ty Not y)
    in
    let real = Expr.unop ty Not (Expr.binop ty Or x y) in
    check expected real
  in
  let test_simplify_not_bitv_or () =
    let open Infix in
    let ty = Ty.Ty_bitv 32 in
    let x = symbol "x" ty in
    let expected = Expr.binop ty And (int32 65535l) (Expr.unop ty Not x) in
    let real = Expr.unop ty Not (Expr.binop ty Or (int32 0xffff0000l) x) in
    check expected real
  in
  let test_simplify_not_bool_or_with_cvtops () =
    let open Infix in
    let ty = Ty.Ty_bool in
    let x = symbol "x" ty in
    let y = symbol "y" ty in
    let expected =
      Expr.binop ty And (Expr.unop ty Not x) (Expr.unop ty Not y)
    in
    let real =
      Expr.unop ty Not
        (Expr.cvtop (Ty.Ty_bitv 32) ToBool
           (Expr.cvtop (Ty.Ty_bitv 32) OfBool (Expr.binop ty Or x y)) )
    in
    check expected real
  in
  [ Alcotest.test_case "test_simplify_not_bool_or" `Quick
      test_simplify_not_bool_or
  ; Alcotest.test_case "test_simplify_not_bitv_or" `Quick
      test_simplify_not_bitv_or
  ; Alcotest.test_case "test_simplify_not_bool_or_with_cvtops" `Quick
      test_simplify_not_bool_or_with_cvtops
  ]

let test_simplify =
  [ Alcotest.test_case "test_simplify_assoc" `Quick test_simplify_assoc
  ; Alcotest.test_case "test_fp_nan_not_geffects" `Quick
      test_fp_nan_not_geffects
  ; Alcotest.test_case "test_simplify_ptr" `Quick test_simplify_ptr
  ]

let test_inline_symbol_values_empty () =
  let symbol_map = Symbol.Map.empty in
  let e =
    let ty = Ty.Ty_bitv 32 in
    Infix.symbol "x" ty
  in
  let e' = Expr.inline_symbol_values symbol_map e in
  Alcotest.(check bool) "symbol unchanged" true (e == e')

let test_inline_symbol_values_replace_one () =
  let n = Value.Bitv (Bitvector.of_int32 42l) in
  let e' =
    let x =
      let ty = Ty.Ty_bitv 32 in
      Symbol.make_const ty "x"
    in
    let symbol_map = Symbol.Map.add x n Symbol.Map.empty in
    let e = Expr.symbol x in
    Expr.inline_symbol_values symbol_map e
  in
  let n = Expr.value n in
  Alcotest.(check bool) "symbol replaced" true (e' == n)

let test_inline_symbol_values =
  [ Alcotest.test_case "test_inline_symbol_values_empty" `Quick
      test_inline_symbol_values_empty
  ; Alcotest.test_case "test_inline_symbol_values_replace_one" `Quick
      test_inline_symbol_values_replace_one
  ]

let test_printer () =
  let ty = Ty.Ty_bitv 32 in
  let x = Expr.symbol (Symbol.make_const ty "x") in
  let y = Expr.symbol (Symbol.make_const ty "y") in
  let e = Expr.binop ty Add x y in
  let serialized = Fmt.str "%a" Expr.Printer.pp_expr e in
  let parsed = Parse.Smtml.Expr.from_string serialized |> Result.get_ok in
  check e parsed

let test_printer_query () =
  let ty = Ty.Ty_bitv 32 in
  let x = Expr.symbol (Symbol.make_const ty "x") in
  let y = Expr.symbol (Symbol.make_const ty "y") in
  let e = Expr.binop ty Add x y in
  let serialized = Fmt.str "%a" Expr.Printer.pp_query [ e ] in
  let script = Parse.Smtml.Script.from_string serialized |> Result.get_ok in
  Alcotest.(check int) "printer query script length" 4 (List.length script)

let check_return_type msg (expected : Ty.t) (e : Expr.t) =
  Alcotest.(check (testable Ty.pp Ty.equal)) msg expected (Expr.return_type e)

let test_return_type_distinct_from_ty () =
  let open Infix in
  let s = symbol "s" Ty_str in
  let e = Expr.unop Ty_str Length s in
  Alcotest.(check (testable Ty.pp Ty.equal))
    "ty keeps the theory" Ty_str (Expr.ty e);
  check_return_type "return_type is int" Ty_int e

let test_return_type_string () =
  let open Infix in
  let s = symbol "s" Ty_str in
  let t = symbol "t" Ty_str in
  check_return_type "str.len" Ty_int (Expr.unop Ty_str Length s);
  check_return_type "str.to_code" Ty_int (Expr.cvtop Ty_str String_to_code s);
  check_return_type "str.from_code" Ty_str
    (Expr.cvtop Ty_str String_from_code (int 1));
  check_return_type "str.to_int" Ty_int (Expr.cvtop Ty_str String_to_int s);
  check_return_type "str.from_int" Ty_str
    (Expr.cvtop Ty_str String_from_int (int 1));
  check_return_type "str.to_float" Ty_real (Expr.cvtop Ty_str String_to_float s);
  check_return_type "str.to_re" Ty_regexp (Expr.cvtop Ty_str String_to_re s);
  check_return_type "str.contains" Ty_bool
    (Expr.binop Ty_str String_contains s t);
  check_return_type "str.prefixof" Ty_bool (Expr.binop Ty_str String_prefix s t);
  check_return_type "str.suffixof" Ty_bool (Expr.binop Ty_str String_suffix s t);
  check_return_type "str.in_re" Ty_bool
    (Expr.binop Ty_str String_in_re s (Expr.value Value.Re_all));
  check_return_type "str.last_indexof" Ty_int
    (Expr.binop Ty_str String_last_index s t);
  check_return_type "str.substr" Ty_str
    (Expr.triop Ty_str String_extract s (int 0) (int 1));
  check_return_type "str.indexof" Ty_int
    (Expr.triop Ty_str String_index s t (int 0));
  check_return_type "str.replace" Ty_str
    (Expr.triop Ty_str String_replace s t t)

let test_return_type_arithmetic () =
  let open Infix in
  let x = symbol "x" Ty_int in
  let y = symbol "y" Ty_int in
  check_return_type "int add" Ty_int (Expr.binop Ty_int Add x y);
  let bx = symbol "bx" (Ty_bitv 8) in
  let by = symbol "by" (Ty_bitv 8) in
  check_return_type "bv add" (Ty_bitv 8) (Expr.binop (Ty_bitv 8) Add bx by);
  check_return_type "extract" (Ty_bitv 16)
    (Expr.extract (symbol "w" (Ty_bitv 32)) ~high:15 ~low:0);
  check_return_type "concat" (Ty_bitv 16) (Expr.concat bx by);
  let fx = symbol "fx" (Ty_fp 32) in
  let fy = symbol "fy" (Ty_fp 32) in
  check_return_type "fp add" (Ty_fp 32) (Expr.binop (Ty_fp 32) Add fx fy)

let test_return_type_predicates () =
  let open Infix in
  let x = symbol "x" Ty_int in
  let y = symbol "y" Ty_int in
  check_return_type "int lt" Ty_bool (Expr.relop Ty_int Lt x y);
  let bx = symbol "bx" (Ty_bitv 8) in
  let by = symbol "by" (Ty_bitv 8) in
  check_return_type "bv eq" Ty_bool (Expr.relop (Ty_bitv 8) Eq bx by)

let test_return_type_cvtops () =
  let open Infix in
  let bx = symbol "bx" (Ty_bitv 32) in
  check_return_type "to_bool" Ty_bool (Expr.cvtop (Ty_bitv 32) ToBool bx);
  let r = symbol "r" Ty_real in
  check_return_type "real to_string" Ty_str (Expr.cvtop Ty_real ToString r);
  let i = symbol "i" Ty_int in
  check_return_type "reinterpret_int" Ty_real
    (Expr.cvtop Ty_real Reinterpret_int i);
  let b8 = symbol "b8" (Ty_bitv 8) in
  check_return_type "zero_extend" (Ty_bitv 32)
    (Expr.cvtop (Ty_bitv 32) (Zero_extend 24) b8);
  check_return_type "sign_extend" (Ty_bitv 32)
    (Expr.cvtop (Ty_bitv 32) (Sign_extend 24) b8)

let test_return_type_ite_naryop () =
  let open Infix in
  let c = symbol "c" Ty_bool in
  let x = symbol "x" Ty_int in
  let y = symbol "y" Ty_int in
  check_return_type "ite of relops" Ty_bool
    (Expr.triop Ty_bool Ite c (Expr.relop Ty_int Lt x y)
       (Expr.relop Ty_int Le y x) );
  let s = symbol "s" Ty_str in
  let t = symbol "t" Ty_str in
  check_return_type "str concat" Ty_str (Expr.naryop Ty_str Concat [ s; t ]);
  let b1 = symbol "b1" Ty_bool in
  let b2 = symbol "b2" Ty_bool in
  check_return_type "logand" Ty_bool (Expr.naryop Ty_bool Logand [ b1; b2 ]);
  (* [ty] used to fail on an [ite] whose branches compare different sorts *)
  let bv = symbol "bv" (Ty_bitv 64) in
  Alcotest.(check (testable Ty.pp Ty.equal))
    "ty of ite of relops on different sorts" Ty_bool
    (Expr.ty
       (Expr.triop Ty_bool Ite c (Expr.relop Ty_int Lt x y)
          (Expr.relop (Ty_bitv 64) Le bv bv) ) )

let test_return_type_unary () =
  let open Infix in
  check_return_type "bool not" Ty_bool
    (Expr.unop Ty_bool Not (symbol "b" Ty_bool));
  let bx = symbol "bx" (Ty_bitv 8) in
  check_return_type "bitv not" (Ty_bitv 8) (Expr.unop (Ty_bitv 8) Not bx);
  check_return_type "int not" Ty_int (Expr.unop Ty_int Not (symbol "i" Ty_int))

let test_return_type =
  [ Alcotest.test_case "test_return_type_distinct_from_ty" `Quick
      test_return_type_distinct_from_ty
  ; Alcotest.test_case "test_return_type_string" `Quick test_return_type_string
  ; Alcotest.test_case "test_return_type_arithmetic" `Quick
      test_return_type_arithmetic
  ; Alcotest.test_case "test_return_type_predicates" `Quick
      test_return_type_predicates
  ; Alcotest.test_case "test_return_type_cvtops" `Quick test_return_type_cvtops
  ; Alcotest.test_case "test_return_type_ite_naryop" `Quick
      test_return_type_ite_naryop
  ; Alcotest.test_case "test_return_type_unary" `Quick test_return_type_unary
  ]

let test_binop_fp_min_max () =
  let open Infix in
  let ty = Ty.Ty_fp 32 in
  (* SMT-LIB [fp.min]/[fp.max] ignore a single NaN operand. *)
  check (Expr.binop ty Fp_min (float32 Float.nan) (float32 1.)) (float32 1.);
  check (Expr.binop ty Fp_max (float32 1.) (float32 Float.nan)) (float32 1.);
  (* Wasm [min]/[max] propagate NaN and order [-0.0 < +0.0]. *)
  check (Expr.binop ty Min (float32 Float.nan) (float32 1.)) (float32 Float.nan);
  check (Expr.binop ty Max (float32 1.) (float32 Float.nan)) (float32 Float.nan);
  check (Expr.binop ty Min (float32 0.) (float32 (-0.))) (float32 (-0.));
  check (Expr.binop ty Max (float32 (-0.)) (float32 0.)) (float32 0.);
  (* The sign of a zero produced by [fp.min]/[fp.max] is unspecified in
     SMT-LIB, so such an expression must not be folded to a constant. *)
  let lhs = Expr.binop ty Fp_min (float32 0.) (float32 (-0.)) in
  ( match lhs.node with
  | Binop _ -> ()
  | _ -> Alcotest.fail "fp.min(+0., -0.) must stay symbolic" );
  let rhs = Expr.binop ty Fp_max (float32 0.) (float32 (-0.)) in
  match rhs.node with
  | Binop _ -> ()
  | _ -> Alcotest.fail "fp.max(+0., -0.) must stay symbolic"

let test_binop_bvshifts () =
  let open Infix in
  let ty = Ty.Ty_bitv 32 in
  check (Expr.binop ty Bvshl (int32 1l) (int32 32l)) (int32 0l);
  check (Expr.binop ty Shl (int32 1l) (int32 32l)) (int32 1l);
  check (Expr.binop ty Bvshl (int32 1l) (int32 33l)) (int32 0l);
  check (Expr.binop ty Shl (int32 1l) (int32 33l)) (int32 2l);
  check (Expr.binop ty Bvashr (int32 Int32.min_int) (int32 32l)) (int32 (-1l));
  check
    (Expr.binop ty ShrA (int32 Int32.min_int) (int32 32l))
    (int32 Int32.min_int);
  check (Expr.binop ty Bvlshr (int32 Int32.min_int) (int32 33l)) (int32 0l);
  check
    (Expr.binop ty ShrL (int32 Int32.min_int) (int32 33l))
    (int32 0x40000000l)

let test_binop_wasm_smtlib =
  [ Alcotest.test_case "test_binop_fp_min_max" `Quick test_binop_fp_min_max
  ; Alcotest.test_case "test_binop_bvshifts" `Quick test_binop_bvshifts
  ]

let test_printer_wasm_ops () =
  let roundtrip name e =
    let serialized = Fmt.str "%a" Expr.Printer.pp_expr e in
    match Parse.Smtml.Expr.from_string serialized with
    | Ok parsed -> check e parsed
    | Error (`Msg msg) ->
      Alcotest.failf "%s: cannot parse %S: %s" name serialized msg
  in
  let b32 = Ty.Ty_bitv 32 in
  let b64 = Ty.Ty_bitv 64 in
  let f32 = Ty.Ty_fp 32 in
  let f64 = Ty.Ty_fp 64 in
  let sym ty name = Expr.symbol (Symbol.make_const ty name) in
  let c32 n = Expr.value (Bitv (Bitvector.make (Z.of_int n) 32)) in
  let c64 n = Expr.value (Bitv (Bitvector.make (Z.of_int n) 64)) in
  let x32 = sym b32 "x32" in
  let vx32 = Expr.symbol (Symbol.make_var b32 "x32") in
  let y32 = sym b32 "y32" in
  let x64 = sym b64 "x64" in
  let y64 = sym b64 "y64" in
  let fx = sym f32 "fx" in
  let fy = sym f32 "fy" in
  let gx = sym f64 "gx" in
  let gy = sym f64 "gy" in
  (* A shift amount larger than the width must keep its SMT-LIB meaning after a
     round-trip; it must not be printed as the Wasm-flavoured [i32.shl]. *)
  roundtrip "bvshl" (Expr.binop b32 Bvshl x32 (c32 33));
  roundtrip "bvlshr" (Expr.binop b32 Bvlshr y32 (c32 33));
  roundtrip "bvashr" (Expr.binop b64 Bvashr x64 (c64 65));
  roundtrip "bvshl64" (Expr.binop b64 Bvshl y64 x64);
  roundtrip "fp.min" (Expr.binop f32 Fp_min fx fy);
  roundtrip "fp.max" (Expr.binop f32 Fp_max fy fx);
  roundtrip "fp.min64" (Expr.binop f64 Fp_min gx gy);
  roundtrip "fp.max64" (Expr.binop f64 Fp_max gy gx);
  (* Operators emitted by the printer but previously missing from the lexer. *)
  let p = sym Ty_bool "p" in
  let q = sym Ty_bool "q" in
  roundtrip "implies" (Expr.binop Ty_bool Implies p q);
  roundtrip "implies identifier" (sym Ty_bool "implies");
  roundtrip "forall identifier" (sym Ty_bool "forall");
  roundtrip "exists identifier" (sym Ty_bool "exists");
  roundtrip "i32.ctz" (Expr.unop b32 Ctz x32);
  roundtrip "i64.ctz" (Expr.unop b64 Ctz x64);
  roundtrip "f32.isNormal" (Expr.unop f32 Is_normal fx);
  roundtrip "f32.isSubnormal" (Expr.unop f32 Is_subnormal fx);
  roundtrip "f32.isNegative" (Expr.unop f32 Is_negative fx);
  roundtrip "f32.isPositive" (Expr.unop f32 Is_positive fx);
  roundtrip "f32.isInfinite" (Expr.unop f32 Is_infinite fx);
  roundtrip "f32.isZero" (Expr.unop f32 Is_zero fx);
  roundtrip "f64.isNormal" (Expr.unop f64 Is_normal gx);
  roundtrip "f64.isZero" (Expr.unop f64 Is_zero gx);
  roundtrip "forall" (Expr.forall [ vx32 ] (Expr.relop b32 Lt vx32 y32));
  roundtrip "exists" (Expr.exists [ vx32 ] (Expr.relop b32 Lt vx32 y32));
  let shadow32 = Expr.symbol (Symbol.make_var b32 "shadow") in
  let shadow64 = Expr.symbol (Symbol.make_var b64 "shadow") in
  roundtrip "nested binder shadowing"
    (Expr.forall [ shadow32 ]
       (Expr.exists [ shadow64 ] (Expr.relop b64 Lt shadow64 (c64 0))) );
  ( match Parse.Smtml.Expr.from_string "(foo true false)" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "unknown operator should be rejected" );
  match
    Parse.Smtml.Expr.from_string
      "(let-const p bool)(let-const q bool)(implies p q)"
  with
  | Ok _ -> ()
  | Error (`Msg msg) -> Alcotest.failf "implies should parse: %s" msg

let test_rewrite_quantifier () =
  let rewrite script_src =
    match Parse.Smtml.Script.from_string script_src with
    | Error (`Msg msg) -> Alcotest.failf "cannot parse %S: %s" script_src msg
    | Ok script -> Rewrite.rewrite script
  in
  let assert_binder expected_binder script_src =
    match rewrite script_src with
    | [ Ast.Assert e ] -> (
      match Expr.view e with
      | Expr.Binder (binder, vars, _body) ->
        Alcotest.(check bool)
          "binder kind" true
          (Binder.equal binder expected_binder);
        List.iter
          (fun var ->
            match Expr.view var with
            | Expr.Symbol s ->
              Alcotest.(check bool)
                "binder var is typed" false
                (Ty.equal Ty.Ty_none (Symbol.type_of s))
            | _ -> Alcotest.failf "binder var is not a symbol: %a" Expr.pp var )
          vars
      | _ -> Alcotest.failf "expected binder, got: %a" Expr.pp e )
    | cmds ->
      Alcotest.failf "expected a single assert, got %d commands"
        (List.length cmds)
  in
  assert_binder Binder.Forall "(assert (forall ((x i32)) (= x x)))";
  assert_binder Binder.Exists "(assert (exists ((x i32)) (= x x)))";
  assert_binder Binder.Forall
    "(assert (forall ((x i32)) (exists ((x i64)) (= x x))))"

let () =
  Alcotest.run "Expression unit tests"
    [ ("test_hc", [ Alcotest.test_case "test_hc" `Quick test_hc ])
    ; ("test_unop", test_unop)
    ; ("test_binop", test_binop)
    ; ("test_binop_wasm_smtlib", test_binop_wasm_smtlib)
    ; ("test_relop", test_relop)
    ; ("test_triop", test_triop)
    ; ("test_cvtop", test_cvtop)
    ; ("test_naryop", test_naryop)
    ; ("test_simplify", test_simplify)
    ; ("test_simplify_extract", test_simplify_extract)
    ; ("test_simplify_concat", test_simplify_concat)
    ; ("test_simplify_unop", test_simplify_unop)
    ; ("test_simplify_normalize", test_simplify_normalize)
    ; ("test_inline_symbol_values", test_inline_symbol_values)
    ; ("test_printer", [ Alcotest.test_case "test_printer" `Quick test_printer ])
    ; ( "test_printer_query"
      , [ Alcotest.test_case "test_printer_query" `Quick test_printer_query ] )
    ; ( "test_printer_wasm_ops"
      , [ Alcotest.test_case "test_printer_wasm_ops" `Quick
            test_printer_wasm_ops
        ] )
    ; ( "test_rewrite_quantifier"
      , [ Alcotest.test_case "test_rewrite_quantifier" `Quick
            test_rewrite_quantifier
        ] )
    ; ("test_return_type", test_return_type)
    ]
