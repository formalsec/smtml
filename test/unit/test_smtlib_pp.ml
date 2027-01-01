(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let pp_expr e = Fmt.str "%a" Expr.Smtlib.pp e

let check_expr name expected e =
  Alcotest.(check string) name expected (pp_expr e)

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

let test_app_pp () =
  let x = Expr.symbol @@ Symbol.make_const Ty_int "x" in
  let y = Expr.symbol @@ Symbol.make_const Ty_int "y" in
  let f = Symbol.make_const Ty_int "f" in
  check_expr "app one arg" "(f x)" (Expr.app f [ x ]);
  check_expr "app two args" "(f x y)" (Expr.app f [ x; y ]);
  check_expr "app no args" "(f)" (Expr.app f [])

let test_bitv_pp () =
  let check name expected v w =
    Alcotest.(check string)
      name expected
      (Fmt.str "%a" Value.Smtlib.pp
         (Value.Bitv (Bitvector.make (Z.of_int v) w)) )
  in
  check "bitv 1 width 8" "#x01" 1 8;
  check "bitv 0 width 8" "#x00" 0 8;
  check "bitv 255 width 8" "#xff" 255 8;
  check "bitv 1 width 12" "#x001" 1 12;
  check "bitv 3 width 5 (binary)" "#b00011" 3 5;
  check "bitv 0 width 0" "(_ bv0 0)" 0 0;
  (* The printed form must reparse to the same value at the same width:
     zero-padding a hex literal adds leading zero bits, which changes
     neither. *)
  let check_roundtrip v w =
    let orig = Bitvector.make (Z.of_int v) w in
    let printed = Fmt.str "%a" Value.Smtlib.pp (Value.Bitv orig) in
    match
      Parse.Smtlib.from_string ("(assert (= " ^ printed ^ " " ^ printed ^ "))")
    with
    | Ok
        [ Ast.Assert { node = Relop (_, Eq, { node = Val (Bitv b); _ }, _); _ }
        ] ->
      Alcotest.(check int)
        (Fmt.str "roundtrip width of %s" printed)
        w (Bitvector.numbits b);
      Alcotest.(check bool)
        (Fmt.str "roundtrip value of %s" printed)
        true
        (Z.equal (Bitvector.view b) (Bitvector.view orig))
    | Ok _ -> Alcotest.failf "unexpected parse shape for %s" printed
    | Error (`Msg m) -> Alcotest.failf "reparse of %s failed: %s" printed m
  in
  List.iter
    (fun (v, w) -> check_roundtrip v w)
    [ (1, 8); (0, 8); (255, 8); (1, 12); (4095, 12); (3, 5); (1, 1); (0, 0) ]

let test_fp_pp () =
  let check name expected v =
    Alcotest.(check string) name expected (Fmt.str "%a" Value.Smtlib.pp v)
  in
  check "f32 1.5"
    ("(fp #b0 #b01111111 #b1" ^ String.make 22 '0' ^ ")")
    (Value.Num (F32 (Int32.bits_of_float 1.5)));
  check "f64 -0.25"
    ("(fp #b1 #b01111111101 #b" ^ String.make 52 '0' ^ ")")
    (Value.Num (F64 (Int64.bits_of_float (-0.25))))

let test_fp_ops_pp () =
  let a = Expr.symbol @@ Symbol.make_const (Ty_fp 64) "a" in
  check_expr "fp.rem" "(fp.rem a a)" (Expr.raw_binop (Ty_fp 64) Rem a a);
  check_expr "fp.lt" "(fp.lt a a)" (Expr.raw_relop (Ty_fp 64) Lt a a);
  check_expr "fp.leq" "(fp.leq a a)" (Expr.raw_relop (Ty_fp 64) Le a a)

let test_div_pp () =
  let x = Expr.symbol @@ Symbol.make_const Ty_int "x" in
  let y = Expr.symbol @@ Symbol.make_const Ty_int "y" in
  let r = Expr.symbol @@ Symbol.make_const Ty_real "r" in
  let s = Expr.symbol @@ Symbol.make_const Ty_real "s" in
  check_expr "int div" "(div x y)" (Expr.raw_binop Ty_int Div x y);
  check_expr "real div" "(/ r s)" (Expr.raw_binop Ty_real Div r s)

let test_str_pp () =
  let check name expected v =
    Alcotest.(check string) name expected (Fmt.str "%a" Value.Smtlib.pp v)
  in
  check "string plain" "\"plain\"" (Value.Str "plain");
  check "string quote" "\"a\"\"b\"" (Value.Str "a\"b")

let test_bv_ops_pp () =
  let b = Expr.symbol @@ Symbol.make_const (Ty_bitv 8) "b" in
  check_expr "extract" "((_ extract 3 0) b)" (Expr.raw_extract b ~high:3 ~low:0);
  check_expr "concat" "(concat b b)" (Expr.raw_concat b b);
  check_expr "zero_extend" "((_ zero_extend 8) b)"
    (Expr.raw_cvtop (Ty_bitv 16) (Zero_extend 8) b);
  check_expr "sign_extend" "((_ sign_extend 8) b)"
    (Expr.raw_cvtop (Ty_bitv 16) (Sign_extend 8) b)

let test_binder_pp () =
  let x = Expr.symbol @@ Symbol.make_const Ty_int "x" in
  let one = Expr.value (Value.Int Z.one) in
  let zero = Expr.value (Value.Int Z.zero) in
  check_expr "forall" "(forall ((x Int)) (< 0 x))"
    (Expr.forall [ x ] (Expr.raw_relop Ty_int Lt zero x));
  check_expr "exists" "(exists ((x Int)) (< 0 x))"
    (Expr.exists [ x ] (Expr.raw_relop Ty_int Lt zero x));
  let binding = Expr.app (Symbol.make_const Ty_int "x") [ one ] in
  check_expr "let" "(let ((x 1)) (= x 1))"
    (Expr.let_in [ binding ] (Expr.raw_relop Ty_int Eq x one));
  match Parse.Smtlib.from_string "(assert (forall ((x Int)) (> x 0)))" with
  | Ok [ Ast.Assert e ] ->
    check_expr "parsed forall" "(forall ((x Int)) (< 0 x))" e
  | _ -> Alcotest.fail "expected a single assert with a forall"

let test_parser_accepts_ops () =
  let check_ok name s =
    match Parse.Smtlib.from_string s with
    | Ok _ -> ()
    | Error (`Msg m) -> Alcotest.failf "%s: unexpected parse error: %s" name m
  in
  check_ok "sign_extend"
    "(declare-const b (_ BitVec 8))\n(assert (= ((_ sign_extend 8) b) b))";
  check_ok "bvsdiv"
    "(declare-const b (_ BitVec 8))\n(assert (= (bvsdiv b b) b))";
  check_ok "bvsrem"
    "(declare-const b (_ BitVec 8))\n(assert (= (bvsrem b b) b))";
  check_ok "div" "(declare-const x Int)\n(assert (= (div x 2) x))";
  check_ok "str.to_real"
    "(declare-const s String)\n(assert (= (str.to_real s) 1.0))";
  check_ok "fp.rem"
    "(declare-const a (_ FloatingPoint 11 53))\n(assert (= (fp.rem a a) a))";
  check_ok "fp.lt"
    "(declare-const a (_ FloatingPoint 11 53))\n(assert (fp.lt a a))";
  Alcotest.(check int)
    "diagnostics accepts sign_extend" 0
    (List.length
       (Parse.Smtlib.diagnostics
          "(declare-const b (_ BitVec 8))\n(assert (= ((_ sign_extend 8) b) b))" ) )

let test_model_to_smtlib () =
  let tbl = Hashtbl.create 16 in
  List.iter
    (fun (s, v) -> Hashtbl.replace tbl s v)
    [ (Symbol.make_const Ty_int "x", Value.Int Z.one)
    ; (Symbol.make_const Ty_bool "z", Value.True)
    ];
  Alcotest.(check string)
    "model to_smtlib_string"
    "(model\n  (define-fun x () Int 1)\n  (define-fun z () Bool true))"
    (Model.to_smtlib_string tbl)

let tests =
  [ ( "smtlib_pp"
    , [ Alcotest.test_case "test_smtlib_pp" `Quick test_smtlib_pp
      ; Alcotest.test_case "app" `Quick test_app_pp
      ; Alcotest.test_case "bitv literals" `Quick test_bitv_pp
      ; Alcotest.test_case "fp literals" `Quick test_fp_pp
      ; Alcotest.test_case "fp operators" `Quick test_fp_ops_pp
      ; Alcotest.test_case "div" `Quick test_div_pp
      ; Alcotest.test_case "string literals" `Quick test_str_pp
      ; Alcotest.test_case "bv operators" `Quick test_bv_ops_pp
      ; Alcotest.test_case "binders" `Quick test_binder_pp
      ; Alcotest.test_case "parser accepts printed ops" `Quick
          test_parser_accepts_ops
      ; Alcotest.test_case "model" `Quick test_model_to_smtlib
      ] )
  ]
