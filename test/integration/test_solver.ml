(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

module Make (M : Mappings_intf.S_with_fresh) = struct
  open Smtml_test.Test_harness
  module Cached = Solver.Cached (M)

  let with_solver f () =
    let module Mappings : Mappings_intf.S = M.Fresh.Make () in
    let solver_module =
      (module Smtml.Solver.Incremental (Mappings) : Solver_intf.S)
    in
    f solver_module

  let test_default_params _solver_module =
    Alcotest.(check int)
      "default timeout"
      Int32.(to_int max_int)
      (Params.default_value Timeout);
    Alcotest.(check bool) "default model" true (Params.default_value Model);
    Alcotest.(check bool)
      "default unsat_core" false
      (Params.default_value Unsat_core);
    Alcotest.(check bool)
      "default ematching" true
      (Params.default_value Ematching);
    Alcotest.(check int)
      "default random_seed" 0
      (Params.default_value Random_seed)

  let test_solver_params solver_module =
    let module Solver = (val solver_module : Solver_intf.S) in
    let params =
      Params.(
        default () $ (Timeout, 900) $ (Model, false) $ (Unsat_core, true)
        $ (Ematching, false) $ (Parallel, true) $ (Num_threads, 1)
        $ (Debug, false) $ (Random_seed, 1227) )
    in
    Alcotest.(check bool)
      "params unsat_core" true
      (Params.get params Unsat_core);
    let _ : Solver.t = Solver.create ~params () in
    ()

  let test_params =
    ( "test_params"
    , [ Alcotest.test_case "test_default_params" `Quick
          (with_solver test_default_params)
      ; Alcotest.test_case "test_solver_params" `Quick
          (with_solver test_solver_params)
      ] )

  let test_cache_hits _solver_module =
    let solver = Cached.create ~logic:LIA () in
    let x = Infix.symbol "x" Ty_int in
    let c = Infix.(Int.(int 0 <= x)) in
    let get_stat key =
      let stats = Cached.get_statistics solver in
      let stat = Statistics.Map.find_opt key stats in
      match stat with
      | Some (`Int s) -> s
      | _ -> Alcotest.failf "%s should exist and be an int in stats" key
    in
    Alcotest.(check int) "cache hits initial" 0 (get_stat "cache hits");
    assert_sat (Cached.check_set solver @@ Expr.Set.singleton c);
    assert_sat (Cached.check_set solver @@ Expr.Set.singleton c);
    assert_sat (Cached.check_set solver @@ Expr.Set.singleton c);
    Alcotest.(check int) "cache misses" 1 (get_stat "cache misses");
    Alcotest.(check int) "cache hits" 2 (get_stat "cache hits")

  let test_cache_get_model _solver_module =
    let open Infix in
    let solver = Cached.create ~logic:LIA () in
    let x = symbol "x" Ty_int in
    let set = Expr.Set.of_list Int.[ int 0 <= x; x < int 10 ] in
    Alcotest.(check bool)
      "cache get model"
      ( match Cached.get_sat_model solver set with
      | `Model _ -> true
      | `Unsat | `Unknown -> false )
      true

  let test_cached =
    ( "test_cached"
    , [ Alcotest.test_case "test_cache_hits" `Quick
          (with_solver test_cache_hits)
      ; Alcotest.test_case "test_cache_get_model" `Quick
          (with_solver test_cache_get_model)
      ] )

  let test_lia_0 solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:LIA () in
    let symbol_x = Symbol.("x" @: Ty_int) in
    let x = Expr.symbol symbol_x in
    assert_sat ~f:"test" (Solver.check solver []);

    Solver.push solver;
    Solver.add solver Int.[ int 0 <= x ];
    assert_sat (Solver.check solver []);
    check (Solver.get_value solver x) (int 0);
    Solver.pop solver 1;

    Solver.push solver;
    Solver.add solver [ x = int 3 ];
    assert_sat ~f:"test" (Solver.check solver []);
    check (Solver.get_value solver Int.(x * x)) (int 9);
    Solver.pop solver 1;

    Solver.push solver;
    Solver.add solver Int.[ int 0 <= x || x < int 0 ];
    assert_sat ~f:"test" (Solver.check solver []);
    let model = Solver.model ~symbols:[ symbol_x ] solver in
    let val_x = Option.bind model (fun m -> Model.evaluate m symbol_x) in
    Alcotest.(check bool) "x has value" true (Option.is_some val_x);
    Solver.pop solver 1;

    Solver.add solver [ x = int 5 ];
    assert_sat (Solver.check solver []);
    let model = Solver.model solver in
    let val_x = Option.bind model (fun m -> Model.evaluate m symbol_x) in
    Alcotest.(check bool)
      "x = 5"
      ( match val_x with
      | Some v -> Value.equal v (Int (Z.of_int 5))
      | None -> false )
      true

  let test_distinct solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:LIA () in
    let x = const Types.int "x" in
    let y = const Types.int "y" in
    let z = const Types.int "z" in
    Solver.add solver [ (Bool.distinct [ x; y; z ] :> Expr.t) ];
    Solver.add solver [ (Bool.eq x (Int.v (Z.of_int 1)) :> Expr.t) ];
    Solver.add solver [ (Bool.eq y (Int.v (Z.of_int 1)) :> Expr.t) ];
    assert_unsat ~f:"test_distinct_unsat" (Solver.check solver []);
    Solver.reset solver;
    let x = const Types.int "x" in
    let y = const Types.int "y" in
    let z = const Types.int "z" in
    Solver.add solver [ (Bool.distinct [ x; y; z ] :> Expr.t) ];
    Solver.add solver [ (Bool.eq x (Int.v (Z.of_int 1)) :> Expr.t) ];
    Solver.add solver [ (Bool.eq y (Int.v (Z.of_int 2)) :> Expr.t) ];
    Solver.add solver [ (Bool.eq z (Int.v (Z.of_int 3)) :> Expr.t) ];
    assert_sat ~f:"test_distinct_sat" (Solver.check solver [])

  let test_lia_1 solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:QF_LIA () in
    let a = symbol "a" Ty_int in
    Solver.add solver Int.[ a + int 1 = int 2 => ((a * int 2) + int 2 = int 4) ];
    assert_sat ~f:"test_lia" (Solver.check solver [])

  let test_exp_large _solver_module =
    let open Infix in
    let module Solver = (val _solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:QF_LIA () in
    let pow = Expr.binop Ty_int Pow (int 10) (int 100) in
    Solver.add solver [ Expr.relop Ty_int Le pow (int 0) ];
    assert_unsat ~f:"exp 10^100 <= 0" (Solver.check solver [])

  let test_int_mod solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_LIA () in
    let x = const Types.int "mod_x" in
    let y = const Types.int "mod_y" in
    let res = Int.mod_ x y in
    Solver.add solver
      [ (Bool.eq x (Int.v (Z.of_int (-7))) :> Expr.t)
      ; (Bool.eq y (Int.v (Z.of_int 3)) :> Expr.t)
      ; (Bool.eq res (Int.v (Z.of_int 2)) :> Expr.t)
      ];
    assert_sat ~f:"test_int_mod" (Solver.check solver []);
    Solver.add solver [ (Bool.eq res (Int.v (Z.of_int (-1))) :> Expr.t) ];
    assert_unsat ~f:"test_int_mod_inconsistent" (Solver.check solver [])

  let test_lia =
    ( "test_lia"
    , [ Alcotest.test_case "test_lia_0" `Quick (with_solver test_lia_0)
      ; Alcotest.test_case "test_lia_1" `Quick (with_solver test_lia_1)
      ; Alcotest.test_case "test_distinct" `Quick (with_solver test_distinct)
      ; Alcotest.test_case "test_exp_large" `Quick (with_solver test_exp_large)
      ; Alcotest.test_case "test_int_mod" `Quick (with_solver test_int_mod)
      ] )

  let test_lra =
    ( "test_lra"
    , [ Alcotest.test_case "test_lra" `Quick
          (with_solver (fun solver_module ->
             let module Solver = (val solver_module : Solver_intf.S) in
             let solver = Solver.create () in
             assert_sat ~f:"test_lra"
               (let x = Expr.symbol Symbol.("x" @: Ty_real) in
                let y = Expr.symbol Symbol.("y" @: Ty_real) in
                let c0 = Expr.relop Ty_bool Eq x y in
                let c1 =
                  Expr.relop Ty_bool Eq
                    (Expr.cvtop Ty_real ToString x)
                    (Expr.cvtop Ty_real ToString y)
                in
                Solver.check solver [ c0; c1 ] ) ) )
      ] )

  let test_bv_8 solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in
    let ty = Ty.Ty_bitv 8 in
    let x = symbol "h" ty in
    Solver.add solver
      [ Expr.relop ty Lt (int8 0) x; Expr.relop ty Lt x (int8 2) ];
    assert_sat ~f:"test_bv_8" (Solver.check solver []);
    check (Solver.get_value solver x) (int8 1)

  let test_bv_32 solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in
    let ty = Ty.Ty_bitv 32 in
    let x = symbol "x" ty in
    let y = symbol "y" ty in
    let z = symbol "z" ty in
    let w = symbol "w" ty in
    Solver.add solver
      [ Expr.relop ty Lt (int32 0l) x && Expr.relop ty Lt w (int32 5l)
      ; Expr.relop ty Lt x y && Expr.relop ty Lt y z && Expr.relop ty Lt z w
      ];
    assert_sat ~f:"test_bv_32" (Solver.check solver []);
    Alcotest.(check bool)
      "model exists"
      (match Solver.model solver with None -> false | Some _m -> true)
      true

  let test_arbitrary_bv solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in
    for i = 1 to 64 do
      let ty = Ty.Ty_bitv i in
      let x = symbol ("x" ^ string_of_int i) ty in
      Solver.add solver
        [ Expr.relop ty Eq x (Expr.value (Bitv (Bitvector.make (Z.of_int i) i)))
        ]
    done;
    assert_sat ~f:"test_arbitrary_bv" (Solver.check solver [])

  let test_bv_rotate solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in
    let x = const Types.bitv8 "rotate_x" in
    let input = Bitv8.of_int 0x36 in
    let rotated_left = Bitv8.rotate_left 3 x in
    let rotated_right = Bitv8.rotate_right 3 x in
    Solver.add solver
      [ (Bool.eq x input :> Expr.t)
      ; (Bool.eq rotated_left (Bitv8.of_int 0xB1) :> Expr.t)
      ; (Bool.eq rotated_right (Bitv8.of_int 0xC6) :> Expr.t)
      ];
    assert_sat ~f:"test_bv_rotate" (Solver.check solver []);
    Solver.add solver [ (Bool.eq rotated_left (Bitv8.of_int 0xB0) :> Expr.t) ];
    assert_unsat ~f:"test_bv_rotate_inconsistent" (Solver.check solver [])

  let test_bv_ext_rotate solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in
    let x = const Types.bitv8 "ext_rotate_x" in
    let shift = const Types.bitv8 "ext_rotate_shift" in
    let rotated_left = Bitv8.ext_rotate_left x shift in
    let rotated_right = Bitv8.ext_rotate_right x shift in
    Solver.add solver
      [ (Bool.eq x (Bitv8.of_int 0x36) :> Expr.t)
      ; (Bool.eq shift (Bitv8.of_int 3) :> Expr.t)
      ; (Bool.eq rotated_left (Bitv8.of_int 0xB1) :> Expr.t)
      ; (Bool.eq rotated_right (Bitv8.of_int 0xC6) :> Expr.t)
      ];
    assert_sat ~f:"test_bv_ext_rotate" (Solver.check solver []);
    Solver.add solver [ (Bool.eq rotated_right (Bitv8.of_int 0xC7) :> Expr.t) ];
    assert_unsat ~f:"test_bv_ext_rotate_inconsistent" (Solver.check solver [])

  let test_bv_smod solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in
    let x = const Types.bitv32 "smod_x" in
    let y = const Types.bitv32 "smod_y" in
    let res = Bitv32.smod x y in
    Solver.add solver
      [ (Bool.eq x (Bitv32.of_int 7) :> Expr.t)
      ; (Bool.eq y (Bitv32.of_int (-3)) :> Expr.t)
      ; (Bool.eq res (Bitv32.of_int (-2)) :> Expr.t)
      ];
    assert_sat ~f:"test_bv_smod" (Solver.check solver []);
    Solver.add solver [ (Bool.eq res (Bitv32.of_int 1) :> Expr.t) ];
    assert_unsat ~f:"test_bv_smod_inconsistent" (Solver.check solver [])

  let test_bv =
    ( "test_bv"
    , [ Alcotest.test_case "test_bv_8" `Quick (with_solver test_bv_8)
      ; Alcotest.test_case "test_bv_32" `Quick (with_solver test_bv_32)
      ; Alcotest.test_case "test_arbitrary_bv" `Quick
          (with_solver test_arbitrary_bv)
      ; Alcotest.test_case "test_bv_rotate" `Quick (with_solver test_bv_rotate)
      ; Alcotest.test_case "test_smod" `Quick (with_solver test_bv_smod)
      ] )

  let test_array_select_store solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_ABV () in
    let elem_ty = Ty.Ty_bitv 8 in
    let idx_ty = Ty.Ty_bitv 8 in
    let arr_ty = Ty.Ty_array (idx_ty, elem_ty) in
    let a = symbol "a" arr_ty in
    let i = symbol "i" idx_ty in
    let v = symbol "v" elem_ty in
    let store = Expr.triop arr_ty Store a i v in
    let select = Expr.binop elem_ty Select store i in
    Solver.add solver [ Expr.relop elem_ty Ne select v ];
    (* select (store(a, i, v), i) <> v *)
    assert_unsat ~f:"test_array_select_store" (Solver.check solver [])

  let test_array_frame_axiom solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_ABV () in
    let elem_ty = Ty.Ty_bitv 8 in
    let idx_ty = Ty.Ty_bitv 8 in
    let arr_ty = Ty.Ty_array (idx_ty, elem_ty) in
    let a = symbol "a" arr_ty in
    let store = Expr.triop arr_ty Store a (int8 0) (int8 42) in
    let select_after = Expr.binop elem_ty Select store (int8 1) in
    let select_before = Expr.binop elem_ty Select a (int8 1) in
    (* select (store(a, 0, 42), 1) <> select (a, 1) *)
    Solver.add solver [ Expr.relop elem_ty Ne select_after select_before ];
    assert_unsat ~f:"test_array_frame_axiom" (Solver.check solver [])

  let test_array_eq solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_ABV () in
    let arr_ty = Ty.Ty_array (Ty_bitv 8, Ty_bitv 8) in
    let a = symbol "a" arr_ty in
    let i = symbol "i" (Ty_bitv 8) in
    let select = Expr.binop (Ty_bitv 8) Select a i in
    let store = Expr.triop arr_ty Store a i select in
    (* a <> store(a, i, select(a, i)) *)
    Solver.add solver [ Expr.relop arr_ty Ne store a ];
    assert_unsat ~f:"test_array_eq" (Solver.check solver [])

  let test_array =
    ( "test_array"
    , [ Alcotest.test_case "test_array_select_store" `Quick
          (with_solver test_array_select_store)
      ; Alcotest.test_case "test_array_frame_axiom" `Quick
          (with_solver test_array_frame_axiom)
      ; Alcotest.test_case "test_array_eq" `Quick (with_solver test_array_eq)
      ] )

  let test_array_get_value solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:QF_ABV () in
    let arr_ty = Ty.Ty_array (Ty_bitv 8, Ty_bitv 8) in
    let a = symbol "a" arr_ty in
    (* select(a, i) = 42 *)
    Solver.add solver
      [ Expr.relop (Ty_bitv 8) Eq
          (Expr.binop (Ty_bitv 8) Select a (int8 1))
          (int8 42)
      ];
    assert_sat ~f:"test_array_get_value" (Solver.check solver []);
    match Expr.view (Solver.get_value solver a) with
    | Val (Array { default; entries; _ } as arr_v) ->
      Alcotest.(check bool)
        "array type" true
        (Ty.equal (Value.type_of arr_v) arr_ty);
      let at_1 =
        Option.value ~default
          (List.assoc_opt (Value.Bitv (Bitvector.of_int8 1)) entries)
      in
      check (Expr.value at_1) (int8 42)
    | _ -> Alcotest.fail "expected an array value"

  let test_array_model =
    ( "test_array_model"
    , [ Alcotest.test_case "test_array_get_value" `Quick
          (with_solver test_array_get_value)
      ] )

  let test_array_const_symbolic solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_ABV () in
    let aty = Arrays.ty Bitv8.ty Bitv8.ty in
    let default = const Bitv8.ty "b" in
    let a = Arrays.const aty default in
    let i = const Bitv8.ty "i" in
    let j = const Bitv8.ty "j" in
    Solver.add solver
      [ (Bitv8.eq (Arrays.select a i) (Bitv8.of_int 42) :> Expr.t) ];
    assert_sat ~f:"test_array_const_symbolic" (Solver.check solver []);
    Solver.add solver
      [ (Bitv8.eq (Arrays.select a j) (Bitv8.of_int 43) :> Expr.t) ];
    assert_unsat ~f:"test_array_const_symbolic" (Solver.check solver [])

  let test_array_const =
    ( "test_array_const"
    , [ Alcotest.test_case "test_array_const_symbolic" `Quick
          (with_solver test_array_const_symbolic)
      ] )

  let test_fp_get_value32 solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:QF_BVFP () in
    let ty = Ty.Ty_fp 32 in
    let x = symbol "x" ty in
    let const = float32 50.0 in
    Solver.add solver [ Expr.relop ty Eq x const ];
    assert_sat ~f:"test_fp_get_value32" (Solver.check solver []);
    check (Solver.get_value solver x) const

  let test_fp_get_value64 solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:QF_BVFP () in
    let ty = Ty.Ty_fp 64 in
    let x = symbol "x" ty in
    let const = float64 50.0 in
    Solver.add solver [ Expr.relop ty Eq x const ];
    assert_sat ~f:"test_fp_get_value64" (Solver.check solver []);
    check (Solver.get_value solver x) const

  let test_fp_sqrt solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:QF_BVFP () in
    let ty = Ty.Ty_fp 32 in
    let x = symbol "x" ty in
    Solver.add solver [ Expr.relop ty Eq x (float32 4.0) ];
    Solver.add solver [ Expr.relop ty Eq (Expr.unop ty Sqrt x) (float32 2.0) ];
    assert_sat ~f:"test_fp_sqrt" (Solver.check solver []);
    check (Solver.get_value solver x) (float32 4.0)

  let test_fp_copysign32 solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:QF_BVFP () in
    let ty = Ty.Ty_fp 32 in
    let x = symbol "x" ty in
    let y = symbol "y" ty in
    Solver.add solver
      [ Expr.relop ty Lt (float32 0.0) x && Expr.relop ty Lt y (float32 0.0)
      ; Expr.relop ty Lt (Expr.binop ty Copysign x y) (float32 0.0)
      ];
    assert_sat ~f:"test_copysign32" (Solver.check solver [])

  let test_fp_copysign64 solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~logic:QF_BVFP () in
    let ty = Ty.Ty_fp 64 in
    let x = symbol "x" ty in
    let y = symbol "y" ty in
    Solver.add solver
      [ Expr.relop ty Lt (float64 0.0) x && Expr.relop ty Lt y (float64 0.0)
      ; Expr.relop ty Lt (Expr.binop ty Copysign x y) (float64 0.0)
      ];
    assert_sat ~f:"test_copysign64" (Solver.check solver [])

  let test_to_ieee_bv solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver =
      Solver.create ~params:(Params.default ()) ~logic:Logic.QF_UFBV ()
    in
    let x = symbol "x" (Ty_fp 32) in
    let y = symbol "y" (Ty_bitv 32) in
    let converted = Expr.cvtop (Ty_bitv 32) Reinterpret_float x in
    Solver.add solver [ Expr.relop Ty_bool Eq converted y ];
    assert_sat ~f:"test_i32_of_f32" (Solver.check solver [])

  let test_fp =
    ( "test_fp"
    , [ Alcotest.test_case "test_fp_get_value32" `Quick
          (with_solver test_fp_get_value32)
      ; Alcotest.test_case "test_fp_get_value64" `Quick
          (with_solver test_fp_get_value64)
      ; Alcotest.test_case "test_fp_sqrt" `Quick (with_solver test_fp_sqrt)
      ; Alcotest.test_case "test_fp_copysign32" `Quick
          (with_solver test_fp_copysign32)
      ; Alcotest.test_case "test_fp_copysign64" `Quick
          (with_solver test_fp_copysign64)
      ; Alcotest.test_case "test_to_ieee_bv" `Quick
          (with_solver test_to_ieee_bv)
      ] )

  let test_string_length_model solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    Solver.add solver
      [ (Bool.eq (String.length s) (Int.v (Z.of_int 3)) :> Expr.t) ];
    assert_sat ~f:"test_string_length_model" (Solver.check solver []);
    let value = Solver.get_value solver (String.length s :> Expr.t) in
    Alcotest.(check bool)
      "str.len model is an Int value" true
      ( match Expr.view value with
      | Val (Int v) -> Z.equal v (Z.of_int 3)
      | _ -> false )

  let test_string =
    ( "test_string"
    , [ Alcotest.test_case "test_string_length_model" `Quick
          (with_solver test_string_length_model)
      ] )

  let test_regexp_allchar solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    let allchar = String.Re.allchar in
    Solver.add solver [ (String.in_re s allchar :> Expr.t) ];
    assert_sat ~f:"test_re_allchar" (Solver.check solver []);
    let value = Solver.get_value solver (String.length s :> Expr.t) in
    Alcotest.(check bool)
      "allchar length 1" true
      (match Expr.view value with Val (Int v) -> Z.equal Z.one v | _ -> false)

  let test_regexp_diff solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    let re_az = String.(Re.range (v "a") (v "z")) in
    let re_a = String.(to_re (v "a")) in
    let re_not_a = String.Re.diff re_az re_a in
    Solver.add solver [ (String.in_re s re_not_a :> Expr.t) ];
    assert_sat ~f:"test_re_diff" (Solver.check solver []);
    let model = Solver.model solver in
    let val_s =
      Option.bind model (fun m ->
        Model.evaluate m (Symbol.make_const Ty_str "s") )
    in
    Alcotest.(check bool)
      "re_diff: not a"
      ( match val_s with
      | Some (Str s) -> Stdlib.String.length s = 1 && s <> "a"
      | _ -> false )
      true

  let test_regexp_diff_unsat solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    let re_a = String.(to_re (v "a")) in
    let re_diff_a_a = String.Re.diff re_a re_a in
    Solver.add solver [ (String.in_re s re_diff_a_a :> Expr.t) ];
    assert_unsat ~f:"test_re_diff_unsat" (Solver.check solver [])

  let test_regexp_concat solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    let re_a = String.(to_re (v "a")) in
    let re_b = String.(to_re (v "b")) in
    let re_ab = String.Re.concat [ re_a; re_b ] in
    Solver.add solver [ (String.in_re s re_ab :> Expr.t) ];
    assert_sat ~f:"test_re_concat" (Solver.check solver []);
    let model = Solver.model solver in
    let val_s =
      Option.bind model (fun m ->
        Model.evaluate m (Symbol.make_const Ty_str "s") )
    in
    Alcotest.(check bool)
      "re_concat: 'ab'"
      (match val_s with Some (Str "ab") -> true | _ -> false)
      true

  let test_regexp_union solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    let re_a = String.(to_re (v "a")) in
    let re_b = String.(to_re (v "b")) in
    let re_a_or_b = String.Re.union [ re_a; re_b ] in
    Solver.add solver [ (String.in_re s re_a_or_b :> Expr.t) ];
    assert_sat ~f:"test_re_union" (Solver.check solver []);
    let model = Solver.model solver in
    let val_s =
      Option.bind model (fun m ->
        Model.evaluate m (Symbol.make_const Ty_str "s") )
    in
    Alcotest.(check bool)
      "re_union: 'a' or 'b'"
      (match val_s with Some (Str "a") | Some (Str "b") -> true | _ -> false)
      true

  let test_regexp_star solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    let re_a = String.(to_re (v "a")) in
    let re_a_star = String.Re.star re_a in
    Solver.add solver [ (String.in_re s re_a_star :> Expr.t) ];
    Solver.add solver
      [ (Bool.eq (String.length s) (Int.v (Z.of_int 3)) :> Expr.t) ];
    assert_sat ~f:"test_re_star" (Solver.check solver []);
    let model = Solver.model solver in
    let val_s =
      Option.bind model (fun m ->
        Model.evaluate m (Symbol.make_const Ty_str "s") )
    in
    Alcotest.(check bool)
      "re_star: 'aaa'"
      (match val_s with Some (Str "aaa") -> true | _ -> false)
      true

  let test_regexp_complex solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    let re_a = String.(to_re (v "a")) in
    let re_b = String.(to_re (v "b")) in
    let re =
      String.(
        Re.concat
          [ Re.star (Re.union [ re_a; re_b ])
          ; to_re (v "a")
          ; to_re (v "b")
          ; to_re (v "b")
          ] )
    in
    Solver.add solver [ (String.in_re s re :> Expr.t) ];
    Solver.add solver
      [ (Bool.eq (String.length s) (Int.v (Z.of_int 5)) :> Expr.t) ];
    assert_sat ~f:"test_re_complex" (Solver.check solver []);
    let model = Solver.model solver in
    let val_s =
      Option.bind model (fun m ->
        Model.evaluate m (Symbol.make_const Ty_str "s") )
    in
    Alcotest.(check bool)
      "re_complex: has suffix abb"
      ( match val_s with
      | Some (Str s) ->
        Stdlib.String.length s = 5 && Stdlib.String.ends_with s ~suffix:"abb"
      | _ -> false )
      true

  let test_regexp_unsat solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    let re_a = String.(to_re (v "a")) in
    let re_b = String.(to_re (v "b")) in
    Solver.add solver [ (String.in_re s re_a :> Expr.t) ];
    Solver.add solver [ (String.in_re s re_b :> Expr.t) ];
    assert_unsat ~f:"test_re_unsat" (Solver.check solver [])

  let test_regexp_none solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create () in
    let s = const Types.string "s" in
    Solver.add solver [ (String.(in_re s Re.none) :> Expr.t) ];
    assert_unsat ~f:"test_re_none" (Solver.check solver [])

  let test_regexp =
    ( "test_regexp"
    , [ Alcotest.test_case "test_re_allchar" `Quick
          (with_solver test_regexp_allchar)
      ; Alcotest.test_case "test_re_diff" `Quick (with_solver test_regexp_diff)
      ; Alcotest.test_case "test_re_diff_unsat" `Quick
          (with_solver test_regexp_diff_unsat)
      ; Alcotest.test_case "test_re_concat" `Quick
          (with_solver test_regexp_concat)
      ; Alcotest.test_case "test_re_union" `Quick
          (with_solver test_regexp_union)
      ; Alcotest.test_case "test_re_star" `Quick (with_solver test_regexp_star)
      ; Alcotest.test_case "test_re_complex" `Quick
          (with_solver test_regexp_complex)
      ; Alcotest.test_case "test_re_unsat" `Quick
          (with_solver test_regexp_unsat)
      ; Alcotest.test_case "test_re_none" `Quick (with_solver test_regexp_none)
      ] )

  let test_uninterpreted =
    ( "test_uninterpreted_function"
    , [ Alcotest.test_case "test_int_bool_app" `Quick
          (with_solver (fun solver_module ->
             let module Solver = (val solver_module : Solver_intf.S) in
             let solver =
               Solver.create ~params:(Params.default ()) ~logic:Logic.QF_UFBV ()
             in
             let f = Symbol.(make_const Ty_int "f") in
             let app =
               Expr.app f [ Expr.value (Int (Z.of_int 1)); Expr.value True ]
             in
             Solver.add solver
               [ Expr.relop Ty_int Eq app (Expr.value (Int (Z.of_int 2))) ];
             assert_sat ~f:"test_uninterpreted_function"
               (Solver.check solver []) ) )
      ] )

  let test_extract_bit_level solver_module =
    let open Infix in
    let module Solver = (val solver_module : Solver_intf.S) in
    let create_solver () =
      Solver.create ~params:(Params.default ()) ~logic:QF_BVFP ()
    in

    let solver1 = create_solver () in
    let x = int8 0xAF in
    let extracted = Expr.raw_extract x ~high:3 ~low:0 in
    Alcotest.(check (testable Ty.pp Ty.equal) "Result type should be 4 bits")
      (Ty.Ty_bitv 4) (Expr.ty extracted);
    Solver.add solver1
      [ Expr.raw_relop (Ty_bitv 4) Eq extracted
          (Expr.value (Bitv (Bitvector.make (Z.of_int 0xF) 4)))
      ];
    assert_sat ~f:"test_extract_low_bits" (Solver.check solver1 []);

    let solver2 = create_solver () in
    let extracted_high = Expr.raw_extract x ~high:7 ~low:4 in
    Alcotest.(check (testable Ty.pp Ty.equal) "Result type should be 4 bits")
      (Ty.Ty_bitv 4) (Expr.ty extracted_high);
    Solver.add solver2
      [ Expr.raw_relop (Ty_bitv 4) Eq extracted_high
          (Expr.value (Bitv (Bitvector.make (Z.of_int 0xA) 4)))
      ];
    assert_sat ~f:"test_extract_high_bits" (Solver.check solver2 []);

    let solver3 = create_solver () in
    let y = int8 0xAB in
    let extracted_mid = Expr.raw_extract y ~high:5 ~low:2 in
    Alcotest.(check (testable Ty.pp Ty.equal) "Result type should be 4 bits")
      (Ty.Ty_bitv 4) (Expr.ty extracted_mid);
    Solver.add solver3
      [ Expr.raw_relop (Ty_bitv 4) Eq extracted_mid
          (Expr.value (Bitv (Bitvector.make (Z.of_int 0xA) 4)))
      ];
    assert_sat ~f:"test_extract_non_aligned" (Solver.check solver3 []);

    let solver4 = create_solver () in
    let z = int32 0xFl in
    let single_bit = Expr.raw_extract z ~high:0 ~low:0 in
    Alcotest.(check (testable Ty.pp Ty.equal) "Result type should be 1 bit")
      (Ty.Ty_bitv 1) (Expr.ty single_bit);
    Solver.add solver4
      [ Expr.raw_relop (Ty_bitv 1) Eq single_bit
          (Expr.value (Bitv (Bitvector.make Z.one 1)))
      ];
    assert_sat ~f:"test_extract_single_bit" (Solver.check solver4 []);

    let solver5 = create_solver () in
    let w = int32 0xDEADBEEFl in
    let full_extract = Expr.raw_extract w ~high:31 ~low:0 in
    Alcotest.(check (testable Ty.pp Ty.equal) "Result type should be 32 bits")
      (Ty.Ty_bitv 32) (Expr.ty full_extract);
    Solver.add solver5
      [ Expr.raw_relop (Ty_bitv 32) Eq full_extract (int32 0xDEADBEEFl) ];
    assert_sat ~f:"test_extract_full_width" (Solver.check solver5 []);

    let solver6 = create_solver () in
    let sym_x = symbol "bv_x" (Ty_bitv 32) in
    Solver.add solver6 [ Expr.relop (Ty_bitv 32) Eq sym_x (int32 0x12345678l) ];
    let sym_extracted = Expr.extract sym_x ~high:15 ~low:8 in
    Solver.add solver6 [ Expr.relop (Ty_bitv 8) Eq sym_extracted (int8 0x56) ];
    assert_sat ~f:"test_extract_symbolic" (Solver.check solver6 [])

  let test_extract =
    ( "test_extract"
    , [ Alcotest.test_case "test_extract_bit_level" `Quick
          (with_solver test_extract_bit_level)
      ] )

  let test_bitv32_to_bytes solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in

    let bv_val = Bitvector.make (Z.of_int32 0xDEADBEEFl) 32 in
    let bv = Bitv32.v bv_val in

    match Bitv32.to_bytes bv with
    | [ b0; b1; b2; b3 ] ->
      let v8 i = Bitv8.v (Bitvector.make (Z.of_int i) 8) in
      Solver.add solver
        [ (Bool.eq b0 (v8 0xEF) :> Expr.t)
        ; (Bool.eq b1 (v8 0xBE) :> Expr.t)
        ; (Bool.eq b2 (v8 0xAD) :> Expr.t)
        ; (Bool.eq b3 (v8 0xDE) :> Expr.t)
        ];
      assert_sat ~f:"test_bitv32_to_bytes" (Solver.check solver [])
    | _ -> Alcotest.fail "Bitv32.to_bytes should return exactly 4 bytes"

  let test_bitv64_to_bytes solver_module =
    let open Typed in
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in

    let bv_val = Bitvector.make (Z.of_int64 0x0123456789ABCDEFL) 64 in
    let bv = Bitv64.v bv_val in

    match Bitv64.to_bytes bv with
    | [ b0; b1; b2; b3; b4; b5; b6; b7 ] ->
      let v8 i = Bitv8.v (Bitvector.make (Z.of_int i) 8) in
      Solver.add solver
        [ (Bool.eq b0 (v8 0xEF) :> Expr.t)
        ; (Bool.eq b1 (v8 0xCD) :> Expr.t)
        ; (Bool.eq b2 (v8 0xAB) :> Expr.t)
        ; (Bool.eq b3 (v8 0x89) :> Expr.t)
        ; (Bool.eq b4 (v8 0x67) :> Expr.t)
        ; (Bool.eq b5 (v8 0x45) :> Expr.t)
        ; (Bool.eq b6 (v8 0x23) :> Expr.t)
        ; (Bool.eq b7 (v8 0x01) :> Expr.t)
        ];
      assert_sat ~f:"test_bitv64_to_bytes" (Solver.check solver [])
    | _ -> Alcotest.fail "Bitv64.to_bytes should return exactly 8 bytes"

  let test_typed_api_consistency =
    ( "test_typed_api_consistency"
    , [ Alcotest.test_case "test_bitv32_to_bytes" `Quick
          (with_solver test_bitv32_to_bytes)
      ; Alcotest.test_case "test_bitv64_to_bytes" `Quick
          (with_solver test_bitv64_to_bytes)
      ] )

  (* Regression tests for the Wasm/SMT-LIB semantic fixes. *)

  let check_props solver_module f =
    let module Solver = (val solver_module : Solver_intf.S) in
    let solver = Solver.create ~params:(Params.default ()) ~logic:QF_BVFP () in
    let check_unsat name (prop : bool Typed.expr) =
      Solver.push solver;
      Solver.add solver [ (Typed.Bool.not prop :> Expr.t) ];
      assert_unsat ~f:name (Solver.check solver []);
      Solver.pop solver 1
    in
    let check_unsat_under name (guard : bool Typed.expr) (prop : bool Typed.expr)
        =
      Solver.push solver;
      Solver.add solver [ (guard :> Expr.t) ];
      Solver.push solver;
      Solver.add solver [ (Typed.Bool.not prop :> Expr.t) ];
      assert_unsat ~f:name (Solver.check solver []);
      Solver.pop solver 1;
      (* The guard must remain satisfiable on its own. *)
      assert_sat ~f:name (Solver.check solver []);
      Solver.pop solver 1
    in
    f ~check_unsat ~check_unsat_under

  (* #1127: Wasm shifts take the shift amount modulo the bit width. *)
  let test_wasm_bv_shifts solver_module =
    let eq = Expr.relop Ty_bool Eq in
    let imp g c = Expr.binop Ty_bool Or (Expr.unop Ty_bool Not g) c in
    check_props solver_module (fun ~check_unsat ~check_unsat_under:_ ->
      let props ty mask_bits width prefix =
        let mask =
          Expr.value (Bitv (Bitvector.make (Z.of_int mask_bits) width))
        in
        let wv z = Expr.value (Bitv (Bitvector.make z width)) in
        let x = Expr.symbol (Symbol.make_const ty (prefix ^ "_x")) in
        let k = Expr.symbol (Symbol.make_const ty (prefix ^ "_k")) in
        [ ( prefix ^ "_shl"
          , eq (Expr.binop ty Shl x k)
              (Expr.binop ty Shl x (Expr.binop ty And k mask)) )
        ; ( prefix ^ "_shr_s"
          , eq (Expr.binop ty ShrA x k)
              (Expr.binop ty ShrA x (Expr.binop ty And k mask)) )
        ; ( prefix ^ "_shr_u"
          , eq (Expr.binop ty ShrL x k)
              (Expr.binop ty ShrL x (Expr.binop ty And k mask)) )
        ; ( prefix ^ "_shl_width"
          , imp (eq k (wv (Z.of_int width))) (eq (Expr.binop ty Shl x k) x) )
        ; ( prefix ^ "_shr_u_width_plus_one"
          , imp
              (eq k (wv (Z.of_int (width + 1))))
              (eq (Expr.binop ty ShrL x k) (Expr.binop ty ShrL x (wv Z.one))) )
        ]
      in
      List.iter
        (fun (name, prop) -> check_unsat name (Typed.Unsafe.wrap prop))
        (props (Ty_bitv 32) 31 32 "bv32" @ props (Ty_bitv 64) 63 64 "bv64") )

  (* #1128: Wasm min/max propagate NaN and order -0.0 < +0.0, while the SMT-LIB
     fp.min/fp.max return the non-NaN operand. *)
  let test_wasm_fp_min_max solver_module =
    let open Typed in
    check_props solver_module (fun ~check_unsat ~check_unsat_under ->
      let x32 = const Types.float32 "fpmin_x32" in
      let x64 = const Types.float64 "fpmin_x64" in
      let nan32 = Float32.of_float Float.nan in
      let nan64 = Float64.of_float Float.nan in
      let z32 = Float32.of_float 0. in
      let nz32 = Float32.of_float (-0.) in
      let fp_min32t (a : Float32.t) (b : Float32.t) =
        Typed.Unsafe.wrap
          (Expr.binop (Ty.Ty_fp 32) Ty.Binop.Fp_min (a :> Expr.t) (b :> Expr.t))
      in
      let fp_max64t (a : Float64.t) (b : Float64.t) =
        Typed.Unsafe.wrap
          (Expr.binop (Ty.Ty_fp 64) Ty.Binop.Fp_max (a :> Expr.t) (b :> Expr.t))
      in
      List.iter
        (fun (name, prop) -> check_unsat name prop)
        [ ("min_nan_l", Float32.is_nan (Float32.min nan32 x32))
        ; ("min_nan_r", Float32.is_nan (Float32.min x32 nan32))
        ; ("max_nan_l", Float32.is_nan (Float32.max nan32 x32))
        ; ("max_nan_r", Float32.is_nan (Float32.max x32 nan32))
        ; ("min_nan_l64", Float64.is_nan (Float64.min nan64 x64))
        ; ("max_nan_r64", Float64.is_nan (Float64.max x64 nan64))
        ; ("min_zeros", Float32.is_negative (Float32.min z32 nz32))
        ; ("max_zeros", Float32.is_positive (Float32.max z32 nz32))
        ; ("fp_min_nan", Bool.eq (fp_min32t nan32 x32) x32)
        ; ( "fp_max_nan"
          , Bool.eq
              (fp_max64t nan64 (Float64.of_float 2.))
              (Float64.of_float 2.) )
        ];
      (* Guarded symbolic signed-zero behaviour. We cannot use [to_bv] here: in
         solvers without a native [to_ieee_bv] it is encoded as an uninterpreted
         function. *)
      check_unsat_under "min_symbolic_neg_zero"
        (Bool.and_ (Float32.is_zero x32) (Float32.is_negative x32))
        (Float32.is_negative (Float32.min z32 x32));
      check_unsat_under "max_symbolic_neg_zero"
        (Bool.and_ (Float32.is_zero x32) (Float32.is_negative x32))
        (Float32.is_positive (Float32.max z32 x32)) )

  (* #1129: copysign must copy the sign bit, including from -0.0. *)
  let test_wasm_copysign solver_module =
    let open Typed in
    check_props solver_module (fun ~check_unsat ~check_unsat_under ->
      let k32 = const Types.bitv32 "copysign_k32" in
      let k64 = const Types.bitv64 "copysign_k64" in
      let y32 = Float32.reinterpret_i32 k32 in
      let y64 = Float64.reinterpret_i64 k64 in
      let one32 = Float32.of_float 1. in
      let neg_one32 = Float32.of_float (-1.) in
      let one64 = Float64.of_float 1. in
      let neg_one64 = Float64.of_float (-1.) in
      (* Sign preservation law, restricted to operands whose sign is observable:
         SMT-LIB collapses every NaN into a single, signless value, so the law
         cannot hold on NaN (see the pinned test below). *)
      check_unsat "copysign_sign_law32"
        (Bool.or_ (Float32.is_nan y32)
           (Bool.eq
              (Float32.is_negative (Float32.copy_sign one32 y32))
              (Float32.is_negative y32) ) );
      check_unsat "copysign_sign_law64"
        (Bool.or_ (Float64.is_nan y64)
           (Bool.eq
              (Float64.is_negative (Float64.copy_sign one64 y64))
              (Float64.is_negative y64) ) );
      (* The Owi reproducer: [y] constrained to -0.0. *)
      check_unsat_under "copysign_neg_zero32"
        (Bitv32.eq k32 (Bitv32.of_int32 0x80000000l))
        (Bool.eq (Float32.copy_sign one32 y32) neg_one32);
      check_unsat_under "copysign_neg_zero64"
        (Bitv64.eq k64 (Bitv64.of_int64 0x8000000000000000L))
        (Bool.eq (Float64.copy_sign one64 y64) neg_one64);
      (* Pinned limitation: Wasm copies the sign bit of the NaN, but the SMT-LIB
         [FloatingPoint] sort has a single NaN, so the encoded result always
         takes the positive branch. Fixing this requires keeping the sign bit
         outside the floating-point value. *)
      check_unsat_under "copysign_nan_positive_branch32" (Float32.is_nan y32)
        (Bool.not (Float32.is_negative (Float32.copy_sign one32 y32)));
      check_unsat_under "copysign_nan_positive_branch64" (Float64.is_nan y64)
        (Bool.not (Float64.is_negative (Float64.copy_sign one64 y64))) )

  (* #1130: saturating truncations must follow the Wasm rules. *)
  let test_wasm_trunc_sat solver_module =
    let open Typed in
    let imp g c = Bool.or_ (Bool.not g) c in
    check_props solver_module (fun ~check_unsat ~check_unsat_under:_ ->
      let x32 = const Types.float32 "trunc_x32" in
      let x64 = const Types.float64 "trunc_x64" in
      let nan32 = Float32.is_nan x32 in
      let nan64 = Float64.is_nan x64 in
      let zero32 = Bitv32.of_int 0 in
      let zero64 = Bitv64.of_int 0 in
      let ones32 = Bitv32.of_int32 0xFFFFFFFFl in
      let ones64 = Bitv64.of_int64 0xFFFFFFFFFFFFFFFFL in
      let max32 = Bitv32.of_int32 Int32.max_int in
      let min32 = Bitv32.of_int32 Int32.min_int in
      let max64 = Bitv64.of_int64 Int64.max_int in
      let min64 = Bitv64.of_int64 Int64.min_int in
      let f32 x = Float32.of_float x in
      let f64 x = Float64.of_float x in
      let ge32 x y = Float32.le y x in
      let ge64 x y = Float64.le y x in
      List.iter
        (fun (name, prop) -> check_unsat name prop)
        [ (* NaN maps to zero for all eight variants. *)
          ( "sat32_s_nan"
          , imp nan32 (Bitv32.eq (Bitv32.trunc_sat_f32_s x32) zero32) )
        ; ( "sat32_u_nan"
          , imp nan32 (Bitv32.eq (Bitv32.trunc_sat_f32_u x32) zero32) )
        ; ( "sat32_s64_nan"
          , imp nan64 (Bitv32.eq (Bitv32.trunc_sat_f64_s x64) zero32) )
        ; ( "sat32_u64_nan"
          , imp nan64 (Bitv32.eq (Bitv32.trunc_sat_f64_u x64) zero32) )
        ; ( "sat64_s_nan"
          , imp nan32 (Bitv64.eq (Bitv64.trunc_sat_f32_s x32) zero64) )
        ; ( "sat64_u_nan"
          , imp nan32 (Bitv64.eq (Bitv64.trunc_sat_f32_u x32) zero64) )
        ; ( "sat64_s64_nan"
          , imp nan64 (Bitv64.eq (Bitv64.trunc_sat_f64_s x64) zero64) )
        ; ( "sat64_u64_nan"
          , imp nan64 (Bitv64.eq (Bitv64.trunc_sat_f64_u x64) zero64) )
          (* Signed saturation at both bounds, 32- and 64-bit targets. *)
        ; ( "sat32_s_hi"
          , imp
              (ge32 x32 (f32 0x1p31))
              (Bitv32.eq (Bitv32.trunc_sat_f32_s x32) max32) )
        ; ( "sat32_s_lo"
          , imp
              (Float32.le x32 (f32 (-0x1p31)))
              (Bitv32.eq (Bitv32.trunc_sat_f32_s x32) min32) )
        ; ( "sat32_s64_hi"
          , imp
              (ge64 x64 (f64 0x1p31))
              (Bitv32.eq (Bitv32.trunc_sat_f64_s x64) max32) )
        ; ( "sat32_s64_lo"
          , imp
              (Float64.le x64 (f64 (-0x1p31)))
              (Bitv32.eq (Bitv32.trunc_sat_f64_s x64) min32) )
        ; ( "sat64_s_hi"
          , imp
              (ge32 x32 (f32 0x1p63))
              (Bitv64.eq (Bitv64.trunc_sat_f32_s x32) max64) )
        ; ( "sat64_s64_hi"
          , imp
              (ge64 x64 (f64 0x1p63))
              (Bitv64.eq (Bitv64.trunc_sat_f64_s x64) max64) )
        ; ( "sat64_s64_lo"
          , imp
              (Float64.le x64 (f64 (-0x1p63)))
              (Bitv64.eq (Bitv64.trunc_sat_f64_s x64) min64) )
          (* Unsigned saturation at both bounds. *)
        ; ( "sat32_u_hi"
          , imp
              (ge32 x32 (f32 0x1p32))
              (Bitv32.eq (Bitv32.trunc_sat_f32_u x32) ones32) )
        ; ( "sat32_u_lo"
          , imp
              (Float32.le x32 (f32 (-1.)))
              (Bitv32.eq (Bitv32.trunc_sat_f32_u x32) zero32) )
        ; ( "sat32_u64_hi"
          , imp
              (ge64 x64 (f64 0x1p32))
              (Bitv32.eq (Bitv32.trunc_sat_f64_u x64) ones32) )
        ; ( "sat32_u64_lo"
          , imp
              (Float64.le x64 (f64 (-0.5)))
              (Bitv32.eq (Bitv32.trunc_sat_f64_u x64) zero32) )
        ; ( "sat64_u64_hi"
          , imp
              (ge64 x64 (f64 0x1p64))
              (Bitv64.eq (Bitv64.trunc_sat_f64_u x64) ones64) )
        ; ( "sat64_u64_lo"
          , imp
              (Float64.le x64 (f64 (-1.)))
              (Bitv64.eq (Bitv64.trunc_sat_f64_u x64) zero64) )
        ] )

  let test_wasm_semantics =
    ( "test_wasm_semantics"
    , [ Alcotest.test_case "test_wasm_bv_shifts" `Quick
          (with_solver test_wasm_bv_shifts)
      ; Alcotest.test_case "test_wasm_fp_min_max" `Quick
          (with_solver test_wasm_fp_min_max)
      ; Alcotest.test_case "test_wasm_copysign" `Quick
          (with_solver test_wasm_copysign)
      ; Alcotest.test_case "test_wasm_trunc_sat" `Quick
          (with_solver test_wasm_trunc_sat)
      ] )
end
