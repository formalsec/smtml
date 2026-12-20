(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let fail_error error = Alcotest.failf "%a" Solver_error.pp error

let get_ok = function Ok value -> value | Error error -> fail_error error

module Tests (M : Mappings_intf.S_with_fresh) () = struct
  module Batch = Typed.Solver.Batch (M) ()
  module Cached = Typed.Solver.Cached (M) ()
  module Incremental = Typed.Solver.Incremental (M) ()

  let test_operations (module S : Typed.Solver.S) =
    let solver = S.create () |> get_ok in
    let a = Typed.const Typed.Types.bool "a" in
    let b = Typed.const Typed.Types.bool "b" in
    let constraint_ = Typed.Bool.and_ a (Typed.Bool.not b) in
    S.add solver [ constraint_ ] |> get_ok;
    let solver_count = !S.solver_count in
    Alcotest.(check bool)
      "check is sat" true
      (match S.check solver [] |> get_ok with `Sat -> true | _ -> false);
    Alcotest.(check int)
      "solver count increases" (solver_count + 1) !S.solver_count;
    let value = S.get_value solver a |> get_ok in
    Alcotest.(check bool)
      "get_value returns a boolean value" true
      ( match Typed.view value with
      | Expr.Val (Value.True | Value.False) -> true
      | _ -> false );
    Alcotest.(check bool)
      "model is available" true
      (match S.model solver |> get_ok with Some _ -> true | None -> false);
    S.push solver |> get_ok;
    S.add solver [ Typed.Bool.not a ] |> get_ok;
    Alcotest.(check bool)
      "check is unsat under assumptions" true
      (match S.check solver [] |> get_ok with `Unsat -> true | _ -> false);
    S.pop solver 1 |> get_ok;
    Alcotest.(check bool)
      "check is sat after pop" true
      (match S.check solver [] |> get_ok with `Sat -> true | _ -> false);
    Alcotest.(check bool)
      "get_sat_model returns a model" true
      ( match S.get_sat_model solver [ constraint_ ] |> get_ok with
      | `Model _ -> true
      | _ -> false );
    let _ = S.get_statistics solver |> get_ok in
    S.reset solver |> get_ok;
    Alcotest.(check bool)
      "check is sat after reset" true
      (match S.check solver [] |> get_ok with `Sat -> true | _ -> false);
    let clone = S.clone solver |> get_ok in
    Alcotest.(check bool)
      "cloned solver is usable" true
      (match S.check clone [] |> get_ok with `Sat -> true | _ -> false)

  let test_all_modes () =
    test_operations (module Batch : Typed.Solver.S);
    test_operations (module Cached : Typed.Solver.S);
    test_operations (module Incremental : Typed.Solver.S)

  let test_fresh (module F1 : Typed.Solver.S) (module F2 : Typed.Solver.S) =
    let s1 = F1.create () |> get_ok in
    let s2 = F2.create () |> get_ok in
    let a = Typed.const Typed.Types.bool "a" in
    F1.add s1 [ a ] |> get_ok;
    F2.add s2 [ Typed.Bool.not a ] |> get_ok;
    Alcotest.(check bool)
      "fresh solver 1 is sat" true
      (match F1.check s1 [] |> get_ok with `Sat -> true | _ -> false);
    Alcotest.(check bool)
      "fresh solver 2 is sat" true
      (match F2.check s2 [] |> get_ok with `Sat -> true | _ -> false)

  let test_all_fresh () =
    let module B1 = Typed.Solver.Batch (M) () in
    let module B2 = Typed.Solver.Batch (M) () in
    test_fresh (module B1 : Typed.Solver.S) (module B2 : Typed.Solver.S);
    let module C1 = Typed.Solver.Cached (M) () in
    let module C2 = Typed.Solver.Cached (M) () in
    test_fresh (module C1 : Typed.Solver.S) (module C2 : Typed.Solver.S);
    let module I1 = Typed.Solver.Incremental (M) () in
    let module I2 = Typed.Solver.Incremental (M) () in
    test_fresh (module I1 : Typed.Solver.S) (module I2 : Typed.Solver.S)

  let test_pop_underflow () =
    let solver = Batch.create () |> get_ok in
    match Batch.pop solver 1 with
    | Ok () -> Alcotest.fail "expected popping an empty solver to fail"
    | Error error -> (
      match error.kind with
      | Solver_error.Invalid_state _ -> ()
      | _ -> Alcotest.failf "unexpected error: %a" Solver_error.pp error )
end

let with_available_mappings f =
  match Solver_dispatcher.available with
  | [] -> ()
  | solver :: _ ->
    let module M = (val Solver_dispatcher.mappings_of_solver solver) in
    f (module M : Mappings_intf.S_with_fresh)

let test_create_unavailable () =
  let concrete_solvers =
    [ Solver_type.Z3_solver
    ; Bitwuzla_solver
    ; Cvc5_solver
    ; Altergo_solver
    ; Colibri2_solver
    ]
  in
  match
    List.find_opt
      (fun solver -> not (Solver_dispatcher.is_available solver))
      concrete_solvers
  with
  | None -> ()
  | Some solver -> (
    let module M = (val Solver_dispatcher.mappings_of_solver solver) in
    let module S = Typed.Solver.Batch (M) () in
    match S.create () with
    | Ok _ -> Alcotest.fail "expected an unavailable backend to return an error"
    | Error error ->
      Alcotest.(check bool)
        "unavailable backend reports Not_available" true
        (Solver_error.is_not_available error) )

let test_all_modes () =
  with_available_mappings (fun mappings ->
    let module M = (val mappings) in
    let module T = Tests (M) () in
    T.test_all_modes () )

let test_all_fresh () =
  with_available_mappings (fun mappings ->
    let module M = (val mappings) in
    let module T = Tests (M) () in
    T.test_all_fresh () )

let test_pop_underflow () =
  with_available_mappings (fun mappings ->
    let module M = (val mappings) in
    let module T = Tests (M) () in
    T.test_pop_underflow () )

let test_typed_solver =
  ( "typed_solver"
  , [ Alcotest.test_case "unavailable backend returns an error" `Quick
        test_create_unavailable
    ; Alcotest.test_case "all solver modes work" `Quick test_all_modes
    ; Alcotest.test_case "fresh solver modules work" `Quick test_all_fresh
    ; Alcotest.test_case "pop underflow returns an error" `Quick
        test_pop_underflow
    ] )

let () = Alcotest.run "typed_solver" [ test_typed_solver ]
