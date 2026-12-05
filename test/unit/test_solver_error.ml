(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let test_unavailable_backend_raises () =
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
  | None -> () (* Every concrete backend is installed in this environment. *)
  | Some solver -> (
    let (module M) = Solver_dispatcher.mappings_of_solver solver in
    match M.Solver.make () with
    | _ -> Alcotest.fail "expected an unavailable backend to raise"
    | exception Solver_error.E error ->
      Alcotest.(check bool)
        "unavailable backend reports Not_available" true
        (Solver_error.is_not_available error) )

let test_not_available_message () =
  let error =
    Solver_error.make
      (Solver_error.Not_available { solver = "Z3"; package = "z3" })
  in
  Alcotest.(check bool)
    "message mentions the solver and the package" true
    (String.starts_with ~prefix:"The Z3 solver is not installed"
       (Solver_error.to_string error) )

let () =
  Alcotest.run "solver_error"
    [ ( "solver_error"
      , [ Alcotest.test_case "unavailable backend raises" `Quick
            test_unavailable_backend_raises
        ; Alcotest.test_case "not available message" `Quick
            test_not_available_message
        ] )
    ]
