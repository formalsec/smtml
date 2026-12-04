(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

type t =
  | Z3_solver
  | Bitwuzla_solver
  | Colibri2_solver
  | Cvc5_solver
  | Altergo_solver
  | Yices2_solver
  | Smtzilla_solver
[@@deriving enumerate]

let supported_solvers = all

let of_string s =
  match String.map Char.lowercase_ascii s with
  | "z3" -> Ok Z3_solver
  | "bitwuzla" -> Ok Bitwuzla_solver
  | "colibri2" -> Ok Colibri2_solver
  | "cvc5" -> Ok Cvc5_solver
  | "alt-ergo" -> Ok Altergo_solver
  | "yices2" | "yices" -> Ok Yices2_solver
  | "smtzilla" -> Ok Smtzilla_solver
  | s -> Fmt.error_msg "unknown solver %s" s

let pp fmt = function
  | Z3_solver -> Fmt.string fmt "Z3"
  | Bitwuzla_solver -> Fmt.string fmt "Bitwuzla"
  | Colibri2_solver -> Fmt.string fmt "Colibri2"
  | Cvc5_solver -> Fmt.string fmt "cvc5"
  | Altergo_solver -> Fmt.string fmt "Alt-Ergo"
  | Yices2_solver -> Fmt.string fmt "Yices 2"
  | Smtzilla_solver -> Fmt.string fmt "SMTZilla"

let conv = Cmdliner.Arg.conv (of_string, pp)
