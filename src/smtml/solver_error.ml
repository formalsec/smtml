(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

type kind =
  | Not_available of
      { solver : string
      ; package : string
      }
  | Unsupported of
      { solver : string
      ; feature : string
      }
  | Invalid_state of string
  | Interrupted
  | Solver of string
[@@deriving ord]

type t =
  { kind : kind
  ; msg : string
  }

exception E of t

let default_message = function
  | Not_available { solver; package } ->
    Fmt.str
      "The %s solver is not installed. Install it with `opam install %s` and \
       rebuild smtml. Installing the solver with your system package manager \
       is not enough."
      solver package
  | Unsupported { solver; feature } ->
    Fmt.str "%s does not support %s." solver feature
  | Invalid_state msg -> msg
  | Interrupted -> "The solver operation was interrupted."
  | Solver msg -> msg

let make ?msg kind =
  let msg = Option.value msg ~default:(default_message kind) in
  { kind; msg }

let pp_kind fmt = function
  | Not_available { solver; package } ->
    Fmt.pf fmt "not available (%s, install with `opam install %s`)" solver
      package
  | Unsupported { solver; feature } ->
    Fmt.pf fmt "unsupported by %s: %s" solver feature
  | Invalid_state msg -> Fmt.pf fmt "invalid state: %s" msg
  | Interrupted -> Fmt.string fmt "interrupted"
  | Solver msg -> Fmt.string fmt msg

let pp fmt error = Fmt.string fmt error.msg

let to_string error = Fmt.str "%a" pp error

let is_not_available error =
  match error.kind with Not_available _ -> true | _ -> false
