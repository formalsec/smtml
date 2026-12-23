(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

let until_rewrite ?no_simpls filename =
  let open Result.Syntax in
  let+ script = Parse.from_file filename in
  Rewrite.rewrite ?no_simpls script
