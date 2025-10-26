(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

let until_rewrite filename ~no_simpls =
  let open Result.Syntax in
  let+ script =
    Perf_logger.timed ~kind:(`Parse (Fpath.to_string filename)) @@ fun () ->
    Parse.from_file filename
  in
  Perf_logger.timed ~kind:`Rewrite @@ fun () ->
  Rewrite.rewrite script ~no_simpls
