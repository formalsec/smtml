(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2026 formalsec *)
(* Written by the Smtml programmers *)

let perf_log_path : Fpath.t option =
  Option.map Fpath.v (Bos.OS.Env.var "PERF_LOG_PATH")

type partial_timing =
  { test_name : string
  ; parse_s : float
  ; mutable rewrite_s : float
  }

type test_timing =
  { test_name : string
  ; parse_s : float
  ; rewrite_s : float
  ; check_sat_s : float
  }

let pending_timings : (int, partial_timing) Hashtbl.t = Hashtbl.create 16

let completed_timings : test_timing list ref = ref []

let perf_mutex = Mutex.create ()

let close_perf_log () =
  match perf_log_path with
  | None -> ()
  | Some path -> (
    Utils.protect perf_mutex @@ fun () ->
    let entries = List.rev !completed_timings in

    let buffer = Buffer.create 1024 in
    let ppf = Fmt.with_buffer buffer in

    Fmt.pf ppf "test_name,parse_time_s,rewrite_time_s,check_sat_time_s\n";

    let quote s =
      Fmt.str "\"%s\"" (String.concat "\"\"" (String.split_on_char '"' s))
    in
    List.iter
      (fun e ->
        Fmt.pf ppf "%s,%.9f,%.9f,%.9f\n" (quote e.test_name) e.parse_s
          e.rewrite_s e.check_sat_s )
      entries;

    Fmt.flush ppf ();

    let csv_content = Buffer.contents buffer in

    match Bos.OS.File.write path csv_content with
    | Ok () -> ()
    | Error (`Msg e) -> Fmt.epr "Failed to write perf log: %s\n" e )

let () =
  match perf_log_path with
  | None -> ()
  | Some _ -> Utils.register_flush close_perf_log

let record kind elapsed_s =
  let tid = Thread.id (Thread.self ()) in
  Utils.protect perf_mutex @@ fun () ->
  match kind with
  | `Parse name ->
    Hashtbl.replace pending_timings tid
      { test_name = name; parse_s = elapsed_s; rewrite_s = 0.0 }
  | `Rewrite -> (
    match Hashtbl.find_opt pending_timings tid with
    | None -> ()
    | Some partial -> partial.rewrite_s <- elapsed_s )
  | `Check_sat -> (
    match Hashtbl.find_opt pending_timings tid with
    | None -> ()
    | Some partial ->
      Hashtbl.remove pending_timings tid;
      let complete_record =
        { test_name = partial.test_name
        ; parse_s = partial.parse_s
        ; rewrite_s = partial.rewrite_s
        ; check_sat_s = elapsed_s
        }
      in
      completed_timings := complete_record :: !completed_timings )

let timed ~kind f =
  match perf_log_path with
  | None -> f ()
  | Some _ ->
    Utils.with_span
      ~finally:(fun res span ->
        match res with
        | Ok _ -> record kind (Utils.span_to_s span)
        | Error _ -> () )
      f
