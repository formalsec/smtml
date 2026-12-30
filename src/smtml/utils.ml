(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** [span_to_s span] is [span] expressed in seconds. *)
let span_to_s span = Mtime.Span.to_float_ns span *. 1e-9

(** [with_span ~finally f] runs [f], then calls [finally] with the result ([Ok]
    on success, [Error] carrying the exception) and the elapsed [Mtime.Span.t].
    [finally] is called even if [f] raises, in which case the exception is
    re-raised afterwards; keep [finally] simple and total, as raising in it
    replaces any in-flight result or exception. *)
let with_span ~finally f =
  let counter = Mtime_clock.counter () in
  match f () with
  | res ->
    finally (Ok res) (Mtime_clock.count counter);
    res
  | exception e ->
    finally (Error e) (Mtime_clock.count counter);
    let bt = Printexc.get_raw_backtrace () in
    Printexc.raise_with_backtrace e bt

let run_and_time_call ~use f =
  with_span ~finally:(fun _res span -> use (span_to_s span)) f

(** Registry of log flushers, run at exit and on [SIGTERM]. Loggers register a
    single flush function each instead of installing their own [at_exit]/signal
    handlers, which would overwrite each other. *)
let flush_handlers : (unit -> unit) list ref = ref []

let handler_installed = ref false

let flush_all () =
  let handlers = !flush_handlers in
  flush_handlers := [];
  let failed =
    List.filter_map
      (fun f ->
        match f () with
        | () -> None
        | exception e ->
          Fmt.epr "Failed to flush log: %s@." (Printexc.to_string e);
          Some f )
      handlers
  in
  flush_handlers := failed @ !flush_handlers

let register_flush f =
  flush_handlers := f :: !flush_handlers;
  if not !handler_installed then (
    handler_installed := true;
    at_exit flush_all;
    Sys.set_signal Sys.sigterm
      (Sys.Signal_handle
         (fun _ ->
           flush_all ();
           exit 143 ) ) )

let[@inline never] protect m f =
  Mutex.lock m;
  match f () with
  | x ->
    Mutex.unlock m;
    x
  | exception e ->
    Mutex.unlock m;
    let bt = Printexc.get_raw_backtrace () in
    Printexc.raise_with_backtrace e bt
