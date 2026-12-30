(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

let query_log_path : Fpath.t option =
  Option.map Fpath.v (Bos.OS.Env.var "QUERY_LOG_PATH")

let is_enabled = Option.is_some query_log_path

(* If the environment variable [QUERY_LOG_PATH] is set, stores and writes
   all queries sent to the solver (with their timestamps) to the given file *)
let write =
  match query_log_path with
  | None -> fun ~model:_ _ _ _ _ -> ()
  | Some path ->
    let log_entries :
      (string * Expr.t list * bool * int64 * [ `Sat | `Unknown | `Unsat ]) list
      Atomic.t =
      Atomic.make []
    in
    let rec update_entries f =
      let entries = Atomic.get log_entries in
      if not (Atomic.compare_and_set log_entries entries (f entries)) then
        update_entries f
    in
    let close () =
      (* Take the entries, so that they are not written again when sigterm is
         called after at_exit *)
      let entries = Atomic.exchange log_entries [] in
      if List.compare_length_with entries 0 <> 0 then (
        try
          let oc =
            (* open with wr/r/r rights, create if it does not exit and append to
               it if it exists. *)
            Out_channel.open_gen
              [ Open_creat; Open_binary; Open_append ]
              0o644 (Fpath.to_string path)
          in
          Marshal.to_channel oc entries [];
          Out_channel.close oc
        with e ->
          (* If the run raises, put back the entries *)
          update_entries (fun newer -> newer @ entries);
          Fmt.failwith "Failed to write log: %s@." (Printexc.to_string e) )
    in
    at_exit close;
    Sys.set_signal Sys.sigterm
      (Sys.Signal_handle
         (fun _ ->
           close ();
           exit 143 ) );
    (* write *)
    fun ~model solver_name assumptions time status ->
      let entry = (solver_name, assumptions, model, time, status) in
      update_entries (fun entries -> entry :: entries)

(** [with_timing ~use f] runs [f]. If query logging is enabled, it also passes
    the result and elapsed time (in nanoseconds) to [use]. If [f] raises, [use]
    is not called. *)
let with_timing ~use f =
  match query_log_path with
  | None -> f ()
  | Some _ ->
    let counter = Mtime_clock.counter () in
    let res = f () in
    use res (Mtime.Span.to_uint64_ns (Mtime_clock.count counter));
    res

let check ~solver ~assumptions f =
  with_timing
    ~use:(fun res time_ns ->
      (* Assumptions are reversed only when logging, to preserve the
         historical log format without paying for it otherwise. *)
      write ~model:false solver (List.rev assumptions) time_ns res )
    f

let model ~solver ~assumptions f =
  with_timing
    ~use:(fun res time_ns ->
      write ~model:true solver (assumptions ()) time_ns
        (* TODO: can no model actually mean `Unsat? *)
        (if Option.is_some res then `Sat else `Unknown) )
    f
