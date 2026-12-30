(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2026 formalsec *)
(* Written by the Smtml programmers *)

(** Performance logging. If the environment variable [PERF_LOG_PATH] is set,
    records per-test parse, rewrite, and check-sat times and writes them to the
    given file as CSV with columns
    [test_name,parse_time_s,rewrite_time_s,check_sat_time_s]. *)

(** [timed ~kind f] runs [f] and, if performance logging is enabled, times it
    and records the elapsed time according to [kind]:

    - [`Parse name] begins a timing session for the current thread, named
      [name], and records the parse time;
    - [`Rewrite] records the rewrite time in the active session;
    - [`Check_sat] records the check-sat time and commits the session.

    If there is no active session, or logging is disabled, [f] simply runs
    untimed. If [f] raises, nothing is recorded. *)
val timed :
  kind:[ `Parse of string | `Rewrite | `Check_sat ] -> (unit -> 'a) -> 'a
