(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Query logging. If the environment variable [QUERY_LOG_PATH] is set, stores
    and writes all queries sent to the solver (with their timestamps) to the
    given file, marshalled as
    [(string * Expr.t list * bool * int64 * [ \`Sat | \`Unknown | \`Unsat ])
     list] values appended to the file. *)

(** [is_enabled] is [true] iff [QUERY_LOG_PATH] is set. *)
val is_enabled : bool

(** [check ~solver ~assumptions f] runs [f] and, if query logging is enabled,
    times it and records the query. [assumptions] are recorded reversed,
    matching the historical log format; when logging is disabled they are not
    traversed at all. *)
val check :
     solver:string
  -> assumptions:Expr.t list
  -> (unit -> [ `Sat | `Unknown | `Unsat ])
  -> [ `Sat | `Unknown | `Unsat ]

(** [model ~solver ~assumptions f] runs [f] and, if query logging is enabled,
    times it and records the query. [assumptions] is a thunk so that the
    (possibly expensive) list construction only happens when logging is enabled.
*)
val model :
     solver:string
  -> assumptions:(unit -> Expr.t list)
  -> (unit -> 'a option)
  -> 'a option
