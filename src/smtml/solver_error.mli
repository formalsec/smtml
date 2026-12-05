(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Typed errors raised by the solver layer.

    The goal of this module is to replace the user-reachable [Failure] and
    [Assert_failure] exceptions that used to escape the solver boundary (and the
    [exit 1] path used by backends whose solver is not installed) by a single,
    catchable exception with a structured [kind]. *)

(** The kind of a solver error. *)
type kind =
  | Not_available of
      { solver : string
      ; package : string
      }
    (** The backend's solver is not installed. [package] is the opam package
        that provides it. *)
  | Unsupported of
      { solver : string
      ; feature : string
      }  (** The backend does not implement [feature]. *)
  | Invalid_state of string
    (** The operation is invalid in the current solver state, e.g. asking for a
        model before a satisfiable check. *)
  | Interrupted  (** The operation was interrupted. *)
  | Solver of string  (** An error reported by the underlying solver. *)
[@@deriving ord]

(** A solver error. [msg] is a human-readable description suitable for logs. *)
type t =
  { kind : kind
  ; msg : string
  }

(** The exception raised by the solver layer. *)
exception E of t

(** [make ?msg kind] creates an error. When [msg] is omitted, a default message
    is derived from [kind]. *)
val make : ?msg:string -> kind -> t

(** [pp_kind fmt kind] pretty-prints the error kind. *)
val pp_kind : kind Fmt.t

(** [pp fmt error] pretty-prints the error. *)
val pp : t Fmt.t

(** [to_string error] is the human-readable description of [error]. *)
val to_string : t -> string

(** [is_not_available error] is [true] if the backend's solver is not installed.
*)
val is_not_available : t -> bool
