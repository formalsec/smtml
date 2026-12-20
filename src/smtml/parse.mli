(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2025 formalsec *)
(* Written by the Smtml programmers *)

(** SMT Script Parsing Module. This module provides functionality for parsing
    Smt.ml and SMT-LIB scripts from files or strings. It supports both custom
    Smt.ml syntax and the standard SMT-LIB format. *)

(** {1 Exceptions} *)

(** {1 Smt.ml Parsing} *)

module Smtml : sig
  module Script : sig
    (** [from_file file] parses an SMT-ML script from the given [file]. *)
    val from_file : Fpath.t -> (Ast.Script.t, [> `Msg of string ]) result

    (** [from_string s] parses an SMT-ML script from the given string [s]. *)
    val from_string : string -> (Ast.Script.t, [> `Msg of string ]) result
  end

  module Expr : sig
    (** [from_file file] parses an SMT-ML expression from the given [file]. *)
    val from_file : Fpath.t -> (Expr.t, [> `Msg of string ]) result

    (** [from_string s] parses an SMT-ML expression from the given string [s].
    *)
    val from_string : string -> (Expr.t, [> `Msg of string ]) result
  end
end

(** {1 SMT-LIB Parsing} *)

module Smtlib : sig
  (** {2 Diagnostics} *)
  module Diagnostic : sig
    (** A single parse diagnostic. Lines are 1-based and columns 0-based,
        matching Dolmen's convention. *)
    type t =
      { start_line : int
      ; start_column : int
      ; end_line : int
      ; end_column : int
      ; message : string
      }
  end

  (** [from_file file] parses an SMT-LIB compliant script from the given [file].
  *)
  val from_file : Fpath.t -> (Ast.Script.t, [> `Msg of string ]) result

  (** [from_string s] parses an SMT-LIB compliant script from the given string
      [s]. *)
  val from_string : string -> (Ast.Script.t, [> `Msg of string ]) result

  (** [diagnostics s] parses [s] and returns the first syntax error (if any) as
      a located diagnostic. Returns [[]] when the script is syntactically
      well-formed. *)
  val diagnostics : string -> Diagnostic.t list
end

(** {1 Generic Parsing} *)

(** [from_file file] attempts to parse an SMT-ML (.smtml) or SMT-LIB (.smt2)
    script based on the file extension of [file]. *)
val from_file : Fpath.t -> (Ast.Script.t, [> `Msg of string ]) result
