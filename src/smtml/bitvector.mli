(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

type t

val make : Z.t -> int -> t

val of_int8 : int -> t

val of_int16 : int -> t

val of_int32 : int32 -> t

val of_int64 : int64 -> t

val view : t -> Z.t

val to_signed : t -> Z.t

val to_int32 : t -> int32

val to_int64 : t -> int64

val numbits : t -> int

val hash : t -> int

val equal : t -> t -> bool

val compare : t -> t -> int

(** [pp] is a human-readable formatter for values of type [t]. *)
val pp : t Fmt.t

(** [pp_safe] is a round-trip safe formatter for values of type [t]. *)
val pp_safe : t Fmt.t

(** [pp_with ~printer] allows explicit selection of the printing format. *)
val pp_with : printer:Ty.printer -> t Fmt.t

val neg : t -> t

val lognot : t -> t

val clz : t -> t

val ctz : t -> t

val popcnt : t -> t

val add : t -> t -> t

val sub : t -> t -> t

val mul : t -> t -> t

val div : t -> t -> t

val div_u : t -> t -> t

val logand : t -> t -> t

val logor : t -> t -> t

val logxor : t -> t -> t

(** [shl a n] is the left shift of [a] by [n] bits, where [n] is reduced modulo
    the bit width of [a] (Wasm semantics). *)
val shl : t -> t -> t

(** [ashr a n] is the arithmetic right shift of [a] by [n] bits, where [n] is
    reduced modulo the bit width of [a] (Wasm semantics). *)
val ashr : t -> t -> t

(** [lshr a n] is the logical right shift of [a] by [n] bits, where [n] is
    reduced modulo the bit width of [a] (Wasm semantics). *)
val lshr : t -> t -> t

(** [bvshl a n] is the SMT-LIB [bvshl] left shift. If the unsigned value of [n]
    is greater than or equal to the bit width of [a], the result is zero;
    otherwise it is [a] shifted left by [n]. *)
val bvshl : t -> t -> t

(** [bvashr a n] is the SMT-LIB [bvashr] arithmetic right shift. If the unsigned
    value of [n] is greater than or equal to the bit width of [a], the result is
    all ones when the sign bit of [a] is set and zero otherwise; otherwise it is
    [a] shifted right by [n] with sign extension. *)
val bvashr : t -> t -> t

(** [bvlshr a n] is the SMT-LIB [bvlshr] logical right shift. If the unsigned
    value of [n] is greater than or equal to the bit width of [a], the result is
    zero; otherwise it is [a] shifted right by [n] with zero fill. *)
val bvlshr : t -> t -> t

val rem : t -> t -> t

val rem_u : t -> t -> t

val smod : t -> t -> t

val rotate_left : t -> t -> t

val rotate_right : t -> t -> t

(** [normalize_shift_amount n width] safely reduces a shift/rotate amount [n]
    modulo [width] and returns it as an [int]. Always succeeds regardless of how
    large [n] is. *)
val normalize_shift_amount : Z.t -> int -> int

val lt : t -> t -> bool

val lt_u : t -> t -> bool

val gt : t -> t -> bool

val gt_u : t -> t -> bool

val le : t -> t -> bool

val le_u : t -> t -> bool

val ge : t -> t -> bool

val ge_u : t -> t -> bool

val eqz : t -> bool

val eq_one : t -> bool

val concat : t -> t -> t

val extract : t -> high:int -> low:int -> t

val zero_extend : int -> t -> t

val sign_extend : int -> t -> t

val to_json : t -> Yojson.Safe.t

val to_string : t -> string
