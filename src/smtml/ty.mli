(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Type Module. This module defines types and operations for working with SMT
    types, including unary, binary, relational, ternary, conversion, and n-ary
    operations. It also provides utilities for type comparison, pretty-printing,
    and parsing. *)

(** The type [_ cast] represents type casts for integers of different bit
    widths. *)
type _ cast =
  | C8 : int cast  (** Cast to an 8-bit integer. *)
  | C32 : int32 cast  (** Cast to a 32-bit integer. *)
  | C64 : int64 cast  (** Cast to a 64-bit integer. *)

(** {1 Type Definitions} *)

(** The type [t] represents smtml types. *)
type t =
  | Ty_app  (** Application type. *)
  | Ty_array of t * t  (** Array type with an index type and an element type. *)
  | Ty_bitv of int  (** Bitvector type with a specified bit width. *)
  | Ty_bool  (** Boolean type. *)
  | Ty_fp of int  (** Floating-point type with a specified bit width. *)
  | Ty_int  (** Integer type. *)
  | Ty_list  (** List type. *)
  | Ty_none  (** None type. *)
  | Ty_real  (** Real number type. *)
  | Ty_str  (** String type. *)
  | Ty_unit  (** Unit type. *)
  | Ty_regexp  (** Regular expression type. *)
  | Ty_roundingMode
[@@deriving ord]

(** {1 Type Comparison} *)

val hash : t -> int

(** [compare t1 t2] performs a total order comparison of types [t1] and [t2]. *)
val compare : t -> t -> int

(** [equal t1 t2] checks if types [t1] and [t2] are equal. *)
val equal : t -> t -> bool

(** {1 Pretty Printing} *)

(** The type [printer] represents the different formats for printing values. *)
type printer =
  | With_type_and_hexa_float
    (** Print with type information and hexadecimal format for floats and
        bitvectors. *)
  | With_type  (** Print with type information. *)
  | Without_type  (** Print without type information. *)

(** [pp fmt t] pretty-prints the type [t] using the formatter [fmt]. *)
val pp : t Fmt.t

(** {1 String Conversion} *)

(** [string_of_type t] converts the type [t] to a string representation. *)
val string_of_type : t -> string

(** [of_string s] attempts to parse the string [s] into a type. Returns [Ok t]
    if successful, or an error message otherwise. *)
val of_string : string -> (t, [> `Msg of string ]) result

(** {1 Type Size} *)

(** [size t] returns the size (in bytes) of the type [t], if applicable. *)
val size : t -> int

(** [bitsize t] returns the size (in bits) of the type [t], if applicable. *)
val bitsize : t -> int

(** [is_finite t] is [true] if the type [t] has finitely many inhabitants. *)
val is_finite : t -> bool

(** [is_not_canonical t] is [true] if values of type [t] can have different
    syntactic representations but represent the same semantic value. *)
val is_not_canonical : t -> bool

(** [cardinality t] is [Some n] if the type [t] is known to have [n]
    inhabitants, and [None] if it is infinite, or finite but not computed
    (floating-point numbers and arrays). *)
val cardinality : t -> Z.t option

(** {1 Unary Operations} *)

module Unop : sig
  (** The type [t] represents unary operations. *)
  type t =
    | Neg  (** Negation. *)
    | Not  (** Logical NOT. *)
    | Clz  (** Count leading zeros. *)
    | Ctz  (** Count trailing zeros. *)
    | Popcnt  (** Count bits set to 1. *)
    (* Float operations *)
    | Abs  (** Absolute value. *)
    | Sqrt  (** Square root. *)
    | Is_normal
    | Is_subnormal
    | Is_negative
    | Is_positive
    | Is_infinite
    | Is_nan  (** Check if NaN. *)
    | Is_zero
    | Ceil  (** Ceiling. *)
    | Floor  (** Floor. *)
    | Trunc  (** Truncate. *)
    | Nearest  (** Round to nearest integer. *)
    | Head  (** Get the head of a list. *)
    | Tail  (** Get the tail of a list. *)
    | Reverse  (** Reverse a list. *)
    | Length  (** Get the length of a list. *)
    (* String operations *)
    | Trim  (** Trim whitespace (uninterpreted). *)
    (* Regexp operations *)
    | Regexp_star  (** Kleene star. *)
    | Regexp_loop of (int * int)  (** Loop with a range. *)
    | Regexp_plus  (** Kleene plus. *)
    | Regexp_opt  (** Optional. *)
    | Regexp_comp  (** Complement. *)
    | Rotl of int  (** Rotate left. *)
    | Rotr of int  (** Rotate right. *)
    (* Array operations *)
    | Array_const
      (** Constant array. [((as const (Array I E)) x)] is the array mapping
          every index to [x]. *)
  [@@deriving ord]

  val hash : t -> int

  (** [equal op1 op2] checks if unary operations [op1] and [op2] are equal. *)
  val equal : t -> t -> bool

  (** [pp fmt op] pretty-prints the unary operation [op] using the formatter
      [fmt]. *)
  val pp : t Fmt.t
end

(** {1 Binary Operations} *)

module Binop : sig
  (** The type [t] represents binary operations. *)
  type t =
    | Add  (** Addition. *)
    | Sub  (** Subtraction. *)
    | Mul  (** Multiplication. *)
    | Div  (** Division. *)
    | DivU  (** Unsigned division. *)
    | Rem  (** Remainder. *)
    | RemU  (** Unsigned remainder. *)
    | Shl  (** Shift left. *)
    | ShrA  (** Arithmetic shift right. *)
    | ShrL  (** Logical shift right. *)
    | And  (** Logical or bitwise AND. *)
    | Or  (** Logical or bitwise OR. *)
    | Xor  (** Logical or bitwise XOR. *)
    | Implies  (** Logical implication. *)
    | Pow  (** Exponentiation. *)
    | Min  (** Minimum. *)
    | Max  (** Maximum. *)
    | Copysign  (** Copy sign. *)
    | Ext_rotl  (** Extended Rotate left. *)
    | Ext_rotr  (** Extended Rotate right. *)
    | At  (** List indexing. *)
    | List_cons  (** List construction. *)
    | List_append  (** List concatenation. *)
    | Select  (** Array selection. (select (Array I E) I E) *)
    (* String operations *)
    | String_prefix
      (** Check if a string is a prefix. (str.prefixof String String Bool) *)
    | String_suffix
      (** Check if a string is a suffix. (str.suffixof String String Bool) *)
    | String_contains
      (** Check if a string contains another. (str.contains String String Bool)
      *)
    | String_last_index  (** Find the last index of a substring. *)
    | String_in_re  (** Check if a string matches a regular expression. *)
    (* Regexp operations *)
    | Regexp_range  (** Range of characters. *)
    | Regexp_inter  (** Intersection of regular expressions. *)
    | Regexp_diff  (** Difference of regular expressions. *)
    | Mod  (** Modulus *)
    | Bvshl
      (** SMT-LIB [bvshl]: left shift that yields zero when the shift amount is
          greater than or equal to the bit width. *)
    | Bvashr
      (** SMT-LIB [bvashr]: arithmetic right shift that yields zero or all ones
          when the shift amount is greater than or equal to the bit width. *)
    | Bvlshr
      (** SMT-LIB [bvlshr]: logical right shift that yields zero when the shift
          amount is greater than or equal to the bit width. *)
    | Fp_min
      (** SMT-LIB [fp.min]: if one operand is NaN, returns the other. The sign
          of the result is unspecified only when the operands are [+0.0] and
          [-0.0] (in either order); otherwise it is determined. *)
    | Fp_max
      (** SMT-LIB [fp.max]: if one operand is NaN, returns the other. The sign
          of the result is unspecified only when the operands are [+0.0] and
          [-0.0] (in either order); otherwise it is determined. *)
  [@@deriving ord]

  val hash : t -> int

  (** [equal op1 op2] checks if binary operations [op1] and [op2] are equal. *)
  val equal : t -> t -> bool

  (** [pp fmt op] pretty-prints the binary operation [op] using the formatter
      [fmt]. *)
  val pp : t Fmt.t
end

(** {1 Relational Operations} *)

module Relop : sig
  (** The type [t] represents relational operations. *)
  type t =
    | Eq  (** Equality. *)
    | Ne  (** Inequality. *)
    | Lt  (** Less than. *)
    | LtU  (** Unsigned less than. *)
    | Le  (** Less than or equal. *)
    | LeU  (** Unsigned less than or equal. *)
  [@@deriving ord]

  val hash : t -> int

  (** [equal op1 op2] checks if relational operations [op1] and [op2] are equal.
  *)
  val equal : t -> t -> bool

  (** [pp fmt op] pretty-prints the relational operation [op] using the
      formatter [fmt]. *)
  val pp : t Fmt.t
end

(** {1 Ternary Operations} *)

module Triop : sig
  (** The type [t] represents ternary operations. *)
  type t =
    | Ite  (** If-then-else. *)
    | List_set  (** Set an element in a list. *)
    | Store  (** Array update. (store (Array I E) I E (Array I E)) *)
    (* String operations *)
    | String_extract  (** Extract a substring. (str.substr String Int Int) *)
    | String_replace
      (** Replace a substring. (str.replace String String String) *)
    | String_index
      (** Find the index of a substring. (str.indexof String String Int) *)
    | String_replace_all
      (** Replace all occurrences of a substring. (str.replace_all String String
          String) *)
    | String_replace_re
      (** Replace using a regular expression. (str.replace_re String RegLan
          String) *)
    | String_replace_re_all
      (** Replace all occurrences using a regular expression.
          (str.replace_re_all String RegLan String) *)
  [@@deriving ord]

  val hash : t -> int

  (** [equal op1 op2] checks if ternary operations [op1] and [op2] are equal. *)
  val equal : t -> t -> bool

  (** [pp fmt op] pretty-prints the ternary operation [op] using the formatter
      [fmt]. *)
  val pp : t Fmt.t
end

(** {1 Conversion Operations} *)

module Cvtop : sig
  (** The type [t] represents conversion operations. *)
  type t =
    | ToString  (** Convert to string. *)
    | OfString  (** Convert from string. *)
    | ToBool  (** Convert to boolean. *)
    | OfBool  (** Convert from boolean. *)
    | Reinterpret_int  (** Reinterpret as integer. *)
    | Reinterpret_float  (** Reinterpret as float. *)
    | DemoteF64  (** Demote 64-bit float to 32-bit. *)
    | PromoteF32  (** Promote 32-bit float to 64-bit. *)
    | ConvertSI32  (** Convert signed to 32-bit integer. *)
    | ConvertUI32  (** Convert unsigned to 32-bit integer. *)
    | ConvertSI64  (** Convert signed to 64-bit integer. *)
    | ConvertUI64  (** Convert unsigned to 64-bit integer. *)
    | TruncSF32  (** Truncate signed 32-bit float. *)
    | TruncUF32  (** Truncate unsigned 32-bit float. *)
    | TruncSF64  (** Truncate signed 64-bit float. *)
    | TruncUF64  (** Truncate unsigned 64-bit float. *)
    | Trunc_sat_f32_s
    | Trunc_sat_f32_u
    | Trunc_sat_f64_s
    | Trunc_sat_f64_u
    | WrapI64  (** Wrap 64-bit integer. *)
    | Sign_extend of int  (** Sign-extend to a specified bit width. *)
    | Zero_extend of int  (** Zero-extend to a specified bit width. *)
    (* String operations *)
    | String_to_code
      (** Convert string to Unicode code point. (str.to_code String Int) *)
    | String_from_code
      (** Convert Unicode code point to string. (str.to_int String Int) *)
    | String_to_int  (** Convert string to integer. (str.from_int Int String) *)
    | String_from_int  (** Convert integer to string. *)
    | String_to_float  (** Convert string to float. *)
    | String_to_re  (** Convert string to regular expression. *)
  [@@deriving ord]

  val hash : t -> int

  (** [equal op1 op2] checks if conversion operations [op1] and [op2] are equal.
  *)
  val equal : t -> t -> bool

  (** [pp fmt op] pretty-prints the conversion operation [op] using the
      formatter [fmt]. *)
  val pp : t Fmt.t
end

(** {1 N-ary Operations} *)

module Naryop : sig
  (** The type [t] represents n-ary operations. *)
  type t =
    | Logand  (** Logical AND. *)
    | Logor  (** Logical OR. *)
    | Concat  (** Concatenation. *)
    | Regexp_union  (** Union of regular expressions. *)
    | Distinct
  [@@deriving ord]

  val hash : t -> int

  (** [equal op1 op2] checks if n-ary operations [op1] and [op2] are equal. *)
  val equal : t -> t -> bool

  (** [pp fmt op] pretty-prints the n-ary operation [op] using the formatter
      [fmt]. *)
  val pp : t Fmt.t
end

module Smtlib : sig
  val pp : t Fmt.t

  val pp_unop : (t * Unop.t) Fmt.t

  val pp_binop : (t * Binop.t) Fmt.t

  val pp_relop : (t * Relop.t) Fmt.t

  val pp_triop : Triop.t Fmt.t

  val pp_cvtop : (t * Cvtop.t) Fmt.t

  val pp_naryop : (t * Naryop.t) Fmt.t
end
