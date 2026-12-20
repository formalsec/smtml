(** The type of a type witness. *)
type 'a ty = private Ty.t

(** The type of a typed expression (term). *)
type 'a expr = private Expr.t

type real

type regexp

type bitv8

type bitv16

type bitv32

type bitv64

type bitv128

type float32

type float64

module Unsafe : sig
  (** [wrap e] promotes a raw untyped expression [e] to a typed expression.
      {b Warning.} This is unsafe because it bypasses the type checker. *)
  val wrap : Expr.t -> 'a expr

  (** [unwrap e] extracts the raw untyped expression from a typed expression
      [e]. *)
  val unwrap : 'a expr -> Expr.t
end

(** [view e] typed alias for {!Expr.view}. Allows retrieving the underlying
    structure of the expression [e]. *)
val view : 'a expr -> Expr.expr

(** [simplify e] typed alias for {!Expr.simplify}. Performs algebraic
    simplifications on the expression [e]. *)
val simplify : 'a expr -> 'a expr

(** [const ty name] creates a symbolic constant of type [ty] with the given
    [name], belonging to the term namespace. *)
val const : 'a ty -> string -> 'a expr

(** [var ty name] creates a symbolic variable of type [ty] with the given
    [name], belonging to the variable namespace. Use with quantifiers ([forall],
    [exists]). *)
val var : 'a ty -> string -> 'a expr

(** @deprecated Use {!const} instead. *)
val symbol : 'a ty -> string -> 'a expr
[@@deprecated "Use [Typed.const] instead"]

(** [get_symbols es] returns a list of all unique symbols appearing in the list
    of expressions [es]. *)
val get_symbols : 'a expr list -> Symbol.t list

(** [ptr value base] creates a 32-bit pointer expression by adding [value] to
    the [base] address. *)
val ptr : int32 -> bitv32 expr -> bitv32 expr

module Types : sig
  (** [int] represents the integer type. *)
  val int : int ty

  (** [real] represents the real number type. *)
  val real : real ty

  (** [bool] represents the bool type. *)
  val bool : bool ty

  (** [string] represents the string type. *)
  val string : string ty

  (** [bitv8] represents the type of a bitvector with 8-bits. *)
  val bitv8 : bitv8 ty

  (** [bitv16] represents the type of a bitvector with 16-bits. *)
  val bitv16 : bitv16 ty

  (** [bitv32] represents the type of a bitvector with 32-bits. *)
  val bitv32 : bitv32 ty

  (** [bitv64] represents the type of a bitvector with 64-bits. *)
  val bitv64 : bitv64 ty

  (** [bitv128] represents the type of a bitvector with 128-bits. *)
  val bitv128 : bitv128 ty

  (** [float32] represents the type of a float with 32-bits. *)
  val float32 : float32 ty

  (** [float64] represents the type of a float with 64-bits. *)
  val float64 : float64 ty

  val pp : 'a ty Fmt.t

  (** [to_ty ty] converts the type [ty] to an smtml type representation. *)
  val to_ty : 'a ty -> Ty.t
end

module Bool : sig
  type t = bool expr

  (** The boolean literal [true]. *)
  val true_ : t

  (** The boolean literal [false]. *)
  val false_ : t

  val of_bool : bool -> t

  val symbol : Symbol.t -> t

  (** [not t] is the logical negation of [t]. *)
  val not : t -> t

  (** [and_ t1 t2] is the logical conjunction of [t1] and [t2]. *)
  val and_ : t -> t -> t

  (** [or_ t1 t2] is the logical disjunction of [t1] and [t2]. *)
  val or_ : t -> t -> t

  val logand : t list -> t

  val logor : t list -> t

  (** [xor t1 t2] is the exclusive-or of [t1] and [t2]. *)
  val xor : t -> t -> t

  (** [implies t1 t2] constructs the implication [t1 => t2]. *)
  val implies : t -> t -> t

  (** [eq t1 t2] returns true if [t1] and [t2] are structurally equal. *)
  val eq : 'a expr -> 'a expr -> t

  (** [distinct es] returns true if all expressions in the list [es] are
      pair-wise distinct. *)
  val distinct : 'a expr list -> t

  (** [ite cond then_ else_] constructs an if-then-else expression. Returns
      [then_] if [cond] evaluates to true, and [else_] otherwise. *)
  val ite : t -> 'a expr -> 'a expr -> 'a expr

  (** [split_conjunctions t] breaks a conjunction term into a set of its
      top-level conjuncts. *)
  val split_conjunctions : t -> Expr.Set.t

  (** [forall vars e] constructs a universally quantified expression. *)
  val forall : 'a expr list -> t -> t

  (** [exists vars e] constructs an existentially quantified expression. *)
  val exists : 'a expr list -> t -> t

  val pp : t Fmt.t
end

module Int : sig
  type t = int expr

  val v : Z.t -> t

  val symbol : Symbol.t -> t

  (** [neg t] constructs the negation of the integer term [t]. *)
  val neg : t -> t

  (** [abs t] constructs the absolute value of the integer term [t]. *)
  val abs : t -> t

  (** [add t1 t2] constructs the sum of the integer terms [t1] and [t2]. *)
  val add : t -> t -> t

  (** [sub t1 t2] constructs the difference of the integer terms [t1] and [t2].
  *)
  val sub : t -> t -> t

  (** [mul t1 t2] constructs the product of the integer terms [t1] and [t2]. *)
  val mul : t -> t -> t

  (** [div t1 t2] constructs the quotient of the integer terms [t1] and [t2]. *)
  val div : t -> t -> t

  (** [rem t1 t2] constructs the remainder of the integer terms [t1] and [t2].
  *)
  val rem : t -> t -> t

  (** [mod t1 t2] constructs the modulus operator *)
  val mod_ : t -> t -> t

  (** [pow t1 t2] constructs the power of the integer terms [t1] and [t2]. *)
  val pow : t -> t -> t

  (** Alias for {!Bool.eq}. *)
  val eq : t -> t -> bool expr

  (** [lt t1 t2] constructs the less-than relation between [t1] and [t2]. *)
  val lt : t -> t -> bool expr

  (** [le t1 t2] constructs the less-than-or-equal relation between [t1] and
      [t2]. *)
  val le : t -> t -> bool expr

  (** [to_real t] converts the integer term [t] to a real number int t. *)
  val to_real : t -> real expr

  val pp : t Fmt.t
end

module Real : sig
  type t = real expr

  val v : float -> t

  val symbol : Symbol.t -> t

  (** [neg t] constructs the negation of the real number term [t]. *)
  val neg : t -> t

  (** [add t1 t2] constructs the sum of the real number terms [t1] and [t2]. *)
  val add : t -> t -> t

  (** [sub t1 t2] constructs the difference of the real number terms [t1] and
      [t2]. *)
  val sub : t -> t -> t

  (** [mul t1 t2] constructs the product of the real number terms [t1] and [t2].
  *)
  val mul : t -> t -> t

  (** [div t1 t2] constructs the quotient of the real number terms [t1] and
      [t2]. *)
  val div : t -> t -> t

  (** [pow t1 t2] constructs the power of the real number terms [t1] and [t2].
  *)
  val pow : t -> t -> t

  (** Alias for {!Bool.eq}. *)
  val eq : t -> t -> bool expr

  (** [lt t1 t2] constructs the less-than relation between [t1] and [t2]. *)
  val lt : t -> t -> bool expr

  (** [le t1 t2] constructs the less-than-or-equal relation between [t1] and
      [t2]. *)
  val le : t -> t -> bool expr

  (** [to_int t] converts the real number term [t] to an integer term. *)
  val to_int : t -> int expr

  val pp : t Fmt.t
end

module String : sig
  type t = string expr

  (** [v s] constructs a string term from the string [s]. *)
  val v : string -> t

  (** [symbol sym] constructs a string term from the symbol [sym]. *)
  val symbol : Symbol.t -> t

  (** [length t] constructs the length of the string term [t]. *)
  val length : t -> int expr

  (** [at t ~pos] constructs the character at position [pos] in the string term
      [t]. *)
  val at : t -> pos:int expr -> t

  (** [concat ts] constructs the concatenation of a list of string terms [ts].
  *)
  val concat : t list -> t

  (** [contains t ~sub] checks if the string term [t] contains the substring
      [sub]. *)
  val contains : t -> sub:t -> bool expr

  (** [is_prefix t ~prefix] checks if the string term [t] starts with the prefix
      [prefix]. *)
  val is_prefix : t -> prefix:t -> bool expr

  (** [is_suffix t ~suffix] checks if the string term [t] ends with the suffix
      [suffix]. *)
  val is_suffix : t -> suffix:t -> bool expr

  (** Alias for {!Bool.eq}. *)
  val eq : t -> t -> bool expr

  (** [lt t1 t2] constructs the less-than relation between string terms [t1] and
      [t2]. *)
  val lt : t -> t -> bool expr

  (** [le t1 t2] constructs the less-than-or-equal relation between string terms
      [t1] and [t2]. *)
  val le : t -> t -> bool expr

  (** [sub t ~pos ~len] constructs the substring of [t] starting at [pos] with
      length [len]. *)
  val sub : t -> pos:int expr -> len:int expr -> t

  (** [index_of t ~sub ~pos] constructs the index of the first occurrence of
      [sub] in [t] starting at [pos]. *)
  val index_of : t -> sub:t -> pos:int expr -> int expr

  (** [replace t ~pattern ~with_] constructs the string term resulting from
      replacing [pattern] with [with_] in [t]. *)
  val replace : t -> pattern:t -> with_:t -> t

  (** [replace_all t ~pattern ~with_] constructs the string term resulting from
      replacing all occurrences of [pattern] with [with_] in [t]. *)
  val replace_all : t -> pattern:t -> with_:t -> t

  (** [replace_re t ~pattern ~with_] constructs the string term resulting from
      replacing the first occurrence matching the regular expression [pattern]
      with [with_] in [t]. *)
  val replace_re : t -> pattern:regexp expr -> with_:t -> t

  (** [replace_re_all t ~pattern ~with_] constructs the string term resulting
      from replacing all occurrences matching the regular expression [pattern]
      with [with_] in [t]. *)
  val replace_re_all : t -> pattern:regexp expr -> with_:t -> t

  (** [to_code t] constructs the Unicode code point of the first character in
      the string term [t]. *)
  val to_code : t -> int expr

  (** [of_code t] constructs a string term from the Unicode code point [t]. *)
  val of_code : int expr -> t

  (** [to_int t] converts the string term [t] to an integer term. *)
  val to_int : t -> int expr

  (** [of_int t] converts the integer term [t] to a string term. *)
  val of_int : int expr -> t

  (** [to_re t] converts the string term [t] to a regular expression matching
      that exact string. *)
  val to_re : t -> regexp expr

  (** [in_re t re] checks if the string term [t] matches the regular expression
      [re]. *)
  val in_re : t -> regexp expr -> bool expr

  val pp : t Fmt.t

  module Re : sig
    type t = regexp expr

    (** Regular expression matching nothing. *)
    val none : t

    (** Regular expression matching everything. *)
    val all : t

    (** Regular expression matching any single character. *)
    val allchar : t

    (** [star re] creates a regular expression matching zero or more occurrences
        of [re]. *)
    val star : t -> t

    (** [plus re] creates a regular expression matching one or more occurrences
        of [re]. *)
    val plus : t -> t

    (** [opt re] creates a regular expression matching zero or one occurrence of
        [re]. *)
    val opt : t -> t

    (** [complement re] creates a regular expression matching any string NOT
        matched by [re]. *)
    val complement : t -> t

    (** [range re1 re2] creates a regular expression matching any character in
        the range from [re1] to [re2]. *)
    val range : string expr -> string expr -> t

    (** [diff re1 re2] creates a regular expression matching any string matched
        by [re1] but NOT by [re2]. *)
    val diff : t -> t -> t

    (** [inter re1 re2] creates a regular expression matching any string matched
        by both [re1] and [re2]. *)
    val inter : t -> t -> t

    (** [loop ~min ~max re] creates a regular expression matching [re] repeated
        between [min] and [max] times. *)
    val loop : min:int -> max:int -> t -> t

    (** [union res] creates a regular expression matching any string matched by
        any of the regular expressions in [res]. *)
    val union : t list -> t

    (** [concat res] creates a regular expression matching the concatenation of
        the regular expressions in [res]. *)
    val concat : t list -> t

    val pp : t Fmt.t
  end
end

module Bitv : sig
  module type Width = sig
    type w

    val ty : Ty.t
  end

  module type S = sig
    type w

    type t = w expr

    val ty : w ty

    (** The bitvector value 0. *)
    val zero : t

    (** The bitvector value 1. *)
    val one : t

    val v : Bitvector.t -> t

    (** [of_int i] creates a bitvector term from an integer [i]. *)
    val of_int : int -> t

    val symbol : Symbol.t -> t

    (** [clz t] counts the leading zeros in [t]. *)
    val clz : t -> t

    (** [ctz t] counts the trailing zeros in [t]. *)
    val ctz : t -> t

    (** [popcnt t] counts the number of set bits (population count) in [t]. *)
    val popcnt : t -> t

    (** [neg t] computes the two's complement negation of [t]. *)
    val neg : t -> t

    (** [lognot t] computes the bitwise NOT of [t]. *)
    val lognot : t -> t

    (** [to_int ~signed t] converts the bitvector [t] to an integer term. If
        [signed] is true, [t] is treated as a 2's complement signed value. *)
    val to_int : signed:bool -> int expr -> t

    (** [add t1 t2] computes the bitwise addition [t1 + t2]. *)
    val add : t -> t -> t

    (** [sub t1 t2] computes the bitwise subtraction [t1 - t2]. *)
    val sub : t -> t -> t

    (** [mul t1 t2] computes the bitwise multiplication [t1 * t2]. *)
    val mul : t -> t -> t

    (** [div t1 t2] is integer division. *)
    val div : t -> t -> t

    (** [unsigned_div t1 t2] is explicitly unsigned integer division. *)
    val unsigned_div : t -> t -> t

    val logor : t -> t -> t

    val logand : t -> t -> t

    val logxor : t -> t -> t

    (** [shl t amount] shifts [t] left by [amount] bits. *)
    val shl : t -> t -> t

    (** [ashr t amount] performs an arithmetic shift right (preserving sign). *)
    val ashr : t -> t -> t

    (** [lshr t amount] performs a logical shift right (inserting zeros). *)
    val lshr : t -> t -> t

    (** [rem t1 t2] computes the signed remainder of [t1 / t2]. *)
    val rem : t -> t -> t

    (** [unsigned_rem t1 t2] computes the unsigned remainder of [t1 / t2]. *)
    val unsigned_rem : t -> t -> t

    (** [smod t1 t2] computes the signed modulus operator. *)
    val smod : t -> t -> t

    (** [rotate_left n t] rotates the bits of [t] to the left by [n]. *)
    val rotate_left : int -> t -> t

    (** [rotate_right n t] rotates the bits of [t] to the right by [n]. *)
    val rotate_right : int -> t -> t

    (** [ext_rotate_left t amount] rotates the bits of [t] to the left by
        [amount]. *)
    val ext_rotate_left : t -> t -> t

    (** [ext_rotate_right t amount] rotates the bits of [t] to the right by
        [amount]. *)
    val ext_rotate_right : t -> t -> t

    (** Alias for {!Bool.eq}. *)
    val eq : t -> t -> bool expr

    (** Negation of {!eq}. *)
    val ne : t -> t -> bool expr

    (** [lt t1 t2] is signed less-than. *)
    val lt : t -> t -> bool expr

    (** [lt_u t1 t2] is unsigned less-than. *)
    val lt_u : t -> t -> bool expr

    (** [le t1 t2] is signed less-than-or-equal. *)
    val le : t -> t -> bool expr

    (** [le t1 t2] is unsigned less-than-or-equal. *)
    val le_u : t -> t -> bool expr

    (** [concat t1 t2] concatenates [t1] (high bits) and [t2] (low bits).

        Example: [concat (v8 0xAA) (v8 0xBB)] results in [0xAABB] (16-bit). *)
    val concat : 'a expr -> 'b expr -> 'c expr

    (** [extract t ~high ~low] extracts the bits from index [high] down to[low]
        (inclusive).

        Example:[extract (i32 0xAABBCCDD) ~high:15 ~low:8] results in [0xCC]
        (8-bit). *)
    val extract : t -> high:int -> low:int -> 'a expr

    (** [zero_extend n t] extends [t] to a width of [width(t) + n] by padding
        with zeros. *)
    val zero_extend : int -> t -> 'a expr

    (** [sign_extend n t] extends [t] to a width of [width(t) + n] by
        replicating the sign bit. *)
    val sign_extend : int -> t -> 'a expr

    (** [to_bool t] returns true if [t] is non-zero, false otherwise. *)
    val to_bool : t -> bool expr

    (** [of_bool b] converts true to 1 and false to 0. *)
    val of_bool : bool expr -> t

    val pp : t Fmt.t
  end

  module Make (W : Width) : S with type w = W.w
end

(** SMT Arrays, parameterised by their index and element sorts.

    Array expressions have type [('i, 'e) array expr], with ['i] and ['e] being
    the index and element sorts respectively. *)
module Arrays : sig
  (** The type of arrays with index sort ['i] and element sort ['e]. *)
  type ('i, 'e) array

  (** [ty index elem] is the array type [(array index elem)]. *)
  val ty : 'i ty -> 'e ty -> ('i, 'e) array ty

  (** [symbol aty name] is the (uninterpreted) symbolic array constant [name] of
      type [aty]. *)
  val symbol : ('i, 'e) array ty -> string -> ('i, 'e) array expr

  (** [const aty default] is the constant array of type [aty] mapping every
      index to [default].

      {b Warning.} Supported by z3 and Bitwuzla, fails at encoding time for
      cvc5, Alt-Ergo and Colibri2. *)
  val const : ('i, 'e) array ty -> 'e expr -> ('i, 'e) array expr

  (** [select a i] retrieves the element of array [a] at index [i]. *)
  val select : ('i, 'e) array expr -> 'i expr -> 'e expr

  (** [store a i v] returns [a] with index [i] mapped to [v]. *)
  val store : ('i, 'e) array expr -> 'i expr -> 'e expr -> ('i, 'e) array expr
end

module Bitv8 : Bitv.S with type w = bitv8

module Bitv16 : Bitv.S with type w = bitv16

module Bitv32 : sig
  include Bitv.S with type w = bitv32

  (** [of_int32 i] creates a 32-bit vector from an OCaml [int32]. *)
  val of_int32 : int32 -> t

  (** [of_int8_s t] sign-extends an 8-bit vector to 32 bits. *)
  val of_int8_s : bitv8 expr -> t

  (** [of_int8_u t] zero-extends an 8-bit vector to 32 bits. *)
  val of_int8_u : bitv8 expr -> t

  (** [of_int16_s t] sign-extends a 16-bit vector to 32 bits. *)
  val of_int16_s : bitv16 expr -> t

  (** [of_int16_u t] zero-extends a 16-bit vector to 32 bits. *)
  val of_int16_u : bitv16 expr -> t

  (** [to_bytes t] splits the 32-bit vector into 4 bytes (little-endian). *)
  val to_bytes : t -> bitv8 expr list

  (** Truncate float to signed integer (raises exception on overflow/NaN). *)

  (** [trunc_f32_s_exn f] truncates a float32 to a signed integer. Raises
      {!Eval.Eval_error} exception on failure. *)
  val trunc_f32_s_exn : float32 expr -> t

  (** [trunc_f32_u_exn f] truncates a float32 to an unsigned integer. Raises
      {!Eval.Eval_error} exception on failure. *)
  val trunc_f32_u_exn : float32 expr -> t

  (** [trunc_f64_s_exn f] truncates a float64 to a signed integer. Raises
      {!Eval.Eval_error} exception on failure. *)
  val trunc_f64_s_exn : float64 expr -> t

  (** [trunc_f64_u_exn f] truncates a float64 to an unsigned integer. Raises
      {!Eval.Eval_error} exception on failure. *)
  val trunc_f64_u_exn : float64 expr -> t

  (** Truncate float to signed integer (returns result/error). *)

  (** [trunc_f32_s f] attempts to truncate a float32 to a signed integer. *)
  val trunc_f32_s :
    float32 expr -> (t, [> `Integer_overflow | `Conversion_to_integer ]) result

  (** [trunc_f32_u f] attempts to truncate a float32 to an unsigned integer. *)
  val trunc_f32_u :
    float32 expr -> (t, [> `Integer_overflow | `Conversion_to_integer ]) result

  (** [trunc_f64_s f] attempts to truncate a float64 to a signed integer. *)
  val trunc_f64_s :
    float64 expr -> (t, [> `Integer_overflow | `Conversion_to_integer ]) result

  (** [trunc_f64_u f] attempts to truncate a float64 to an unsigned integer. *)
  val trunc_f64_u :
    float64 expr -> (t, [> `Integer_overflow | `Conversion_to_integer ]) result

  (** Truncate with saturation (clamps to min/max on overflow, 0 on NaN). *)

  (** [trunc_sat_f32_s f] truncates a float32 to signed integer with saturation.
      (Clamps to min/max on overflow, 0 on NaN). *)
  val trunc_sat_f32_s : float32 expr -> t

  (** [trunc_sat_f32_u f] truncates a float32 to unsigned integer with
      saturation. (Clamps to min/max on overflow, 0 on NaN). *)
  val trunc_sat_f32_u : float32 expr -> t

  (** [trunc_sat_f64_s f] truncates a float64 to signed integer with saturation.
      (Clamps to min/max on overflow, 0 on NaN). *)
  val trunc_sat_f64_s : float64 expr -> t

  (** [trunc_sat_f64_u f] truncates a float64 to unsigned integer with
      saturation. (Clamps to min/max on overflow, 0 on NaN). *)
  val trunc_sat_f64_u : float64 expr -> t

  (** [reinterpret_f32 t] interprets the bits of a float32 as a bitv32. *)
  val reinterpret_f32 : float32 expr -> t

  (** [wrap_i64 t] discards the upper 32 bits of a 64-bit integer [t]. *)
  val wrap_i64 : bitv64 expr -> t

  (** [extend_s n t] sign-extends [t] by [n] bits. *)
  val extend_s : int -> t -> t
end

module Bitv64 : sig
  include Bitv.S with type w = bitv64

  (** [of_int64 i] creates a 64-bit vector from an OCaml [int64]. *)
  val of_int64 : int64 -> t

  (** [of_int32 t] zero-extends a 32-bit vector to 64 bits. *)
  val of_int32 : bitv32 expr -> t

  (** [to_int32 t] extracts the lower 32 bits of [t]. *)
  val to_int32 : t -> bitv32 expr

  (** [to_bytes t] splits the 64-bit vector into 8 bytes (little-endian). *)
  val to_bytes : t -> bitv8 expr list

  (** Truncate float to signed integer (raises exception on overflow/NaN). *)

  (** [trunc_f32_s_exn f] truncates a float32 to a signed integer. Raises
      {!Eval.Eval_error} exception on failure. *)
  val trunc_f32_s_exn : float32 expr -> t

  (** [trunc_f32_u_exn f] truncates a float32 to an unsigned integer. Raises
      {!Eval.Eval_error} exception on failure. *)
  val trunc_f32_u_exn : float32 expr -> t

  (** [trunc_f64_s_exn f] truncates a float64 to a signed integer. Raises
      {!Eval.Eval_error} exception on failure. *)
  val trunc_f64_s_exn : float64 expr -> t

  (** [trunc_f64_u_exn f] truncates a float64 to an unsigned integer. Raises
      {!Eval.Eval_error} exception on failure. *)
  val trunc_f64_u_exn : float64 expr -> t

  (** Truncate float to signed integer (returns result/error). *)

  (** [trunc_f32_s f] attempts to truncate a float32 to a signed integer. *)
  val trunc_f32_s :
    float32 expr -> (t, [> `Integer_overflow | `Conversion_to_integer ]) result

  (** [trunc_f32_u f] attempts to truncate a float32 to an unsigned integer. *)
  val trunc_f32_u :
    float32 expr -> (t, [> `Integer_overflow | `Conversion_to_integer ]) result

  (** [trunc_f64_s f] attempts to truncate a float64 to a signed integer. *)
  val trunc_f64_s :
    float64 expr -> (t, [> `Integer_overflow | `Conversion_to_integer ]) result

  (** [trunc_f64_u f] attempts to truncate a float64 to an unsigned integer. *)
  val trunc_f64_u :
    float64 expr -> (t, [> `Integer_overflow | `Conversion_to_integer ]) result

  (** Truncate with saturation (clamps to min/max on overflow, 0 on NaN). *)

  (** [trunc_sat_f32_s f] truncates a float32 to signed integer with saturation.
      (Clamps to min/max on overflow, 0 on NaN). *)
  val trunc_sat_f32_s : float32 expr -> t

  (** [trunc_sat_f32_u f] truncates a float32 to unsigned integer with
      saturation. (Clamps to min/max on overflow, 0 on NaN). *)
  val trunc_sat_f32_u : float32 expr -> t

  (** [trunc_sat_f64_s f] truncates a float64 to signed integer with saturation.
      (Clamps to min/max on overflow, 0 on NaN). *)
  val trunc_sat_f64_s : float64 expr -> t

  (** [trunc_sat_f64_u f] truncates a float64 to unsigned integer with
      saturation. (Clamps to min/max on overflow, 0 on NaN). *)
  val trunc_sat_f64_u : float64 expr -> t

  (** [reinterpret_f64 f] reinterprets the raw bits of [f] as a 64-bit integer.
  *)
  val reinterpret_f64 : float64 expr -> t

  val extend_s : int -> t -> t

  (** [extend_i32_s t] sign-extends a 32-bit vector to 64 bits. *)
  val extend_i32_s : bitv32 expr -> t

  (** [extend_i32_u t] zero-extends a 32-bit vector to 64 bits. *)
  val extend_i32_u : bitv32 expr -> t
end

module Bitv128 : sig
  include Bitv.S with type w = bitv128

  (** [to_bytes t] splits the 128-bit vector into 16 bytes (little-endian). *)
  val to_bytes : t -> bitv8 expr list

  (** [of_i8x16] constructs a 128-bit vector from sixteen 8-bit lanes. *)
  val of_i8x16 :
       bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> bitv8 expr
    -> t

  (** [to_i8x16] splits the 128-bit vector into sixteen 8-bit lanes. *)
  val to_i8x16 :
       t
    -> bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr
       * bitv8 expr

  (** [of_i16x8] constructs a 128-bit vector from eight 16-bit lanes. *)
  val of_i16x8 :
       bitv16 expr
    -> bitv16 expr
    -> bitv16 expr
    -> bitv16 expr
    -> bitv16 expr
    -> bitv16 expr
    -> bitv16 expr
    -> bitv16 expr
    -> t

  (** [to_i16x8] splits the 128-bit vector into eight 16-bit lanes. *)
  val to_i16x8 :
       t
    -> bitv16 expr
       * bitv16 expr
       * bitv16 expr
       * bitv16 expr
       * bitv16 expr
       * bitv16 expr
       * bitv16 expr
       * bitv16 expr

  (** [of_i32x4] constructs a 128-bit vector from four 32-bit lanes. *)
  val of_i32x4 : bitv32 expr -> bitv32 expr -> bitv32 expr -> bitv32 expr -> t

  (** [to_i32x4] splits the 128-bit vector into four 32-bit lanes. *)
  val to_i32x4 : t -> bitv32 expr * bitv32 expr * bitv32 expr * bitv32 expr

  (** [of_int64x2] constructs a 128-bit vector from two 64-bit integers. *)
  val of_int64x2 : int64 -> int64 -> t

  (** [of_i64x2] constructs a 128-bit vector from two 64-bit lanes. *)
  val of_i64x2 : bitv64 expr -> bitv64 expr -> t

  (** [to_i64x2] splits the 128-bit vector into two 64-bit terms. *)
  val to_i64x2 : t -> bitv64 expr * bitv64 expr

  val of_f32x4 :
    float32 expr -> float32 expr -> float32 expr -> float32 expr -> t

  val of_f64x2 : float64 expr -> float64 expr -> t

  val logor : t -> t -> t

  val logand : t -> t -> t

  val lognot : t -> t

  val andnot : t -> t -> t

  val logxor : t -> t -> t

  val bitselect : t -> t -> t -> t

  val replace_lane8 : int -> bitv32 expr -> t -> t

  val replace_lane16 : int -> bitv32 expr -> t -> t

  val replace_lane32 : int -> bitv32 expr -> t -> t

  val replace_lane64 : int -> bitv64 expr -> t -> t

  val extract_lane8 : int -> t -> bitv32 expr

  val extract_lane16 : int -> t -> bitv32 expr

  val extract_lane32 : int -> t -> bitv32 expr

  val extract_lane64 : int -> t -> bitv64 expr

  val any_true : t -> bool expr

  module I8x16 : sig
    val map : (bitv8 expr -> bitv8 expr) -> t -> t

    val mapi : (int -> bitv8 expr -> bitv8 expr) -> t -> t

    val map2 : (bitv8 expr -> bitv8 expr -> bitv8 expr) -> t -> t -> t

    val fold_left : ('acc -> bitv8 expr -> 'acc) -> 'acc -> t -> 'acc

    val eq : t -> t -> t

    val ne : t -> t -> t

    val splat : bitv32 expr -> t

    val bitmask : t -> bitv32 expr

    val add : t -> t -> t

    val sub : t -> t -> t

    val abs : t -> t

    val neg : t -> t

    val popcnt : t -> t

    val all_true : t -> bitv32 expr

    val lt_s : t -> t -> t

    val lt_u : t -> t -> t

    val gt_s : t -> t -> t

    val gt_u : t -> t -> t

    val le_s : t -> t -> t

    val le_u : t -> t -> t

    val ge_s : t -> t -> t

    val ge_u : t -> t -> t

    val shl : bitv32 expr -> t -> t

    val shr_s : bitv32 expr -> t -> t

    val shr_u : bitv32 expr -> t -> t

    val min_s : t -> t -> t

    val min_u : t -> t -> t

    val max_s : t -> t -> t

    val max_u : t -> t -> t

    val add_sat_s : t -> t -> t

    val add_sat_u : t -> t -> t

    val sub_sat_s : t -> t -> t

    val sub_sat_u : t -> t -> t

    val avgr_u : t -> t -> t

    val narrow_i16x8_s : t -> t -> t

    val narrow_i16x8_u : t -> t -> t

    val bitselect : t -> t -> t -> t

    val swizzle : t -> t -> t

    val extract_lane_s : int -> t -> bitv32 expr

    val extract_lane_u : int -> t -> bitv32 expr

    val replace_lane : int -> bitv32 expr -> t -> t

    val shuffle : int array -> t -> t -> t
  end

  module I16x8 : sig
    val map : (bitv16 expr -> bitv16 expr) -> t -> t

    val mapi : (int -> bitv16 expr -> bitv16 expr) -> t -> t

    val map2 : (bitv16 expr -> bitv16 expr -> bitv16 expr) -> t -> t -> t

    val fold_left : ('acc -> bitv16 expr -> 'acc) -> 'acc -> t -> 'acc

    val eq : t -> t -> t

    val ne : t -> t -> t

    val bitmask : t -> bitv32 expr

    val add : t -> t -> t

    val sub : t -> t -> t

    val mul : t -> t -> t

    val abs : t -> t

    val neg : t -> t

    val all_true : t -> bitv32 expr

    val lt_s : t -> t -> t

    val lt_u : t -> t -> t

    val gt_s : t -> t -> t

    val gt_u : t -> t -> t

    val le_s : t -> t -> t

    val le_u : t -> t -> t

    val ge_s : t -> t -> t

    val ge_u : t -> t -> t

    val min_s : t -> t -> t

    val min_u : t -> t -> t

    val max_s : t -> t -> t

    val max_u : t -> t -> t

    val add_sat_s : t -> t -> t

    val add_sat_u : t -> t -> t

    val sub_sat_s : t -> t -> t

    val sub_sat_u : t -> t -> t

    val q15mulr_sat_s : t -> t -> t

    val shl : bitv32 expr -> t -> t

    val shr_s : bitv32 expr -> t -> t

    val shr_u : bitv32 expr -> t -> t

    val avgr_u : t -> t -> t

    val narrow_i32x4_s : t -> t -> t

    val narrow_i32x4_u : t -> t -> t

    val extend_low_i8x16_s : t -> t

    val extend_low_i8x16_u : t -> t

    val extend_high_i8x16_s : t -> t

    val extend_high_i8x16_u : t -> t

    val extmul_low_i8x16_s : t -> t -> t

    val extmul_low_i8x16_u : t -> t -> t

    val extmul_high_i8x16_s : t -> t -> t

    val extmul_high_i8x16_u : t -> t -> t

    val extadd_pairwise_i8x16_s : t -> t

    val extadd_pairwise_i8x16_u : t -> t

    val extract_lane_s : int -> t -> bitv32 expr

    val extract_lane_u : int -> t -> bitv32 expr

    val replace_lane : int -> bitv32 expr -> t -> t

    val splat : bitv32 expr -> t
  end

  module I32x4 : sig
    val map : (bitv32 expr -> bitv32 expr) -> t -> t

    val mapi : (int -> bitv32 expr -> bitv32 expr) -> t -> t

    val map2 : (bitv32 expr -> bitv32 expr -> bitv32 expr) -> t -> t -> t

    val fold_left : ('acc -> bitv32 expr -> 'acc) -> 'acc -> t -> 'acc

    val eq : t -> t -> t

    val ne : t -> t -> t

    val splat : bitv32 expr -> t

    val bitmask : t -> bitv32 expr

    val add : t -> t -> t

    val sub : t -> t -> t

    val mul : t -> t -> t

    val neg : t -> t

    val abs : t -> t

    val all_true : t -> bitv32 expr

    val lt_s : t -> t -> t

    val lt_u : t -> t -> t

    val gt_s : t -> t -> t

    val gt_u : t -> t -> t

    val le_s : t -> t -> t

    val le_u : t -> t -> t

    val ge_s : t -> t -> t

    val ge_u : t -> t -> t

    val min_s : t -> t -> t

    val min_u : t -> t -> t

    val max_s : t -> t -> t

    val max_u : t -> t -> t

    val shl : bitv32 expr -> t -> t

    val shr_s : bitv32 expr -> t -> t

    val shr_u : bitv32 expr -> t -> t

    val extend_low_i16x8_s : t -> t

    val extend_low_i16x8_u : t -> t

    val extend_high_i16x8_s : t -> t

    val extend_high_i16x8_u : t -> t

    val extmul_low_i16x8_s : t -> t -> t

    val extmul_low_i16x8_u : t -> t -> t

    val extmul_high_i16x8_s : t -> t -> t

    val extmul_high_i16x8_u : t -> t -> t

    val extadd_pairwise_i16x8_s : t -> t

    val extadd_pairwise_i16x8_u : t -> t

    val dot_i16x8_s : t -> t -> t

    val trunc_sat_f32x4_s : t -> t

    val trunc_sat_f32x4_u : t -> t

    val trunc_sat_f64x2_s_zero : t -> t

    val trunc_sat_f64x2_u_zero : t -> t

    val extract_lane : int -> t -> bitv32 expr

    val replace_lane : int -> bitv32 expr -> t -> t
  end

  module I64x2 : sig
    val map : (bitv64 expr -> bitv64 expr) -> t -> t

    val mapi : (int -> bitv64 expr -> bitv64 expr) -> t -> t

    val map2 : (bitv64 expr -> bitv64 expr -> bitv64 expr) -> t -> t -> t

    val fold_left : ('acc -> bitv64 expr -> 'acc) -> 'acc -> t -> 'acc

    val eq : t -> t -> t

    val ne : t -> t -> t

    val splat : bitv64 expr -> t

    val bitmask : t -> bitv32 expr

    val add : t -> t -> t

    val sub : t -> t -> t

    val mul : t -> t -> t

    val neg : t -> t

    val abs : t -> t

    val all_true : t -> bitv32 expr

    val lt_s : t -> t -> t

    val gt_s : t -> t -> t

    val le_s : t -> t -> t

    val ge_s : t -> t -> t

    val shl : bitv32 expr -> t -> t

    val shr_s : bitv32 expr -> t -> t

    val shr_u : bitv32 expr -> t -> t

    val extend_low_i32x4_s : t -> t

    val extend_low_i32x4_u : t -> t

    val extend_high_i32x4_s : t -> t

    val extend_high_i32x4_u : t -> t

    val extmul_low_i32x4_s : t -> t -> t

    val extmul_low_i32x4_u : t -> t -> t

    val extmul_high_i32x4_s : t -> t -> t

    val extmul_high_i32x4_u : t -> t -> t

    val extract_lane : int -> t -> bitv64 expr

    val replace_lane : int -> bitv64 expr -> t -> t
  end

  module F32x4 : sig
    val abs : t -> t

    val neg : t -> t

    val sqrt : t -> t

    val add : t -> t -> t

    val sub : t -> t -> t

    val mul : t -> t -> t

    val div : t -> t -> t

    val min : t -> t -> t

    val max : t -> t -> t

    val pmin : t -> t -> t

    val pmax : t -> t -> t

    val eq : t -> t -> t

    val ne : t -> t -> t

    val lt : t -> t -> t

    val gt : t -> t -> t

    val le : t -> t -> t

    val ge : t -> t -> t

    val ceil : t -> t

    val floor : t -> t

    val trunc : t -> t

    val nearest : t -> t

    val splat : float32 expr -> t

    val convert_i32x4_s : t -> t

    val convert_i32x4_u : t -> t

    val convert_low_i32x4_s : t -> t

    val convert_low_i32x4_u : t -> t

    val convert_high_i32x4_s : t -> t

    val convert_high_i32x4_u : t -> t

    val demote_f64x2_zero : t -> t

    val extract_lane : int -> t -> float32 expr

    val replace_lane : int -> float32 expr -> t -> t
  end

  module F64x2 : sig
    val abs : t -> t

    val neg : t -> t

    val sqrt : t -> t

    val add : t -> t -> t

    val sub : t -> t -> t

    val mul : t -> t -> t

    val div : t -> t -> t

    val min : t -> t -> t

    val max : t -> t -> t

    val pmin : t -> t -> t

    val pmax : t -> t -> t

    val eq : t -> t -> t

    val ne : t -> t -> t

    val lt : t -> t -> t

    val gt : t -> t -> t

    val le : t -> t -> t

    val ge : t -> t -> t

    val ceil : t -> t

    val floor : t -> t

    val trunc : t -> t

    val nearest : t -> t

    val splat : float64 expr -> t

    val convert_low_i32x4_s : t -> t

    val convert_low_i32x4_u : t -> t

    val convert_high_i32x4_s : t -> t

    val convert_high_i32x4_u : t -> t

    val promote_low_f32x4 : t -> t

    val extract_lane : int -> t -> float64 expr

    val replace_lane : int -> float64 expr -> t -> t
  end
end

module Float32 : sig
  type t = float32 expr

  val zero : t

  (** [v bits] creates a float32 from the raw integer bits. *)
  val v : int32 -> t

  (** [of_float f] creates a float32 from an OCaml float value. *)
  val of_float : float -> t

  (** [of_int32_bits bits] is an alias for {!v}. *)
  val of_int32_bits : int32 -> t

  val symbol : Symbol.t -> t

  (** [neg t] constructs the negation of the floating-point term [t]. *)
  val neg : t -> t

  (** [abs t] constructs the absolute value of the floating-point term [t]. *)
  val abs : t -> t

  (** [sqrt t] constructs the square root of the floating-point term [t]. *)
  val sqrt : t -> t

  (** [is_normal t] checks if [t] is a normal floating point number (not zero,
      subnormal, infinite, or NaN). *)
  val is_normal : t -> bool expr

  (** [is_subnormal t] checks if [t] is a subnormal (denormal) number. *)
  val is_subnormal : t -> bool expr

  (** [is_negative t] checks if the sign bit of [t] is set. *)
  val is_negative : t -> bool expr

  (** [is_positive t] checks if the sign bit of [t] is unset. *)
  val is_positive : t -> bool expr

  (** [is_infinite t] checks if [t] is +Inf or -Inf. *)
  val is_infinite : t -> bool expr

  (** [is_zero t] checks if [t] is +0.0 or -0.0. *)
  val is_zero : t -> bool expr

  (** [is_nan t] checks if [t] is Not-a-Number (NaN). *)
  val is_nan : t -> bool expr

  (** [ceil t] rounds [t] to the nearest integer towards positive infinity. *)
  val ceil : t -> t

  (** [floor t] rounds [t] to the nearest integer towards negative infinity. *)
  val floor : t -> t

  (** [trunc t] rounds [t] to the nearest integer towards zero. *)
  val trunc : t -> t

  (** [nearest t] rounds [t] to the nearest integer (ties to even). *)
  val nearest : t -> t

  (** [add t1 t2] computes [t1 + t2]. *)
  val add : t -> t -> t

  (** [sub t1 t2] computes [t1 - t2]. *)
  val sub : t -> t -> t

  (** [mul t1 t2] computes [t1 * t2]. *)
  val mul : t -> t -> t

  (** [div t1 t2] computes [t1 / t2]. *)
  val div : t -> t -> t

  (** [min t1 t2] constructs the minimum of the floating-point terms [t1] and
      [t2]. *)
  val min : t -> t -> t

  (** [max t1 t2] constructs the maximum of the floating-point terms [t1] and
      [t2]. *)
  val max : t -> t -> t

  (** [rem t1 t2] constructs the remainder of the floating-point terms [t1] and
      [t2]. *)
  val rem : t -> t -> t

  (** [copy_sign x y] returns [x] with the sign of [y]. *)
  val copy_sign : t -> t -> t

  (** [eq t1 t2] performs IEEE-754 equality comparison. *)
  val eq : t -> t -> bool expr

  (** [ne t1 t2] performs IEEE-754 inequality comparison. *)
  val ne : t -> t -> bool expr

  (** [lt t1 t2] performs IEEE-754 less-than comparison. *)
  val lt : t -> t -> bool expr

  (** [le t1 t2] performs IEEE-754 less-than-or-equal comparison. *)
  val le : t -> t -> bool expr

  (** [convert_i32_s t] converts a signed 32-bit integer to float32. *)
  val convert_i32_s : bitv32 expr -> t

  (** [convert_i32_u t] converts an unsigned 32-bit integer to float32. *)
  val convert_i32_u : bitv32 expr -> t

  (** [convert_i64_s t] converts a signed 64-bit integer to float32. *)
  val convert_i64_s : bitv64 expr -> t

  (** [convert_i64_u t] converts an unsigned 64-bit integer to float32. *)
  val convert_i64_u : bitv64 expr -> t

  (** [demote_f64 t] converts a float64 to float32 (may lose precision). *)
  val demote_f64 : float64 expr -> t

  (** [reinterpret_i32 i] reinterprets the bits of a 32-bit integer as a
      float32. *)
  val reinterpret_i32 : bitv32 expr -> t

  (** [to_bv t] reinterprets the float32 [t] as a raw 32-bit bitvector. *)
  val to_bv : t -> bitv32 expr

  val pp : t Fmt.t
end

module Float64 : sig
  type t = float64 expr

  val zero : t

  (** [v bits] creates a float64 from the raw integer bits. *)
  val v : int64 -> t

  (** [of_float f] creates a float64 from an OCaml float value. *)
  val of_float : float -> t

  val symbol : Symbol.t -> t

  (** [neg t] constructs the negation of the floating-point term [t]. *)
  val neg : t -> t

  (** [abs t] constructs the absolute value of the floating-point term [t]. *)
  val abs : t -> t

  (** [sqrt t] constructs the square root of the floating-point term [t]. *)
  val sqrt : t -> t

  (** [is_normal t] checks if [t] is a normal floating point number (not zero,
      subnormal, infinite, or NaN). *)
  val is_normal : t -> bool expr

  (** [is_subnormal t] checks if [t] is a subnormal (denormal) number. *)
  val is_subnormal : t -> bool expr

  (** [is_negative t] checks if the sign bit of [t] is set. *)
  val is_negative : t -> bool expr

  (** [is_positive t] checks if the sign bit of [t] is unset. *)
  val is_positive : t -> bool expr

  (** [is_infinite t] checks if [t] is +Inf or -Inf. *)
  val is_infinite : t -> bool expr

  (** [is_zero t] checks if [t] is +0.0 or -0.0. *)
  val is_zero : t -> bool expr

  (** [is_nan t] checks if [t] is Not-a-Number (NaN). *)
  val is_nan : t -> bool expr

  (** [ceil t] rounds [t] to the nearest integer towards positive infinity. *)
  val ceil : t -> t

  (** [floor t] rounds [t] to the nearest integer towards negative infinity. *)
  val floor : t -> t

  (** [trunc t] rounds [t] to the nearest integer towards zero. *)
  val trunc : t -> t

  (** [nearest t] rounds [t] to the nearest integer (ties to even). *)
  val nearest : t -> t

  (** [add t1 t2] computes [t1 + t2]. *)
  val add : t -> t -> t

  (** [sub t1 t2] computes [t1 - t2]. *)
  val sub : t -> t -> t

  (** [mul t1 t2] computes [t1 * t2]. *)
  val mul : t -> t -> t

  (** [div t1 t2] computes [t1 / t2]. *)
  val div : t -> t -> t

  (** [min t1 t2] constructs the minimum of the floating-point terms [t1] and
      [t2]. *)
  val min : t -> t -> t

  (** [max t1 t2] constructs the maximum of the floating-point terms [t1] and
      [t2]. *)
  val max : t -> t -> t

  (** [rem t1 t2] constructs the remainder of the floating-point terms [t1] and
      [t2]. *)
  val rem : t -> t -> t

  (** [copy_sign x y] returns [x] with the sign of [y]. *)
  val copy_sign : t -> t -> t

  (** [eq t1 t2] performs IEEE-754 equality comparison. *)
  val eq : t -> t -> bool expr

  (** [ne t1 t2] performs IEEE-754 inequality comparison. *)
  val ne : t -> t -> bool expr

  (** [lt t1 t2] performs IEEE-754 less-than comparison. *)
  val lt : t -> t -> bool expr

  (** [le t1 t2] performs IEEE-754 less-than-or-equal comparison. *)
  val le : t -> t -> bool expr

  (** [convert_i32_s t] converts a signed 32-bit integer to float64. *)
  val convert_i32_s : bitv32 expr -> t

  (** [convert_i32_u t] converts an unsigned 32-bit integer to float64. *)
  val convert_i32_u : bitv32 expr -> t

  (** [convert_i64_s t] converts a signed 64-bit integer to float64. *)
  val convert_i64_s : bitv64 expr -> t

  (** [convert_i64_u t] converts an unsigned 64-bit integer to float64. *)
  val convert_i64_u : bitv64 expr -> t

  (** [promote_f32 t] converts a float32 to float64 (exact conversion). *)
  val promote_f32 : float32 expr -> t

  (** [reinterpret_i64 i] reinterprets the bits of a 64-bit integer as a
      float64. *)
  val reinterpret_i64 : bitv64 expr -> t

  (** [to_bv t] reinterprets the float64 [t] as a raw 64-bit bitvector. *)
  val to_bv : t -> bitv64 expr

  val pp : t Fmt.t
end

(** Typed function builders for SMT usage.

    This module provides a GADT-based combinator library to define SMT functions
    with OCaml-native typing. It uses right-associative operators to preserve
    argument ordering. *)
module Func : sig
  (** [('fn, 'ret) t] represents a function signature specification.

      - ['fn]: The resulting OCaml function type (e.g.,
        [int expr -> bool expr]).
      - ['ret]: The SMT return type (e.g., [bool]). *)
  type ('fn, 'ret) t

  (** [ret ty] defines the end of a signature and specifies the return type.

      Example: [ret Types.bool] creates a signature that results in a
      [bool expr]. *)
  val ret : 'r ty -> ('r expr, 'r) t

  (** [arg_ty @-> next_sig] prepends an argument to the function signature.

      This operator is {b Right-Associative}.

      Example: [Types.int @-> Types.real @-> returning Types.bool]

      Creates a signature for: [int expr -> real expr -> bool expr]. *)
  val ( @-> ) : 'a ty -> ('fn, 'r) t -> ('a expr -> 'fn, 'r) t

  (** [make name signature] constructs the typed OCaml function.

      It accepts a name for the SMT function and a signature specification. It
      returns a curried OCaml function that builds the SMT application term.

      Usage:
      {@ocaml[
      let f = Func.make "f" @@ Types.int @-> returning Types.bool

      let x = symbol Types.int "x"

      let res : bool expr = f x
      ]} *)
  val make : string -> ('fn, 'r) t -> 'fn
end

(** Typed solver API.

    This module mirrors {!module:Smtml.Solver}: solvers are parameterised by the
    mapping module of a backend and are created through the
    {!module:Smtml.Typed.Solver.Batch}, {!module:Smtml.Typed.Solver.Cached}, or
    {!module:Smtml.Typed.Solver.Incremental} functors. Operations that may fail
    return [Error (Solver_error ...)] instead of raising {!Solver_error.E}. *)
module Solver : sig
  (** The typed solver interface. *)
  module type S = sig
    (** The type of typed solvers. *)
    type t

    (** [solver_time] tracks the time spent inside the SMT solver. *)
    val solver_time : float ref

    (** [solver_count] tracks the number of queries made to the SMT solver. *)
    val solver_count : int ref

    (** [pp_statistics fmt solver] pretty-prints the statistics of [solver]. *)
    val pp_statistics : t Fmt.t

    (** [create ?params ?logic ()] creates a new solver. Returns [Error error]
        if the backend is not installed or if the solver fails during
        initialisation. *)
    val create :
      ?params:Params.t -> ?logic:Logic.t -> unit -> (t, Solver_error.t) result

    (** [interrupt solver] interrupts the current solver operation. *)
    val interrupt : t -> (unit, Solver_error.t) result

    (** [was_interrupted solver] is [true] if [interrupt] was called on
        [solver]. *)
    val was_interrupted : t -> (bool, Solver_error.t) result

    (** [clone solver] creates a copy of [solver]. *)
    val clone : t -> (t, Solver_error.t) result

    (** [push solver] creates a backtracking point. *)
    val push : t -> (unit, Solver_error.t) result

    (** [pop solver n] backtracks [n] backtracking points. *)
    val pop : t -> int -> (unit, Solver_error.t) result

    (** [reset solver] removes all assertions from [solver]. *)
    val reset : t -> (unit, Solver_error.t) result

    (** [add solver exprs] asserts the constraints [exprs]. *)
    val add : t -> bool expr list -> (unit, Solver_error.t) result

    (** [get_statistics solver] retrieves statistics from [solver]. *)
    val get_statistics : t -> (Statistics.t, Solver_error.t) result

    (** [check solver exprs] checks the satisfiability of the assertions in
        [solver] under the assumptions [exprs]. *)
    val check :
         t
      -> bool expr list
      -> ([ `Sat | `Unsat | `Unknown ], Solver_error.t) result

    (** [get_value solver expr] retrieves the model value of [expr]. Requires
        that the last {!val:check} returned [`Sat]. *)
    val get_value : t -> 'a expr -> ('a expr, Solver_error.t) result

    (** [model ?symbols solver] retrieves the model of the last {!val:check}
        query. If [?symbols] is provided, only the values of the specified
        symbols are included. *)
    val model :
      ?symbols:Symbol.t list -> t -> (Model.t option, Solver_error.t) result

    (** [get_sat_model ?symbols solver exprs] checks the satisfiability of
        [exprs] and returns the model when the result is [`Sat]. *)
    val get_sat_model :
         ?symbols:Symbol.t list
      -> t
      -> bool expr list
      -> ([ `Model of Model.t | `Unsat | `Unknown ], Solver_error.t) result
  end

  (** [Batch (M) ()] is a typed batch solver over a fresh instance of the
      mappings [M]. Constraints are delayed until a call to {!val:S.check},
      {!val:S.get_value}, or {!val:S.model}.

      The final [()] makes this a generative functor: every application creates
      a fresh mappings instance and therefore an independent backend context.
      This is useful for running solvers in parallel. *)
  module Batch (_ : Mappings_intf.S_with_fresh) () : S

  (** [Cached (M) ()] is a typed cached solver over a fresh instance of the
      mappings [M]. *)
  module Cached (_ : Mappings_intf.S_with_fresh) () : S

  (** [Incremental (M) ()] is a typed incremental solver over a fresh instance
      of the mappings [M]. *)
  module Incremental (_ : Mappings_intf.S_with_fresh) () : S
end
