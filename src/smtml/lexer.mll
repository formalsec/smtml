(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2024 formalsec *)
(* Written by the Smtml programmers *)

{
open Ty
open Lexing
open Parser

exception SyntaxError of string

let keywords =
  let tbl = Hashtbl.create 256 in
  Array.iter
    (fun (k, v) -> Hashtbl.add tbl k v)
    [| ("int" , TYPE (Ty_int))
     ; ("real", TYPE (Ty_real))
     ; ("bool", TYPE (Ty_bool))
     ; ("str" , TYPE (Ty_str))
     ; ("i8" , TYPE (Ty_bitv 8))
     ; ("i32" , TYPE (Ty_bitv 32))
     ; ("i64" , TYPE (Ty_bitv 64))
     ; ("f32" , TYPE (Ty_fp 32))
     ; ("f64" , TYPE (Ty_fp 64))
     ; ("not", UNARY (Ty_bool, Not))
     ; ("bool.not", UNARY (Ty_bool, Not)) (* To deprecate *)
     ; ("and", BINARY (Ty_bool, And))
     ; ("bool.and", BINARY (Ty_bool, And)) (* To deprecate *)
     ; ("or", BINARY (Ty_bool, Or))
     ; ("bool.or", BINARY (Ty_bool, Or)) (* To deprecate *)
     ; ("xor", BINARY (Ty_bool, Xor))
     ; ("bool.xor", BINARY (Ty_bool, Xor))
     ; ("=>", BINARY (Ty_bool, Implies))
     ; ("bool.=>", BINARY (Ty_bool, Implies))
     ; ("implies", BINARY (Ty_bool, Implies))
     ; ("bool.implies", BINARY (Ty_bool, Implies))
     ; ("=", RELOP (Ty_bool, Eq))
     ; ("bool.eq", RELOP (Ty_bool, Eq)) (* To deprecate *)
     ; ("distinct", RELOP (Ty_bool, Ne))
     ; ("bool.ne", RELOP (Ty_bool, Ne)) (* To deprecate *)
     ; ("ite", TERNARY (Ty_bool, Ite))
     ; ("bool.ite", TERNARY (Ty_bool, Ite)) (* To deprecate *)
     ; ("int.neg", UNARY (Ty_int, Neg))
     ; ("int.add", BINARY (Ty_int, Add))
     ; ("int.sub", BINARY (Ty_int, Sub))
     ; ("int.div", BINARY (Ty_int, Div))
     ; ("int.div_s", BINARY (Ty_int, Div))
     ; ("int.mul", BINARY (Ty_int, Mul))
     ; ("int.rem", BINARY (Ty_int, Rem))
     ; ("int.rem_s", BINARY (Ty_int, Rem))
     ; ("int.mod", BINARY (Ty_int, Mod))
     ; ("int.pow", BINARY (Ty_int, Pow))
     ; ("int.eq", RELOP (Ty_bool, Eq))
     ; ("int.ne", RELOP (Ty_bool, Ne))
     ; ("int.lt", RELOP (Ty_int, Lt))
     ; ("int.lt_s", RELOP (Ty_int, Lt))
     ; ("int.le", RELOP (Ty_int, Le))
     ; ("int.le_s", RELOP (Ty_int, Le))
     ; ("int.reinterpret_real", CVTOP (Ty_int, Reinterpret_float))
     ; ("real.neg", UNARY (Ty_real, Neg))
     ; ("real.abs", UNARY (Ty_real, Abs))
     ; ("real.sqrt", UNARY (Ty_real, Sqrt))
     ; ("real.nearest", UNARY (Ty_real, Nearest))
     ; ("real.is_nan", UNARY (Ty_real, Is_nan))
     ; ("real.add", BINARY (Ty_real, Add))
     ; ("real.sub", BINARY (Ty_real, Sub))
     ; ("real.div", BINARY (Ty_real, Div))
     ; ("real.div_s", BINARY (Ty_real, Div))
     ; ("real.mul", BINARY (Ty_real, Mul))
     ; ("real.rem", BINARY (Ty_real, Rem))
     ; ("real.rem_s", BINARY (Ty_real, Rem))
     ; ("real.min", BINARY (Ty_real, Min))
     ; ("real.max", BINARY (Ty_real, Max))
     ; ("real.eq", RELOP (Ty_bool, Eq))
     ; ("real.ne", RELOP (Ty_bool, Ne))
     ; ("real.lt", RELOP (Ty_real, Lt))
     ; ("real.lt_s", RELOP (Ty_real, Lt))
     ; ("real.le", RELOP (Ty_real, Le))
     ; ("real.le_s", RELOP (Ty_real, Le))
     ; ("real.reinterpret_int", CVTOP (Ty_real, Reinterpret_int))
     ; ("real.to_string", CVTOP (Ty_real, ToString))
     ; ("real.of_string", CVTOP (Ty_real, OfString))
     ; ("str.len", UNARY (Ty_str, Length))
     ; ("str.at", BINARY (Ty_str, At))
     ; ("str.++", NARY (Ty_str, Concat))
     ; ("str.prefixof", BINARY (Ty_str, String_prefix))
     ; ("str.suffixof", BINARY (Ty_str, String_suffix))
     ; ("str.contains", BINARY (Ty_str, String_contains))
     ; ("str.substr", TERNARY (Ty_str, String_extract))
     ; ("str.replace", TERNARY (Ty_str, String_replace))
     ; ("str.indexof", TERNARY (Ty_str, String_index))
     ; ("str.to_code", CVTOP (Ty_str, String_to_code))
     ; ("str.from_code", CVTOP (Ty_str, String_from_code))
     ; ("str.to_int", CVTOP (Ty_str, String_to_int))
     ; ("str.from_int", CVTOP (Ty_str, String_from_int))
     ; ("i32.neg", UNARY (Ty_bitv 32, Neg))
     ; ("i32.clz", UNARY (Ty_bitv 32, Clz))
     ; ("i32.ctz", UNARY (Ty_bitv 32, Ctz))
     ; ("i32.not", UNARY (Ty_bitv 32, Not))
     ; ("i32.popcnt", UNARY (Ty_bitv 32, Popcnt))
     ; ("i32.add", BINARY (Ty_bitv 32, Add))
     ; ("i32.sub", BINARY (Ty_bitv 32, Sub))
     ; ("i32.div", BINARY (Ty_bitv 32, Div))
     ; ("i32.div_s", BINARY (Ty_bitv 32, Div))
     ; ("i32.div_u", BINARY (Ty_bitv 32, DivU))
     ; ("i32.and", BINARY (Ty_bitv 32, And))
     ; ("i32.or", BINARY (Ty_bitv 32, Or))
     ; ("i32.xor", BINARY (Ty_bitv 32, Xor))
     ; ("i32.mul", BINARY (Ty_bitv 32, Mul))
     ; ("i32.shl", BINARY (Ty_bitv 32, Shl))
     ; ("i32.shr", BINARY (Ty_bitv 32, ShrA))
     ; ("i32.shr_s", BINARY (Ty_bitv 32, ShrA))
     ; ("i32.shr_u", BINARY (Ty_bitv 32, ShrL))
     ; ("i32.rem", BINARY (Ty_bitv 32, Rem))
     ; ("i32.rem_s", BINARY (Ty_bitv 32, Rem))
     ; ("i32.rem_u", BINARY (Ty_bitv 32, RemU))
     ; ("i32.mod", BINARY (Ty_bitv 32, Mod))
     ; ("i32.rotr", FAKE_BINARY (Ty_bitv 32, Rotr 0))
     ; ("i32.rotl", FAKE_BINARY (Ty_bitv 32, Rotl 0))
     ; ("i32.ext_rotr", BINARY (Ty_bitv 32, Ext_rotr))
     ; ("i32.ext_rotl", BINARY (Ty_bitv 32, Ext_rotl))
     (* SMT-LIB shifts, kept distinct from the Wasm-flavoured i32.shl/shr_*
        so that printed queries round-trip without changing their meaning. *)
     ; ("i32.bvshl", BINARY (Ty_bitv 32, Bvshl))
     ; ("i32.bvlshr", BINARY (Ty_bitv 32, Bvlshr))
     ; ("i32.bvashr", BINARY (Ty_bitv 32, Bvashr))
     ; ("i32.eq", RELOP (Ty_bool, Eq))
     ; ("i32.ne", RELOP (Ty_bool, Ne))
     ; ("i32.lt_u", RELOP (Ty_bitv 32, LtU))
     ; ("i32.lt", RELOP (Ty_bitv 32, Lt))
     ; ("i32.lt_s", RELOP (Ty_bitv 32, Lt))
     ; ("i32.le_u", RELOP (Ty_bitv 32, LeU))
     ; ("i32.le", RELOP (Ty_bitv 32, Le))
     ; ("i32.le_s", RELOP (Ty_bitv 32, Le))
     ; ("i32.to_bool", CVTOP (Ty_bitv 32, ToBool))
     ; ("i32.of_bool", CVTOP (Ty_bitv 32, OfBool))
     ; ("i32.trunc_f32_s",  CVTOP (Ty_bitv 32, TruncSF32))
     ; ("i32.trunc_f32_u", CVTOP (Ty_bitv 32, TruncUF32))
     ; ("i32.trunc_f64_s", CVTOP (Ty_bitv 32, TruncSF64))
     ; ("i32.trunc_f64_u", CVTOP (Ty_bitv 32, TruncUF64))
     ; ("i32.trunc_sat_f32_s",  CVTOP (Ty_bitv 32, Trunc_sat_f32_s))
     ; ("i32.trunc_sat_f32_u", CVTOP (Ty_bitv 32, Trunc_sat_f32_u))
     ; ("i32.trunc_sat_f64_s", CVTOP (Ty_bitv 32, Trunc_sat_f64_s))
     ; ("i32.trunc_sat_f64_u", CVTOP (Ty_bitv 32, Trunc_sat_f64_u))
     ; ("i32.reinterpret_float", CVTOP (Ty_bitv 32, Reinterpret_float))
     ; ("i32.wrap_i64", CVTOP (Ty_bitv 32, WrapI64))
     ; ("i32.extend_i16_s", CVTOP (Ty_bitv 32, Sign_extend 16))
     ; ("i32.extend_i16_u", CVTOP (Ty_bitv 32, Zero_extend 16))
     ; ("i32.extend_i24_s", CVTOP (Ty_bitv 32, Sign_extend 24))
     ; ("i32.extend_i24_u", CVTOP (Ty_bitv 32, Zero_extend 24))

     ; ("i64.neg", UNARY (Ty_bitv 64, Neg))
     ; ("i64.clz", UNARY (Ty_bitv 64, Clz))
     ; ("i64.ctz", UNARY (Ty_bitv 64, Ctz))
     ; ("i64.not", UNARY (Ty_bitv 64, Not))
     ; ("i64.popcnt", UNARY (Ty_bitv 64, Popcnt))
     ; ("i64.add", BINARY (Ty_bitv 64, Add))
     ; ("i64.sub", BINARY (Ty_bitv 64, Sub))
     ; ("i64.div", BINARY (Ty_bitv 64, Div))
     ; ("i64.div_s", BINARY (Ty_bitv 64, Div))
     ; ("i64.div_u", BINARY (Ty_bitv 64, DivU))
     ; ("i64.and", BINARY (Ty_bitv 64, And))
     ; ("i64.or", BINARY (Ty_bitv 64, Or))
     ; ("i64.xor", BINARY (Ty_bitv 64, Xor))
     ; ("i64.mul", BINARY (Ty_bitv 64, Mul))
     ; ("i64.shl", BINARY (Ty_bitv 64, Shl))
     ; ("i64.shr", BINARY (Ty_bitv 64, ShrA))
     ; ("i64.shr_s", BINARY (Ty_bitv 64, ShrA))
     ; ("i64.shr_u", BINARY (Ty_bitv 64, ShrL))
     ; ("i64.rem", BINARY (Ty_bitv 64, Rem))
     ; ("i64.rem_s", BINARY (Ty_bitv 64, Rem))
     ; ("i64.rem_u", BINARY (Ty_bitv 64, RemU))
     ; ("i64.mod", BINARY (Ty_bitv 64, Mod))
     ; ("i64.rotr", FAKE_BINARY (Ty_bitv 64, Rotr 0))
     ; ("i64.rotl", FAKE_BINARY (Ty_bitv 64, Rotl 0))
     ; ("i64.ext_rotr", BINARY (Ty_bitv 64, Ext_rotr))
     ; ("i64.ext_rotl", BINARY (Ty_bitv 64, Ext_rotl))
     ; ("i64.bvshl", BINARY (Ty_bitv 64, Bvshl))
     ; ("i64.bvlshr", BINARY (Ty_bitv 64, Bvlshr))
     ; ("i64.bvashr", BINARY (Ty_bitv 64, Bvashr))
     ; ("i64.eq", RELOP (Ty_bool, Eq))
     ; ("i64.ne", RELOP (Ty_bool, Ne))
     ; ("i64.lt_u", RELOP (Ty_bitv 64, LtU))
     ; ("i64.lt", RELOP (Ty_bitv 64, Lt))
     ; ("i64.lt_s", RELOP (Ty_bitv 64, Lt))
     ; ("i64.le_u", RELOP (Ty_bitv 64, LeU))
     ; ("i64.le", RELOP (Ty_bitv 64, Le))
     ; ("i64.le_s", RELOP (Ty_bitv 64, Le))
     ; ("i64.trunc_f32_s",  CVTOP (Ty_bitv 64, TruncSF32))
     ; ("i64.trunc_f32_u", CVTOP (Ty_bitv 64, TruncUF32))
     ; ("i64.trunc_f64_s", CVTOP (Ty_bitv 64, TruncSF64))
     ; ("i64.trunc_f64_u", CVTOP (Ty_bitv 64, TruncUF64))
     ; ("i64.trunc_sat_f32_s",  CVTOP (Ty_bitv 64, Trunc_sat_f32_s))
     ; ("i64.trunc_sat_f32_u", CVTOP (Ty_bitv 64, Trunc_sat_f32_u))
     ; ("i64.trunc_sat_f64_s", CVTOP (Ty_bitv 64, Trunc_sat_f64_s))
     ; ("i64.trunc_sat_f64_u", CVTOP (Ty_bitv 64, Trunc_sat_f64_u))
     ; ("i64.reinterpret_float", CVTOP (Ty_bitv 64, Reinterpret_float))
     ; ("i64.extend_i32_s", CVTOP (Ty_bitv 64, Sign_extend 32))
     ; ("i64.extend_i32_u", CVTOP (Ty_bitv 64, Zero_extend 32))
     ; ("f32.neg", UNARY (Ty_fp 32, Neg))
     ; ("f32.abs", UNARY (Ty_fp 32, Abs))
     ; ("f32.sqrt", UNARY (Ty_fp 32, Sqrt))
     ; ("f32.nearest",UNARY (Ty_fp 32, Nearest) )
     ; ("f32.is_nan", UNARY (Ty_fp 32, Is_nan))
     ; ("f32.isNormal", UNARY (Ty_fp 32, Is_normal))
     ; ("f32.isSubnormal", UNARY (Ty_fp 32, Is_subnormal))
     ; ("f32.isNegative", UNARY (Ty_fp 32, Is_negative))
     ; ("f32.isPositive", UNARY (Ty_fp 32, Is_positive))
     ; ("f32.isInfinite", UNARY (Ty_fp 32, Is_infinite))
     ; ("f32.isZero", UNARY (Ty_fp 32, Is_zero))
     ; ("f32.ceil", UNARY (Ty_fp 32, Ceil))
     ; ("f32.floor", UNARY (Ty_fp 32, Floor))
     ; ("f32.trunc", UNARY (Ty_fp 32, Trunc))
     ; ("f32.add", BINARY (Ty_fp 32, Add))
     ; ("f32.sub", BINARY (Ty_fp 32, Sub))
     ; ("f32.mul", BINARY (Ty_fp 32, Mul))
     ; ("f32.div", BINARY (Ty_fp 32, Div))
     ; ("f32.div_s", BINARY (Ty_fp 32, Div))
     ; ("f32.min", BINARY (Ty_fp 32, Min))
     ; ("f32.max", BINARY (Ty_fp 32, Max))
     ; ("f32.copysign", BINARY (Ty_fp 32, Copysign))
     (* SMT-LIB fp.min/fp.max, distinct from the Wasm f32.min/f32.max. *)
     ; ("f32.fp.min", BINARY (Ty_fp 32, Fp_min))
     ; ("f32.fp.max", BINARY (Ty_fp 32, Fp_max))
     ; ("f32.rem", BINARY (Ty_fp 32, Rem))
     ; ("f32.rem_s", BINARY (Ty_fp 32, Rem))
     ; ("f32.eq", RELOP (Ty_fp 32, Eq))
     ; ("f32.ne", RELOP (Ty_fp 32, Ne))
     ; ("f32.lt", RELOP (Ty_fp 32, Lt))
     ; ("f32.lt_s", RELOP (Ty_fp 32, Lt))
     ; ("f32.le", RELOP (Ty_fp 32, Le))
     ; ("f32.le_s", RELOP (Ty_fp 32, Le))
     ; ("f32.convert_i32_s", CVTOP (Ty_fp 32, ConvertSI32))
     ; ("f32.convert_i32_u", CVTOP (Ty_fp 32, ConvertUI32))
     ; ("f32.convert_i64_s", CVTOP (Ty_fp 32, ConvertSI64))
     ; ("f32.convert_i64_u", CVTOP (Ty_fp 32, ConvertUI64))
     ; ("f32.demote_f64", CVTOP (Ty_fp 32, DemoteF64))
     ; ("f32.reinterpret_int", CVTOP (Ty_fp 32, Reinterpret_int))
     ; ("f64.neg", UNARY (Ty_fp 64, Neg))
     ; ("f64.abs", UNARY (Ty_fp 64, Abs))
     ; ("f64.sqrt", UNARY (Ty_fp 64, Sqrt))
     ; ("f64.nearest",UNARY (Ty_fp 64, Nearest) )
     ; ("f64.is_nan", UNARY (Ty_fp 64, Is_nan))
     ; ("f64.isNormal", UNARY (Ty_fp 64, Is_normal))
     ; ("f64.isSubnormal", UNARY (Ty_fp 64, Is_subnormal))
     ; ("f64.isNegative", UNARY (Ty_fp 64, Is_negative))
     ; ("f64.isPositive", UNARY (Ty_fp 64, Is_positive))
     ; ("f64.isInfinite", UNARY (Ty_fp 64, Is_infinite))
     ; ("f64.isZero", UNARY (Ty_fp 64, Is_zero))
     ; ("f64.ceil", UNARY (Ty_fp 64, Ceil))
     ; ("f64.floor", UNARY (Ty_fp 64, Floor))
     ; ("f64.trunc", UNARY (Ty_fp 64, Trunc))
     ; ("f64.add", BINARY (Ty_fp 64, Add))
     ; ("f64.sub", BINARY (Ty_fp 64, Sub))
     ; ("f64.mul", BINARY (Ty_fp 64, Mul))
     ; ("f64.div", BINARY (Ty_fp 64, Div))
     ; ("f64.div_s", BINARY (Ty_fp 64, Div))
     ; ("f64.min", BINARY (Ty_fp 64, Min))
     ; ("f64.max", BINARY (Ty_fp 64, Max))
     ; ("f64.copysign", BINARY (Ty_fp 64, Copysign))
     ; ("f64.fp.min", BINARY (Ty_fp 64, Fp_min))
     ; ("f64.fp.max", BINARY (Ty_fp 64, Fp_max))
     ; ("f64.rem", BINARY (Ty_fp 64, Rem))
     ; ("f64.rem_s", BINARY (Ty_fp 64, Rem))
     ; ("f64.eq", RELOP (Ty_fp 64, Eq))
     ; ("f64.ne", RELOP (Ty_fp 64, Ne))
     ; ("f64.lt", RELOP (Ty_fp 64, Lt))
     ; ("f64.lt_s", RELOP (Ty_fp 64, Lt))
     ; ("f64.le", RELOP (Ty_fp 64, Le))
     ; ("f64.le_s", RELOP (Ty_fp 64, Le))
     ; ("f64.convert_i32_s", CVTOP (Ty_fp 64, ConvertSI32))
     ; ("f64.convert_i32_u", CVTOP (Ty_fp 64, ConvertUI32))
     ; ("f64.convert_i64_s", CVTOP (Ty_fp 64, ConvertSI64))
     ; ("f64.convert_i64_u", CVTOP (Ty_fp 64, ConvertUI64))
     ; ("f64.promote_f32", CVTOP (Ty_fp 64, PromoteF32))
     ; ("f64.reinterpret_int", CVTOP (Ty_fp 64, Reinterpret_int))
     ; ("extract", EXTRACT)
     ; ("++", CONCAT)
     ; ("Ptr", PTR)
     ; ("assert", ASSERT)
     ; ("forall", FORALL)
     ; ("exists", EXISTS)
     ; ("check-sat", CHECK_SAT)
     ; ("push", PUSH)
     ; ("pop", POP)
     ; ("let-const", LET_CONST)
     ; ("get-model", GET_MODEL)
     ; ("set-logic", SET_LOGIC)
     ; ("QF_BVFP", LOGIC QF_BVFP)
    |];
  tbl

let error msg = raise (SyntaxError msg)
}

let white = [' ' '\t']+
let newline = '\r' | '\n' | "\r\n"

let digit = ['0'-'9']
let character = ['a'-'z' 'A'-'Z']
let digits = '0' | [ '1'-'9' ] digit*
let numeral = '-'? digits
let decimal = '-'? digits '.' digit*
let hexadec = "0x" (['a'-'f' 'A'-'F'] | digit)+
let binary = "0b" ('0' | '1')+
let bool = "true" | "false"

let symbols = ['~''!''@''$''%''^''&''*''_''-''+''=''<''>''.''?''/']
let symbol = (character | symbols) (character | digit | symbols)*
(* TODO: Quoted symbols: |symbol| *)

rule token = parse
  | '(' { LPAREN }
  | ')' { RPAREN }

  | "nan" { DEC Float.nan }
  | "inf" { DEC Float.infinity }
  | "-inf" { DEC Float.neg_infinity }
  | numeral as s { NUM (Z.of_string s) }
  | decimal as s {
    match float_of_string_opt s with
    | Some f -> DEC f
    | None -> assert false
  }
  | bool as s { BOOL (String.equal s "true") }
  | hexadec as s { HEX s }
  | binary { Fmt.failwith "TODO: Lexer(binary)" }
  | '"' { string (Buffer.create 17) lexbuf }

  | symbol as x {
    match Hashtbl.find_opt keywords x with
    | None -> SYMBOL x
    | Some k -> k
  }

  | ';' { comment lexbuf }
  | white { token lexbuf }
  | newline { new_line lexbuf; token lexbuf }
  | eof { EOF }

  | _ { Fmt.kstr error "Unexpected char: %s" (Lexing.lexeme lexbuf) }

and comment = parse
  | newline { new_line lexbuf; token lexbuf }
  | _ { comment lexbuf }

and string buf = parse
  | '"' { STR (Buffer.contents buf) }
  | '\\' '"' { Buffer.add_char buf '"'; string buf lexbuf }
  | [^ '"']+
    { Buffer.add_string buf (Lexing.lexeme lexbuf); string buf lexbuf }
  | eof { Fmt.kstr error "nonterminated string" }
  | _ { Fmt.kstr error "illegal string char: %s" (Lexing.lexeme lexbuf) }
