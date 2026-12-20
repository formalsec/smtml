(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

module Smtml = struct
  open Lexer
  open Lexing

  let pp_pos fmt lexbuf =
    let pos = lexbuf.lex_curr_p in
    Fmt.pf fmt "%s:%d:%d" pos.pos_fname pos.pos_lnum
      (pos.pos_cnum - pos.pos_bol + 1)

  let parse_with_error parser lexbuf =
    try Ok (parser Lexer.token lexbuf) with
    | SyntaxError msg -> Fmt.error_msg "%a: %s" pp_pos lexbuf msg
    | Parser.Error -> Fmt.error_msg "%a: syntax error" pp_pos lexbuf

  module Script = struct
    let from_file filename =
      let open Result.Syntax in
      let* result =
        Bos.OS.File.with_ic filename
          (fun chan () ->
            let lexbuf = Lexing.from_channel chan in
            lexbuf.lex_curr_p <-
              { lexbuf.lex_curr_p with pos_fname = Fpath.to_string filename };
            parse_with_error Parser.script lexbuf )
          ()
      in
      result

    let from_string contents =
      parse_with_error Parser.script (Lexing.from_string contents)
  end

  module Expr = struct
    let from_file filename =
      let open Result.Syntax in
      let* result =
        Bos.OS.File.with_ic filename
          (fun chan () ->
            let lexbuf = Lexing.from_channel chan in
            lexbuf.lex_curr_p <-
              { lexbuf.lex_curr_p with pos_fname = Fpath.to_string filename };
            parse_with_error Parser.expression lexbuf )
          ()
      in
      result

    let from_string contents =
      parse_with_error Parser.expression (Lexing.from_string contents)
  end
end

module Smtlib = struct
  module Diagnostic = struct
    type kind =
      | Syntax
      | Lexing
      | Unsupported

    (** A single parse diagnostic: a span (1-based lines, 0-based columns,
        matching Dolmen's conventions), a kind, and a human-readable message. *)
    type t =
      { start_line : int
      ; start_column : int
      ; end_line : int
      ; end_column : int
      ; kind : kind
      ; message : string
      }

    let of_error ~kind file loc ~default message =
      let loc = Dolmen.Std.Loc.loc file loc in
      (* Dolmen reports a dummy location (line 0) for errors at end-of-input,
       e.g. an unterminated parenthesised expression. Fall back to the end of
       the script in that case. *)
      let start_line, start_column =
        if loc.start_line = 0 then default
        else (loc.start_line, loc.start_column)
      in
      let end_line, end_column =
        if loc.stop_line = 0 then (start_line, start_column)
        else (loc.stop_line, loc.stop_column)
      in
      { start_line; start_column; end_line; end_column; kind; message }
  end

  let parse_with_error parse =
    try Ok (Lazy.force (parse ())) with
    | Dolmen.Std.Loc.Syntax_error (loc, `Regular msg) ->
      Fmt.error_msg "%a: syntax error: %t" Dolmen.Std.Loc.print_compact loc msg
    | Dolmen.Std.Loc.Syntax_error (loc, `Advanced (x, _, _, _)) ->
      Fmt.error_msg "%a: syntax error: %s" Dolmen.Std.Loc.print_compact loc x

  let from_file filename =
    parse_with_error @@ fun () ->
    let _, st = Smtlib.parse_all (`File (Fpath.to_string filename)) in
    st

  let from_string s =
    parse_with_error @@ fun () ->
    let _, st = Smtlib.parse_all (`Contents ("<string>", s)) in
    st

  (* 1-based line, 0-based column of the end of [s]. *)
  let end_position script =
    let line = ref 1 in
    let col = ref 0 in
    String.iter
      (fun c ->
        if Char.equal c '\n' then (
          incr line;
          col := 0 )
        else incr col )
      script;
    (!line, !col)

  let diagnostics s : Diagnostic.t list =
    let file, next, cleanup =
      Smtlib.Syntax_only.parse_input (`Contents ("<string>", s))
    in
    let default = end_position s in
    let diagnostic kind loc message =
      Diagnostic.of_error ~kind file loc ~default message
    in
    let rec loop acc =
      match next () with
      | None -> List.rev acc
      | Some (Ok ()) -> loop acc
      | Some (Error (problem : Smtlib.Syntax_only.problem)) ->
        let loc =
          match problem.loc with
          | Some loc -> loc
          | None -> Dolmen.Std.Loc.no_loc
        in
        loop (diagnostic Unsupported loc problem.message :: acc)
      | exception Dolmen.Std.Loc.Syntax_error (loc, `Regular msg) ->
        loop (diagnostic Syntax loc (Fmt.str "syntax error: %t" msg) :: acc)
      | exception
          Dolmen.Std.Loc.Syntax_error (loc, `Advanced (_, _, parsed, expected))
        ->
        let message =
          Fmt.str "syntax error: expected %t, but found %t" expected parsed
        in
        loop (diagnostic Syntax loc message :: acc)
      | exception Dolmen.Std.Loc.Lexing_error (loc, _, err) ->
        loop (diagnostic Lexing loc (Fmt.str "lexing error: %s" err) :: acc)
      | exception Dolmen.Std.Loc.Uncaught (loc, exn, _) ->
        (* Dolmen wraps exceptions raised by its parser actions (e.g. an
           out-of-range numeral in [push]) as [Uncaught]. Report them as
           diagnostics instead of letting them escape [diagnostics]. *)
        let detail =
          match exn with Failure msg -> msg | _ -> Printexc.to_string exn
        in
        loop (diagnostic Syntax loc (Fmt.str "syntax error: %s" detail) :: acc)
    in
    Fun.protect ~finally:cleanup (fun () -> loop [])
end

let from_file filename =
  match Fpath.split_ext filename with
  | _, ".smtml" -> Smtml.Script.from_file filename
  | _, ".smt2" -> Smtlib.from_file filename
  | fname, ext -> (
    (* FIXME: I don't like this *)
    match Fpath.to_string fname with
    | "-" -> Smtml.Script.from_file filename
    | _ -> Fmt.failwith "Unsupported script type with extension '%s'" ext )
