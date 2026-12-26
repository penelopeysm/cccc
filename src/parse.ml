open! Core

let parse lexbuf =
  match Parser.programme Lexer.read lexbuf with
  | ast -> Ok ast
  | exception Parser.Error ->
    Or_error.error_s
      [%message
        "parse failed" ~pos:(Lexing.lexeme_start_p lexbuf : Source_code_position.t)]
;;

let parse_exn lexbuf = parse lexbuf |> Or_error.ok_exn
