open! Core

val parse : Lexing.lexbuf -> Ast.t Or_error.t
val parse_exn : Lexing.lexbuf -> Ast.t
