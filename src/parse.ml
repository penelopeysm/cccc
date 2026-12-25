open! Core

let parse lexbuf = Parser.programme Lexer.read lexbuf
