open! Core
open Cccc_kernel
open Js_of_ocaml

let compile_source source =
  source
  (* CR-someday pyong: OxCaml JSOO strings don't use the same representation as native
     JavaScript strings, so we need this conversion layer. It seems that upstream OCaml
     JSOO did change this so this is only necessary in OxCaml *)
  |> Js.to_string
  |> Lexing.from_string
  (* CR-someday pyong: use [parse] instead of [parse_exn] as that gives us a better chance
     to handle errors gracefully *)
  |> Parse.parse_exn
  |> Ir_builder.of_ast
  |> Asm_builder.of_ir
  |> Asm.emit ~os:Os.Linux
  |> String.rstrip
  |> Js.string
;;

let () = Js.export "compile" compile_source
