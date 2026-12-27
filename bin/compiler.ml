open! Core
open Cccc
open Console

let main ~input_fname ~output_fname ~dump_ast ~dump_ir ~stage =
  let open Or_error.Let_syntax in
  let%bind file_contents =
    Or_error.try_with (fun () -> In_channel.read_all input_fname)
  in
  match stage with
  | Cccc.Compilation_stage.Parse -> Cccc.parse file_contents |> Or_error.ignore_m
  | Tacky -> Cccc.ir file_contents |> Or_error.ignore_m
  | Full ->
    let%map asm_text = Cccc.compile ~dump_ast ~dump_ir file_contents in
    (match output_fname with
     | Some fname -> Out_channel.write_all fname ~data:asm_text
     | None -> print_string asm_text)
;;

let command =
  Command.basic_or_error
    ~summary:"cccc: c compiler compiling c"
    (let%map_open.Command input_fname = anon ("FILE" %: string)
     and output_fname =
       flag "o" (optional string) ~doc:"path to the output file (default stdout)"
     and dump_ast = flag "a" ~aliases:[ "dump-ast" ] no_arg ~doc:"dump the AST to stderr"
     and dump_ir = flag "i" ~aliases:[ "dump-ir" ] no_arg ~doc:"dump the IR to stderr"
     and stage = Cccc.Compilation_stage.param in
     fun () -> main ~input_fname ~output_fname ~dump_ast ~dump_ir ~stage)
;;

let () = Command_unix.run command
