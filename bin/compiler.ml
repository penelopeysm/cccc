open! Core
open Cccc
open Console

let print_with_box styles ~title content =
  (* Claude wrote this function *)
  let print = Console.Ansi.output_string styles stderr in
  let print_bold = Console.Ansi.output_string (`Bright :: styles) stderr in
  let content_lines = String.split_lines content in
  let inner_width =
    List.map (title :: content_lines) ~f:String.length |> List.fold ~init:0 ~f:Int.max
  in
  let hbar = String.concat (List.init (inner_width + 2) ~f:(fun _ -> "─")) in
  let pad s = String.pad_right s ~len:inner_width in
  print ("┌" ^ hbar ^ "┐\n");
  print "│ ";
  print_bold (pad title);
  print " │\n";
  print ("├" ^ hbar ^ "┤\n");
  List.iter content_lines ~f:(fun line -> print ("│ " ^ pad line ^ " │\n"));
  print ("└" ^ hbar ^ "┘\n")
;;

let main ~input_fname ~output_fname ~dump_ast ~dump_ir ~stage =
  let open Result.Let_syntax in
  let%bind file_contents =
    Or_error.try_with (fun () -> In_channel.read_all input_fname)
  in
  let%map ast = Parse.parse (Lexing.from_string file_contents) in
  if dump_ast
  then print_with_box [ `Green ] ~title:"AST" (Sexp.to_string_hum [%sexp (ast : Ast.t)]);
  (match stage with
   | Cccc_execs_shared.Compilation_stage.Parse -> exit 0
   | Tacky | Full -> ());
  let ir = Ir_gen.ir_of_ast ast in
  if dump_ir
  then (
    let buf = Ir.Pp.pp ir in
    print_with_box [ `Blue ] ~title:"IR" (Buffer.contents buf));
  (match stage with
   | Cccc_execs_shared.Compilation_stage.Tacky -> exit 0
   | Parse | Full -> ());
  let asm = Asm_gen.asm_of_ir ir in
  (* Check that ASM is valid *)
  if not (Asm.Validate.validate asm)
  then (
    print_with_box [ `Red ] ~title:"Invalid Assembly" (Asm.Emit.string_of_asm asm);
    exit 1);
  let asm_text = Asm.Emit.string_of_asm asm in
  match output_fname with
  | Some fname -> Out_channel.write_all fname ~data:asm_text
  | None -> print_string asm_text
;;

let command =
  Command.basic_or_error
    ~summary:"cccc: c compiler compiling c"
    (let%map_open.Command input_fname = anon ("FILE" %: string)
     and output_fname =
       flag "o" (optional string) ~doc:"path to the output file (default stdout)"
     and dump_ast = flag "a" ~aliases:[ "dump-ast" ] no_arg ~doc:"dump the AST to stderr"
     and dump_ir = flag "i" ~aliases:[ "dump-ir" ] no_arg ~doc:"dump the IR to stderr"
     and stage = Cccc_execs_shared.Compilation_stage.param in
     fun () -> main ~input_fname ~output_fname ~dump_ast ~dump_ir ~stage)
;;

let () = Command_unix.run command
