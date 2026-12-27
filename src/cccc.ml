open! Core
include Cccc_kernel
module Compilation_stage = Compilation_stage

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

let parse programme = Parse.parse (Lexing.from_string programme)

let ir programme =
  let open Or_error.Let_syntax in
  let%map ast = parse programme in
  Ir_builder.of_ast ast
;;

let current_os =
  (* Platform.system is defined via a Dune build rule *)
  match Platform.system with
  | "macosx" -> Os.MacOS
  | "linux" -> Linux
  | _ -> Unknown
;;

let compile ?(dump_ast = false) ?(dump_ir = false) programme =
  let open Or_error.Let_syntax in
  let%bind ast = Parse.parse (Lexing.from_string programme) in
  if dump_ast
  then print_with_box [ `Green ] ~title:"AST" (Sexp.to_string_hum [%sexp (ast : Ast.t)]);
  let ir = Ir_builder.of_ast ast in
  if dump_ir
  then print_with_box [ `Blue ] ~title:"IR" (Sexp.to_string_hum [%sexp (ir : Ir.t)]);
  let asm = Asm_builder.of_ir ir in
  let%map () = Asm.validate asm in
  Asm.emit asm ~os:current_os
;;

let is_arm_mac () =
  let chn = Core_unix.open_process_in "arch 2>/dev/null" in
  let r = In_channel.input_all chn in
  In_channel.close chn;
  String.equal (String.strip r) "arm64"
;;

let get_clang_command () = if is_arm_mac () then "clang -arch x86_64" else "clang"

module For_testing = struct
  type output =
    { exit_or_signal : Core_unix.Exit_or_signal.t
    ; stdout : string
    ; stderr : string
    }
  [@@deriving sexp_of]

  let execute_command ?stdin command =
    let ({ Core_unix.Process_channels.stdin = stdin_chn
         ; stdout = stdout_chn
         ; stderr = stderr_chn
         } as procs)
      =
      Core_unix.open_process_full command ~env:(Core_unix.environment ())
    in
    (match stdin with
     | None -> ()
     | Some stdin -> Out_channel.output_string stdin_chn stdin);
    Out_channel.close stdin_chn;
    let err = In_channel.input_all stderr_chn in
    let out = In_channel.input_all stdout_chn in
    let exit_or_signal = Core_unix.close_process_full procs in
    { exit_or_signal; stdout = out; stderr = err }
  ;;

  let run ?stdin programme =
    let asm = compile programme |> Or_error.ok_exn in
    let temp_dir = Filename_unix.temp_dir "cccc" "" in
    let exec_fname = Filename.concat temp_dir "temp" |> Filename.quote in
    let assemble_and_link_command =
      sprintf "%s -x assembler - -o %s" (get_clang_command ()) exec_fname
    in
    let { exit_or_signal; stdout = _; stderr = err } =
      execute_command ~stdin:asm assemble_and_link_command
    in
    match exit_or_signal with
    | Ok () -> execute_command ?stdin exec_fname
    | Error (`Exit_non_zero exit_code) ->
      raise_s
        [%message
          "clang failed to assemble and link" (exit_code : int) ~stderr:(err : string)]
    | Error (`Signal signal) ->
      raise_s [%message "clang was killed" (signal : Core.Signal.t)]
  ;;
end
