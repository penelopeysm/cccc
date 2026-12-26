open! Core

let print_usage_and_exit exec_name =
  eprintf "Usage: %s <file.c>\n" (Filename.basename exec_name);
  exit 1
;;

let remove_if_exists fname =
  match Sys_unix.file_exists fname with
  | `Yes -> Sys_unix.remove fname
  | `No | `Unknown -> ()
;;

let replace_extension filename ~new_extension =
  let base, _ext = Filename.split_extension filename in
  base ^ new_extension
;;

let try_compilation_stage ~command ~stage_name ~cleanup =
  let exit_code = Sys_unix.command command in
  if exit_code <> 0
  then (
    eprintf "Error: %s failed with exit code %d\n" stage_name exit_code;
    List.iter ~f:remove_if_exists cleanup;
    exit exit_code)
;;

let is_arm_mac () =
  let chn = Core_unix.open_process_in "arch 2>/dev/null" in
  let r = In_channel.input_all chn in
  In_channel.close chn;
  String.equal (String.strip r) "arm64"
;;

let main ~fname ~retain_assembly ~run ~dump_ast ~dump_ir ~stage =
  (* Get name of preprocessed file *)
  let preproc_fname = replace_extension fname ~new_extension:".i" in
  let preproc_command =
    Printf.sprintf
      "clang -E -P %s -o %s"
      (Filename.quote fname)
      (Filename.quote preproc_fname)
  in
  try_compilation_stage
    ~command:preproc_command
    ~stage_name:"Preprocessing"
    ~cleanup:[ preproc_fname ];
  let is_arm = is_arm_mac () in
  let assembly_fname = replace_extension fname ~new_extension:".s" in
  (* Uncomment this to use clang *)
  (* let compiler_command = (Printf.sprintf "clang -S -O %s -o %s" preproc_fname assembly_fname) in *)

  (* Or use our own compiler! *)
  let extra_flags =
    List.filter_map
      ~f:Fn.id
      [ (if dump_ast then Some "-dump-ast" else None)
      ; (if dump_ir then Some "-dump-ir" else None)
      ; (match stage with
         | Cccc_execs_shared.Compilation_stage.Parse -> Some "-parse"
         | Tacky -> Some "-tacky"
         | Full -> None)
      ]
  in
  let extra_flags_string = String.concat ~sep:" " extra_flags in
  let compiler_command =
    Printf.sprintf
      "dune exec cccc -- %s -o %s %s"
      (Filename.quote preproc_fname)
      (Filename.quote assembly_fname)
      extra_flags_string
  in
  try_compilation_stage
    ~command:compiler_command
    ~stage_name:"Compilation"
    ~cleanup:[ preproc_fname; assembly_fname ];
  (* If we are just testing the parser or IR generation, don't need to then assemble *)
  (match stage with
   | Cccc_execs_shared.Compilation_stage.Parse | Tacky -> exit 0
   | Full -> ());
  (* Run the assembler and linker in one shot *)
  let executable_fname, _ext = Filename.split_extension fname in
  let link_command =
    if is_arm
    then
      Printf.sprintf
        "clang -arch x86_64 %s -o %s"
        (Filename.quote assembly_fname)
        (Filename.quote executable_fname)
    else
      Printf.sprintf
        "clang %s -o %s"
        (Filename.quote assembly_fname)
        (Filename.quote executable_fname)
  in
  try_compilation_stage
    ~command:link_command
    ~stage_name:"Assembling and linking"
    ~cleanup:[ preproc_fname; assembly_fname; executable_fname ];
  (* Clean up intermediate files *)
  remove_if_exists preproc_fname;
  if not retain_assembly then remove_if_exists assembly_fname;
  (* Optionally run the executable *)
  let run_command =
    if is_arm then Printf.sprintf "arch -x86_64 %s" executable_fname else executable_fname
  in
  if run then exit (Sys_unix.command run_command) else exit 0
;;

let command =
  Command.basic
    ~summary:"ccccd: driver for cccc"
    (let%map_open.Command fname = anon ("FILE" %: string)
     and retain_assembly = flag "a" no_arg ~doc:"Retain the generated assembly file"
     and run = flag "r" no_arg ~doc:"Run the executable after compilation"
     and dump_ast = flag "dump-ast" no_arg ~doc:"Dump the AST to stderr"
     and dump_ir = flag "dump-ir" no_arg ~doc:"Dump the IR to stderr"
     and stage = Cccc_execs_shared.Compilation_stage.param in
     fun () -> main ~fname ~retain_assembly ~run ~dump_ast ~dump_ir ~stage)
;;

let () = Command_unix.run command
