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
  match Sys_unix.command command with
  | 0 -> Ok ()
  | exit_code ->
    List.iter ~f:remove_if_exists cleanup;
    Or_error.error_s
      [%message "compilation failed" (stage_name : string) (exit_code : int)]
;;

let main ~fname ~run ~dump_ast ~dump_ir ~stage ~use_clang =
  let open Or_error.Let_syntax in
  let is_arm = Cccc.is_arm_mac () in
  let clang_command = if is_arm then "clang -arch x86_64" else "clang" in
  (* Preprocess *)
  let preproc_fname = replace_extension fname ~new_extension:".i" in
  let preproc_command =
    sprintf
      "%s -E -P %s -o %s"
      clang_command
      (Filename.quote fname)
      (Filename.quote preproc_fname)
  in
  let%bind () =
    try_compilation_stage
      ~command:preproc_command
      ~stage_name:"Preprocessing"
      ~cleanup:[ preproc_fname ]
  in
  (* Compile *)
  let assembly_fname = replace_extension fname ~new_extension:".s" in
  let%bind () =
    if use_clang
    then (
      let compiler_command =
        sprintf "%s -S -O %s -o %s" clang_command preproc_fname assembly_fname
      in
      try_compilation_stage
        ~command:compiler_command
        ~stage_name:"Compilation"
        ~cleanup:[ preproc_fname; assembly_fname ])
    else (
      (* use cccc! *)
      let%bind file_contents =
        Or_error.try_with (fun () -> In_channel.read_all preproc_fname)
      in
      remove_if_exists preproc_fname;
      match stage with
      | Cccc.Compilation_stage.Parse -> Cccc.parse file_contents |> Or_error.ignore_m
      | Tacky -> Cccc.ir file_contents |> Or_error.ignore_m
      | Full ->
        let%map asm_text = Cccc.compile ~dump_ast ~dump_ir file_contents in
        Out_channel.write_all assembly_fname ~data:asm_text)
  in
  match stage with
  | Cccc.Compilation_stage.Parse | Tacky -> Ok 0
  | Full ->
    (* Run the assembler and linker in one shot *)
    let executable_fname, _ext = Filename.split_extension fname in
    let link_command =
      sprintf
        "%s -arch x86_64 %s -o %s"
        clang_command
        (Filename.quote assembly_fname)
        (Filename.quote executable_fname)
    in
    let%bind () =
      try_compilation_stage
        ~command:link_command
        ~stage_name:"Assembling and linking"
        ~cleanup:[ preproc_fname; assembly_fname; executable_fname ]
    in
    (* Clean up intermediate files *)
    remove_if_exists preproc_fname;
    remove_if_exists assembly_fname;
    (* Optionally run the executable *)
    let run_command =
      let executable_fname = Filename.quote executable_fname in
      if is_arm
      then Printf.sprintf "arch -x86_64 %s" executable_fname
      else executable_fname
    in
    let exit_code = if run then Sys_unix.command run_command else 0 in
    Ok exit_code
;;

let command =
  Command.basic_or_error
    ~summary:"ccccd: driver for cccc"
    (let%map_open.Command fname = anon ("FILE" %: string)
     and run = flag "r" no_arg ~doc:"Run the executable after compilation"
     and dump_ast = flag "dump-ast" no_arg ~doc:"Dump the AST to stderr"
     and dump_ir = flag "dump-ir" no_arg ~doc:"Dump the IR to stderr"
     and use_clang =
       flag "use-clang" no_arg ~doc:"Use clang instead of cccc for compilation"
     and stage = Cccc.Compilation_stage.param in
     fun () ->
       let%map.Or_error exit_code =
         main ~fname ~run ~dump_ast ~dump_ir ~stage ~use_clang
       in
       exit exit_code)
;;

let () = Command_unix.run command
