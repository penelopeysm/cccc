open! Core

module Compilation_stage = struct
  type t =
    | Parse
    | Tacky
    | Full

  let param =
    let open Command.Param in
    choose_one
      [ flag
          "parse"
          ~aliases:[ "--parse" ]
          (no_arg_some Parse)
          ~doc:"stop after parsing (for testing purposes)"
      ; flag
          "tacky"
          ~aliases:[ "--tacky" ]
          (no_arg_some Tacky)
          ~doc:"stop after IR generation (for testing purposes)"
      ]
      ~if_nothing_chosen:(Default_to Full)
  ;;
end
