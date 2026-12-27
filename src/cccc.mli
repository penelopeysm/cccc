open! Core
include module type of Cccc_kernel
module Compilation_stage = Compilation_stage

val parse : string -> Cccc_kernel.Ast.t Or_error.t
val ir : string -> Cccc_kernel.Ir.t Or_error.t
val compile : ?dump_ast:bool -> ?dump_ir:bool -> string -> string Or_error.t
val get_clang_command : unit -> string

module For_testing : sig
  type output =
    { exit_or_signal : Core_unix.Exit_or_signal.t
    ; stdout : string
    ; stderr : string
    }
  [@@deriving sexp_of]

  (** Compiles the given source code into a binary, then executes it (passing [stdin] to
      the compiled binary's standard input if provided). *)
  val run : ?stdin:string -> string -> output
end
