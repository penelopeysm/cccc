open! Core

type t =
  | Parse (** Stop after parsing *)
  | Tacky (** Stop after IR generation *)
  | Full (** Emit assembly *)

val param : t Command.Param.t
