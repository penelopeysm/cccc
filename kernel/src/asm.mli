open! Core

module Register : sig
  module Size : sig
    type t =
      | QWord (** 8 bytes *)
      | DWord (** 4 bytes *)
      | Word
      (** 2 bytes; note that this isn't the same kind of word as a machine word, which is
          (on 64-bit systems) 8 bytes *)
      | Byte
  end

  type t =
    | AX
    | BX
    | CX
    | DX
    | R10
    | R11
end

module Operand : sig
  type t =
    | Register of Register.t
    | Immediate of int
    | PseudoRegister of Ir.Variable_name.t
    | Stack of Natural.t
end

module Unary_operator : sig
  type t =
    | Neg
    | Not
end

module Binary_operator : sig
  type t =
    | Add
    | Sub
    | Imul
    | And (** bitwise, not logical *)
    | Or (** bitwise, not logical *)
    | Xor
    | Sal (** left shift; same as SHL *)
    | Sar
    (** right shift for signed arithmetic. Unsigned arithmetic needs SHR, but we aren't
        there yet *)
end

module Instruction : sig
  (** [Instruction.t] is more lax than it should be because it can represent instructions
      that are invalid. The most obvious case is a pseudoregister that has not actually
      been allocated to a real register or stack slot. However there are also some other
      constraints, for example the fact that the destination of an `addl` instruction must
      not be an immediate value. It is the job of the fixup phase to ensure that these
      constraints are satisfied. This module helps that by providing a tool to check that
      this is indeed the case to avoid emitting malformed assembly code. *)
  type t =
    | Movl of
        { src : Operand.t
        ; dst : Operand.t
        }
    | Ret
    | Unary of
        { op : Unary_operator.t
        ; target : Operand.t
        }
    | Binary of
        { op : Binary_operator.t
        ; left : Operand.t
        ; dst : Operand.t
        }
    | Cdq
    | Idivl of { divisor : Operand.t }
    | AllocateStack of { size : Natural.t }
end

module Function : sig
  type t =
    { name : Identifier.t
    ; insts : Instruction.t list
    }
end

type t = Programme of { entry_point : Function.t }

val emit : t -> os:Os.t -> string
val validate : t -> unit Or_error.t
