open! Core
module Variable_name : Unique_id.Id

module Value : sig
  type t =
    | Constant of int
    | Variable of Variable_name.t
  [@@deriving sexp_of]
end

module Unary_operator : sig
  type t =
    | Minus
    | Complement
  [@@deriving sexp_of]
end

module Binary_operator : sig
  type t =
    | Add
    | Subtract
    | Multiply
    | Divide
    | Modulo
    | BitwiseAnd
    | BitwiseOr
    | BitwiseXor
    | ShiftLeft
    | ShiftRight
  [@@deriving sexp_of]
end

module Instruction : sig
  type t =
    | Return of { src : Value.t }
    | UnaryOp of
        { op : Unary_operator.t
        ; src : Value.t
        ; dst : Variable_name.t
        }
    | BinaryOp of
        { op : Binary_operator.t
        ; left : Value.t
        ; right : Value.t
        ; dst : Variable_name.t
        }
  [@@deriving sexp_of]
end

module Function : sig
  type t =
    { name : Identifier.t
    ; insts : Instruction.t list
    }
  [@@deriving sexp_of]
end

type t = Programme of Function.t [@@deriving sexp_of]
