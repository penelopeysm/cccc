open! Core

module Variable_name = struct
  include Unique_id.Int63 ()

  let sexp_of_t t = Sexp.Atom ("%" ^ to_string t)
end

module Value = struct
  type t =
    | Constant of int
    | Variable of Variable_name.t

  let sexp_of_t = function
    | Constant i -> Sexp.List [ Sexp.Atom "Constant"; [%sexp (i : int)] ]
    | Variable v -> [%sexp (v : Variable_name.t)]
  ;;
end

module Unary_operator = struct
  type t =
    | Minus
    | Complement
  [@@deriving sexp_of]
end

module Binary_operator = struct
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

module Instruction = struct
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

module Function = struct
  type t =
    { name : Identifier.t
    ; insts : Instruction.t list
    }
  [@@deriving sexp_of]
end

type t = Programme of Function.t [@@deriving sexp_of]
