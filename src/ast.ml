open! Core

module Unary_operator = struct
  type t =
    | Decrement
    | Minus
    | Complement
    | LogicalNot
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
    | LogicalAnd
    | LogicalOr
    | Equal
    | NotEqual
    | Less
    | Greater
    | LessEqual
    | GreaterEqual
  [@@deriving sexp_of]
end

module Expression = struct
  type t =
    | IntLiteral of { value : int }
    | UnaryOp of
        { op : Unary_operator.t
        ; operand : t
        }
    | BinaryOp of
        { op : Binary_operator.t
        ; left_operand : t
        ; right_operand : t
        }
  [@@deriving sexp_of]
end

module Statement = struct
  type t = Return of { return_value : Expression.t } [@@deriving sexp_of]
end

module Function = struct
  type t =
    { name : Identifier.t
    ; body : Statement.t
    }
  [@@deriving sexp_of]
end

type t = Programme of { entry : Function.t } [@@deriving sexp_of]
