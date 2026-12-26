open! Core

(* The general pattern for these lowering functions is to add instructions to the builder
   as we go, and return the Ir.Var that holds the result of the expression (because it
   might be used in a later instruction). This works nicely for expressions; we haven't
   yet gotten to statements! *)

type t = Ir.Instruction.t Queue.t

let create () = Queue.create ()
let cat_inst t inst = Queue.enqueue t inst
let get_insts t = Queue.to_list t

let rec lower_exp t (exp : Ast.Expression.t) =
  match exp with
  | Ast.Expression.IntLiteral { value } -> Ir.Value.Constant value
  | UnaryOp { op; operand } ->
    let operand_value = lower_exp t operand in
    let dst_var = Ir.Variable_name.create () in
    let ir_op =
      match op with
      | Ast.Unary_operator.Minus -> Ir.Unary_operator.Minus
      | Complement -> Ir.Unary_operator.Complement
      | Decrement -> failwith "not implemented: chapter 5 extra credit"
      | LogicalNot -> failwith "not implemented: chapter 4"
    in
    let new_op =
      Ir.Instruction.UnaryOp { op = ir_op; src = operand_value; dst = dst_var }
    in
    cat_inst t new_op;
    Ir.Value.Variable dst_var
  | BinaryOp { op; left_operand; right_operand } ->
    let operand_left_value = lower_exp t left_operand in
    let operand_right_value = lower_exp t right_operand in
    let dst_var = Ir.Variable_name.create () in
    let ir_op =
      match op with
      | Ast.Binary_operator.Add -> Ir.Binary_operator.Add
      | Subtract -> Ir.Binary_operator.Subtract
      | Multiply -> Ir.Binary_operator.Multiply
      | Divide -> Ir.Binary_operator.Divide
      | Modulo -> Ir.Binary_operator.Modulo
      | BitwiseAnd -> Ir.Binary_operator.BitwiseAnd
      | BitwiseOr -> Ir.Binary_operator.BitwiseOr
      | BitwiseXor -> Ir.Binary_operator.BitwiseXor
      | ShiftLeft -> Ir.Binary_operator.ShiftLeft
      | ShiftRight -> Ir.Binary_operator.ShiftRight
      | _ -> failwith "not implemented: chapter 4"
    in
    let new_op =
      Ir.Instruction.BinaryOp
        { op = ir_op
        ; left = operand_left_value
        ; right = operand_right_value
        ; dst = dst_var
        }
    in
    cat_inst t new_op;
    Ir.Value.Variable dst_var
;;

let lower_statement (stmt : Ast.Statement.t) : Ir.Instruction.t list =
  let t = create () in
  match stmt with
  | Ast.Statement.Return { return_value } ->
    let retval = lower_exp t return_value in
    let return_op = Ir.Instruction.Return { src = retval } in
    cat_inst t return_op;
    get_insts t
;;

let lower_func { Ast.Function.name; body } =
  { Ir.Function.name; insts = lower_statement body }
;;

let of_ast = function
  | Ast.Programme { entry } -> Ir.Programme (lower_func entry)
;;
