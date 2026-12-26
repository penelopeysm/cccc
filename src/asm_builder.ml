open! Core

let of_var (var : Ir.Variable_name.t) = Asm.Operand.PseudoRegister var

let of_value = function
  | Ir.Value.Constant i -> Asm.Operand.Immediate i
  | Variable v -> of_var v
;;

let of_unary_op = function
  | Ir.Unary_operator.Minus -> Asm.Unary_operator.Neg
  | Complement -> Not
;;

let of_instruction = function
  | Ir.Instruction.Return { src } ->
    [ Asm.Instruction.Movl { src = of_value src; dst = Register AX }; Ret ]
  | UnaryOp { op; src; dst } ->
    [ Movl { src = of_value src; dst = of_var dst }
    ; Unary { op = of_unary_op op; target = of_var dst }
    ]
  | BinaryOp { op; left; right; dst } ->
    let addsubmul_helper asm_op =
      [ Asm.Instruction.Movl { src = of_value left; dst = of_var dst }
      ; Binary { op = asm_op; left = of_value right; dst = of_var dst }
      ]
    in
    let divmod_helper result_register =
      [ (* move dividend to EAX, sign-extend, then call idivl *)
        Asm.Instruction.Movl { src = of_value left; dst = Register AX }
      ; Cdq
      ; Idivl { divisor = of_value right }
      ; (* the quotient will now be in EAX and remainder in EDX *)
        Movl { src = result_register; dst = of_var dst }
      ]
    in
    let shift_helper asm_op =
      let first_inst = Asm.Instruction.Movl { src = of_value left; dst = of_var dst } in
      let remaining_insts =
        match right with
        | Ir.Value.Constant immediate ->
          (* Easy peasy, just emit as-is *)
          [ Asm.Instruction.Binary
              { op = asm_op; left = Asm.Operand.Immediate immediate; dst = of_var dst }
          ]
        | Variable _ ->
          (* This is more complicated because SAL/SAR only work on the CL register (which
             is the lowest 8 bits of CX) *)
          [ Asm.Instruction.Movl { src = of_value right; dst = Asm.Operand.Register CX }
          ; Asm.Instruction.Binary
              { op = asm_op; left = Asm.Operand.Register CX; dst = of_var dst }
          ]
      in
      first_inst :: remaining_insts
    in
    (match op with
     | Ir.Binary_operator.Add -> addsubmul_helper Asm.Binary_operator.Add
     | Subtract -> addsubmul_helper Sub
     | Multiply -> addsubmul_helper Imul
     | Divide -> divmod_helper (Asm.Operand.Register AX)
     | Modulo -> divmod_helper (Asm.Operand.Register DX)
     | BitwiseAnd -> addsubmul_helper And
     | BitwiseOr -> addsubmul_helper Or
     | BitwiseXor -> addsubmul_helper Xor
     | ShiftLeft -> shift_helper Sal
     | ShiftRight -> shift_helper Sar)
;;

let of_func { Ir.Function.name; insts } =
  let insts = List.concat_map ~f:of_instruction insts |> Asm_fixup.fix in
  { Asm.Function.name; insts }
;;

let of_ir (Ir.Programme func) = Asm.Programme { entry_point = of_func func }
