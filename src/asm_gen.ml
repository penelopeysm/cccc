open! Core

let asm_of_var (var : Ir.Variable_name.t) =
  Asm.Operand.PseudoRegister (Ir.Variable_name.to_string var)
;;

let asm_of_value = function
  | Ir.Value.Constant i -> Asm.Operand.Immediate i
  | Variable v -> asm_of_var v
;;

let asm_of_unary_op = function
  | Ir.Unary_operator.Minus -> Asm.Unary_operator.Neg
  | Complement -> Not
;;

let asm_of_instruction = function
  | Ir.Instruction.Return { src } ->
    [ Asm.Instruction.Movl { src = asm_of_value src; dst = Register AX }; Ret ]
  | UnaryOp { op; src; dst } ->
    [ Movl { src = asm_of_value src; dst = asm_of_var dst }
    ; Unary { op = asm_of_unary_op op; target = asm_of_var dst }
    ]
  | BinaryOp { op; left; right; dst } ->
    let addsubmul_helper asm_op =
      [ Asm.Instruction.Movl { src = asm_of_value left; dst = asm_of_var dst }
      ; Binary { op = asm_op; left = asm_of_value right; dst = asm_of_var dst }
      ]
    in
    let divmod_helper result_register =
      [ (* move dividend to EAX, sign-extend, then call idivl *)
        Asm.Instruction.Movl { src = asm_of_value left; dst = Register AX }
      ; Cdq
      ; Idivl { divisor = asm_of_value right }
      ; (* the quotient will now be in EAX and remainder in EDX *)
        Movl { src = result_register; dst = asm_of_var dst }
      ]
    in
    let shift_helper asm_op =
      let first_inst =
        Asm.Instruction.Movl { src = asm_of_value left; dst = asm_of_var dst }
      in
      let remaining_insts =
        match right with
        | Ir.Value.Constant immediate ->
          (* Easy peasy, just emit as-is *)
          [ Asm.Instruction.Binary
              { op = asm_op
              ; left = Asm.Operand.Immediate immediate
              ; dst = asm_of_var dst
              }
          ]
        | Variable _ ->
          (* This is more complicated because SAL/SAR only work on the CL register (which
             is the lowest 8 bits of CX) *)
          [ Asm.Instruction.Movl
              { src = asm_of_value right; dst = Asm.Operand.Register CX }
          ; Asm.Instruction.Binary
              { op = asm_op; left = Asm.Operand.Register CX; dst = asm_of_var dst }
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

let asm_of_func = function
  | { Ir.Function.name; insts } ->
    let insts = List.concat_map ~f:asm_of_instruction insts in
    let insts, stack_size = Fix_asm.replace_pseudoregisters insts in
    let insts =
      if Natural.is_zero stack_size
      then insts
      else Asm.Instruction.AllocateStack { size = stack_size } :: insts
    in
    let insts = Fix_asm.fix_invalid_insts insts in
    { Asm.Function.name; insts }
;;

let asm_of_ir = function
  | Ir.Programme func -> Asm.Programme { entry_point = asm_of_func func }
;;
