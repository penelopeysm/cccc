open! Core

module Fix_pseudo = struct
  type t =
    { pseudos_to_stackpos : Natural.t Ir.Variable_name.Table.t
    ; mutable required_stack_space : Natural.t
    }

  let create () =
    { pseudos_to_stackpos = Ir.Variable_name.Table.create ()
    ; required_stack_space = Natural.zero
    }
  ;;

  let fix_operand t op =
    match op with
    | Asm.Operand.PseudoRegister name ->
      let positive_stackval =
        Hashtbl.find_or_add t.pseudos_to_stackpos name ~default:(fun () ->
          (* For now, the only values we have are (32-bit) ints *)
          let int32_size = Natural.create_exn 4 in
          (* increment before adding the memory location *)
          t.required_stack_space <- Natural.(t.required_stack_space + int32_size);
          t.required_stack_space)
      in
      Asm.Operand.Stack positive_stackval
    | _ -> op
  ;;
end

let fix_inst t inst =
  let open Fix_pseudo in
  match inst with
  (* no need to do anything *)
  | Asm.Instruction.Ret | Cdq | AllocateStack _ -> inst
  (* patch operands *)
  | Movl { src; dst } -> Movl { src = fix_operand t src; dst = fix_operand t dst }
  | Unary { op; target } -> Unary { op; target = fix_operand t target }
  | Idivl { divisor } -> Idivl { divisor = fix_operand t divisor }
  | Binary { op; left; dst } ->
    Binary { op; left = fix_operand t left; dst = fix_operand t dst }
;;

(* Fixes up the instruction list to replace pseudoregisters with stack locations.
   Additionally returns the amount of stack space that is required to hold all the values
   that were previously stored in pseudoregisters. *)
let replace_pseudoregisters insts : Asm.Instruction.t list * Natural.t =
  let acc = Fix_pseudo.create () in
  (* NB: can't return this: (List.map (fun i -> fix_inst acc i) insts,
     acc.required_stack_space) because that evaluates the required stack space before the
     map and makes it always 0! *)
  let fixed_insts = List.map ~f:(fun i -> fix_inst acc i) insts in
  fixed_insts, acc.required_stack_space
;;

(** replace the following:
    - movl, add, sub, imul memory <=> memory
    - imul reg/mem/imm <=> memory
    - idiv with immediate value *)
let fix_invalid_insts insts =
  let rec f inst =
    match inst with
    | Asm.Instruction.Movl { src = Stack s1; dst = Stack s2 } ->
      [ Asm.Instruction.Movl { src = Stack s1; dst = Register R10 }
      ; Movl { src = Register R10; dst = Stack s2 }
      ]
    | Binary { op; left = Stack s1; dst = Stack s2 } ->
      (* binary operations don't work with memory <=> memory, so we move the first of them
         into a scratch register *)
      Movl { src = Stack s1; dst = Register R10 }
      (* The following binary operation might still have to be fixed, for example if it's
         an imul which can't take a memory destination as the destination. Easy fix: just
         recursively call f. *)
      :: f (Binary { op; left = Register R10; dst = Stack s2 })
    | Binary { op; left; dst = Stack s } ->
      (* this branch targets imul with a memory destination *)
      (match op with
       | Imul ->
         [ Movl { src = Stack s; dst = Register R11 }
         ; Binary { op; left; dst = Register R11 }
         ; Movl { src = Register R11; dst = Stack s }
         ]
       | _ -> [ inst ])
    | Idivl { divisor = Immediate i } ->
      [ Movl { src = Immediate i; dst = Register R10 }; Idivl { divisor = Register R10 } ]
    | _ -> [ inst ]
  in
  List.concat_map ~f insts
;;

let fix insts =
  let insts, stack_size = replace_pseudoregisters insts in
  let insts =
    if Natural.is_zero stack_size
    then insts
    else Asm.Instruction.AllocateStack { size = stack_size } :: insts
  in
  fix_invalid_insts insts
;;
