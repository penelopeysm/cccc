open! Core

module Register = struct
  module Size = struct
    type t =
      | QWord
      | DWord
      | Word
      | Byte
  end

  type t =
    | AX
    | BX
    | CX
    | DX
    | R10
    | R11
  [@@deriving equal, sexp_of]

  let emit t ~size =
    match size, t with
    | Size.QWord, AX -> "%rax"
    | DWord, AX -> "%eax"
    | Word, AX -> "%ax"
    | Byte, AX -> "%al"
    | QWord, BX -> "%rbx"
    | DWord, BX -> "%ebx"
    | Word, BX -> "%bx"
    | Byte, BX -> "%bl"
    | QWord, CX -> "%rcx"
    | DWord, CX -> "%ecx"
    | Word, CX -> "%cx"
    | Byte, CX -> "%cl"
    | QWord, DX -> "%rdx"
    | DWord, DX -> "%edx"
    | Word, DX -> "%dx"
    | Byte, DX -> "%dl"
    | QWord, R10 -> "%r10"
    | DWord, R10 -> "%r10d"
    | Word, R10 -> "%r10w"
    | Byte, R10 -> "%r10b"
    | QWord, R11 -> "%r11"
    | DWord, R11 -> "%r11d"
    | Word, R11 -> "%r11w"
    | Byte, R11 -> "%r11b"
  ;;
end

module Operand = struct
  type t =
    | Register of Register.t
    | Immediate of int
    | PseudoRegister of Ir.Variable_name.t
    | Stack of Natural.t
  [@@deriving equal, sexp_of]

  let validate_not_pseudoregister t =
    match t with
    | PseudoRegister _ ->
      Or_error.error_s [%message "pseudoregister not fixed up" (t : t)]
    | _ -> Ok ()
  ;;

  let validate_is_reg_or_mem t ~description =
    match t with
    | Register _ | Stack _ -> Ok ()
    | _ ->
      Or_error.error_s
        [%message
          "operand must be a register or memory, not immediate"
            (description : string)
            (t : t)]
  ;;

  let is_reg = function
    | Register _ -> true
    | _ -> false
  ;;

  let is_imm = function
    | Immediate _ -> true
    | _ -> false
  ;;

  let emit op ~size =
    match op with
    | Register r -> Register.emit r ~size
    | Immediate i -> [%string "$%{i#Int}"]
    | PseudoRegister s -> [%string "Pseudoregister(%{s#Ir.Variable_name})"]
    | Stack stackpos -> [%string "%{Natural.negate stackpos#Int}(%rbp)"]
  ;;
end

module Unary_operator = struct
  type t =
    | Neg
    | Not
  [@@deriving sexp_of]

  let emit = function
    | Neg -> "negl"
    | Not -> "notl"
  ;;
end

module Binary_operator = struct
  type t =
    | Add
    | Sub
    | Imul
    | And
    | Or
    | Xor
    | Sal
    | Sar
  [@@deriving sexp_of]

  let emit = function
    | Add -> "addl"
    | Sub -> "subl"
    | Imul -> "imull"
    | And -> "andl"
    | Or -> "orl"
    | Xor -> "xorl"
    | Sal -> "sall"
    | Sar -> "sarl"
  ;;

  let validate t src dst =
    let open Or_error.Let_syntax in
    let t_str = emit t in
    let%bind () = Operand.validate_not_pseudoregister src in
    let%bind () = Operand.validate_not_pseudoregister dst in
    let%bind () =
      Operand.validate_is_reg_or_mem dst ~description:[%string "`%{t_str}` destination"]
    in
    let%bind () =
      match src, dst with
      | Stack _, Stack _ ->
        Or_error.error_s
          [%message
            "binary operands can't both be memory"
              ~op:(t : t)
              (src : Operand.t)
              (dst : Operand.t)]
      | _ -> Ok ()
    in
    (* and now for operation-specific constraints *)
    match t with
    | Add | Sub | And | Or | Xor -> Ok ()
    | Sal | Sar ->
      if [%equal: Operand.t] src (Register CX) || Operand.is_imm src
      then Ok ()
      else
        Or_error.error_s
          [%message
            "shift amount must be in CL or an immediate"
              ~op:(t : t)
              ~shift_amount:(src : Operand.t)]
    | Imul ->
      if Operand.is_reg dst
      then Ok ()
      else
        Or_error.error_s
          [%message "`imul` destination must be a register" (dst : Operand.t)]
  ;;
end

module Instruction = struct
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
        ; src : Operand.t
        ; dst : Operand.t
        }
    | Cdq
    | Idivl of { divisor : Operand.t }
    | AllocateStack of { size : Natural.t }
  [@@deriving sexp_of]

  let validate t =
    let open Or_error.Let_syntax in
    match t with
    | Movl { src; dst } ->
      let%bind () = Operand.validate_not_pseudoregister src in
      let%bind () = Operand.validate_not_pseudoregister dst in
      let%bind () = Operand.validate_is_reg_or_mem dst ~description:"`movl` target" in
      (match src, dst with
       | Stack _, Stack _ ->
         (* No memory to memory moves. *)
         Or_error.error_s
           [%message
             "cannot `movl` from memory to memory" (src : Operand.t) (dst : Operand.t)]
       | _ -> Ok ())
    | Ret | Cdq -> Ok ()
    (* notl and negl both take r/m *)
    | Unary { op; target } ->
      Operand.validate_is_reg_or_mem
        target
        ~description:[%string "`%{Unary_operator.emit op}` target"]
    | Binary { op; src; dst } -> Binary_operator.validate op src dst
    | Idivl { divisor } ->
      Operand.validate_is_reg_or_mem divisor ~description:"`idivl` divisor"
    | AllocateStack { size } -> Ok ()
  ;;

  let emit t =
    let dword op = Operand.emit op ~size:Register.Size.DWord in
    match t with
    | Movl { src; dst } -> [ [%string "movl %{dword src}, %{dword dst}"] ]
    | Ret ->
      [ (* restore caller's stack pointer *)
        "movq %rbp, %rsp"
      ; (* restore caller's base pointer *)
        "popq %rbp"
      ; (* the retval will already have been moved to AX *)
        "ret"
      ]
    | Unary { op; target } -> [ [%string "%{Unary_operator.emit op} %{dword target}"] ]
    | Binary { op; src; dst } ->
      let size =
        match op with
        | Sal | Sar -> Register.Size.Byte
        | _ -> Register.Size.DWord
      in
      let src_str = Operand.emit src ~size in
      let dst_str = dword dst in
      [ [%string "%{Binary_operator.emit op} %{src_str}, %{dst_str}"] ]
    | Cdq -> [ "cdq" ]
    | Idivl { divisor } -> [ [%string "idivl %{dword divisor}"] ]
    | AllocateStack { size } -> [ [%string "subq $%{size#Natural}, %rsp"] ]
  ;;
end

module Function = struct
  type t =
    { name : Identifier.t
    ; insts : Instruction.t list
    }

  let to_string { name; insts } ~os =
    (* indentation is actually optional, so only matters for readability *)
    let indent s = "   " ^ s in
    (* On macOS, x86 symbol names are prefixed with underscores -- not necessary on Linux *)
    let mangled_name =
      let name = Identifier.to_string name in
      match os with
      | Os.MacOS -> "_" ^ name
      | Linux | Unknown -> name
    in
    let header =
      [ indent (".globl " ^ mangled_name)
      ; mangled_name ^ ":"
      ; (* enter new stack frame *)
        indent "pushq %rbp"
      ; indent "movq %rsp, %rbp"
      ]
    in
    let insts = List.concat_map ~f:Instruction.emit insts |> List.map ~f:indent in
    header @ insts |> String.concat ~sep:"\n"
  ;;
end

type t = Programme of { entry_point : Function.t }

let emit (Programme { entry_point }) ~os =
  let disable_executable_stack =
    match os with
    | Os.Linux -> "\n  .section .note.GNU-stack,\"\",@progbits"
    | MacOS | Unknown -> ""
  in
  let entry_point_str = Function.to_string entry_point ~os in
  [%string "%{entry_point_str}%{disable_executable_stack}\n"]
;;

let validate (Programme { entry_point = { name; insts } }) =
  List.map ~f:Instruction.validate insts |> Or_error.combine_errors_unit
;;
