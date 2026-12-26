open! Core

module Register = struct
  module Size = struct
    type t =
      | QWord (* 8 bytes *)
      | DWord (* 4 bytes *)
      | Word
        (* 2 bytes; note that this isn't the same kind of word as a machine word, which is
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
    | PseudoRegister of string
    | Stack of Natural.t
  [@@deriving equal, sexp_of]

  let is_reg_mem_or_imm = function
    (* This basically means not a pseudoregister. *)
    | PseudoRegister _ -> false
    | _ -> true
  ;;

  let is_reg_or_mem = function
    | Register _ | Stack _ -> true
    | _ -> false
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
    | PseudoRegister s -> [%string "Pseudoregister(%{s})"]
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
    | And (* bitwise, not logical *)
    | Or (* bitwise, not logical *)
    | Xor
    | Sal (* left shift; same as SHL *)
    | Sar
      (* right shift for signed arithmetic. Unsigned arithmetic needs SHR, but we aren't
         there yet *)
  [@@deriving sexp_of]

  let validate t left dst =
    (* destination can't be an immediate *)
    Operand.is_reg_mem_or_imm left
    && Operand.is_reg_or_mem dst
    (* can't do mem to mem *)
    && (match left, dst with
        | Stack _, Stack _ -> false
        | _ -> true)
    (* and now for operation-specific constraints *)
    &&
    match t with
    | Add | Sub | And | Or | Xor -> true
    (* SAL/SAR shift amount must either be in CL or an immediate *)
    | Sal | Sar -> [%equal: Operand.t] left (Register CX) || Operand.is_imm left
    (* imul destination must be a register *)
    | Imul -> Operand.is_reg dst
  ;;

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
end

module Instruction = struct
  (* [Instruction.t] is more lax than it should be because it can represent instructions
     that are invalid. The most obvious case is a pseudoregister that has not actually
     been allocated to a real register or stack slot. However there are also some other
     constraints, for example the fact that the destination of an `addl` instruction must
     not be an immediate value. It is the job of the fixup phase to ensure that these
     constraints are satisfied. This module helps that by providing a tool to check that
     this is indeed the case to avoid emitting malformed assembly code.
  *)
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
  [@@deriving sexp_of]

  let validate ?(report = false) t =
    let result =
      match t with
      | Movl { src; dst } ->
        Operand.is_reg_mem_or_imm src
        && Operand.is_reg_or_mem dst
        (* No memory to memory moves. *)
        &&
          (match src, dst with
          | Stack _, Stack _ -> false
          | _ -> true)
      | Ret | Cdq -> true
      (* notl and negl both take r/m *)
      | Unary { op; target } -> Operand.is_reg_or_mem target
      | Binary { op; left; dst } -> Binary_operator.validate op left dst
      | Idivl { divisor } -> Operand.is_reg_or_mem divisor
      | AllocateStack { size } -> true
    in
    if (not result) && report
    then eprint_s [%message "Invalid instruction" ~instruction:(t : t)];
    result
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
    | Binary { op; left; dst } ->
      let left_sz =
        match op with
        | Sal | Sar -> Register.Size.Byte
        | _ -> Register.Size.DWord
      in
      let left_str = Operand.emit left ~size:left_sz in
      let dst_str = dword dst in
      [ [%string "%{Binary_operator.emit op} %{left_str}, %{dst_str}"] ]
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

  let to_string { name; insts } =
    (* indentation is actually optional, so only matters for readability *)
    let indent s = "   " ^ s in
    (* On macOS, x86 symbol names are prefixed with underscores -- not necessary on Linux *)
    let mangled_name =
      let name = Identifier.to_string name in
      match Os.current_os with
      | MacOS -> "_" ^ name
      | Linux | Unknown -> name
    in
    let header =
      [ indent (".globl " ^ mangled_name)
      ; mangled_name ^ ":"
      ; (* enter new stack frame *)
        indent "  pushq %rbp"
      ; indent "  movq %rsp, %rbp"
      ]
    in
    let insts = List.concat_map ~f:Instruction.emit insts |> List.map ~f:indent in
    header @ insts |> String.concat ~sep:"\n"
  ;;
end

type t = Programme of { entry_point : Function.t }

let emit (Programme { entry_point }) =
  let disable_executable_stack =
    match Os.current_os with
    | Linux -> "\n  .section .note.GNU-stack,\"\",@progbits"
    | MacOS | Unknown -> ""
  in
  [%string "%{entry_point#Function}%{disable_executable_stack}\n"]
;;

let validate (Programme { entry_point = { name; insts } }) =
  let results = List.map ~f:(fun inst -> Instruction.validate ~report:true inst) insts in
  List.for_all ~f:Fn.id results
;;
