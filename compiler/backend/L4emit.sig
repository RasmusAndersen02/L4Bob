signature L4emit =
sig
  type Var = L4utils.Var
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc

  val NumRegs : int
  val Reg0 : Reg
  val RegControl : Reg
  val RegConst : Reg
  val RegInter : Reg
  val RegKill : Reg
  val RegStack : Reg

  datatype Arg = RegArg of Reg | ConstArg of int

  datatype InstrSig=
      BinArith of string * Reg * Reg
    | UniArith of string * Reg
    | ImmArith of string * Reg * int
    | BranchReg of string * Reg
    | BranchOff of string * string
    | BranchRegOff of string * Reg * string
    | Exch of string * Reg * Reg
    | Lbl of string

  val gen_lbl : string -> string
  val get_arg : L4.decl * Alloc -> Arg
  val xor_swap_regs : Reg * Reg -> InstrSig list

  val emit_function : L4.func * Alloc -> string list
  val emit_program : L4.program * (string * Alloc) list -> string
end
