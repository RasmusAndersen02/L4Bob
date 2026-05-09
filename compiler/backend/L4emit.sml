structure L4emit :> L4emit =
struct
  type Var = L4utils.Var
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc
  val NumRegs = 15
  val Reg0 = 0
  val RegControl = 1
  val RegConst = 2
  val RegInter = 3
  val RegKill = 4
  val RegStack = 5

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

  val alloc= L4regalloc.build_alloc
  val lbl_counter = ref 0

  fun gen_lbl (prefix : string) : string =
    let
      val n = !lbl_counter
      val _ = lbl_counter := n + 1
    in
      prefix ^ "_" ^ Int.toString n
    end

  fun get_arg (decl : L4.decl) : Arg =
    case decl of
      L4.ConstD (num, _) =>
        (case Int.fromString num of
           SOME n => ConstArg n
         | NONE => raise Fail ("Bad integer constant: " ^ num))
    | L4.VarD (var, _) =>
        (case Binarymap.peek (alloc, var) of
           SOME r => RegArg r
         | NONE => raise Fail ("Unallocated variable: " ^ var))

  fun xor_swap_regs (r1 : Reg, r2 : Reg) : InstrSig list =
    if r1 = r2 then []
    else
      [ BinArith ("XOR", r1, r2),
        BinArith ("XOR", r2, r1),
        BinArith ("XOR", r1, r2) ]

(* ____________________ Prims _________________________ *)







  fun emit_function (_ : L4.func, _ : Allocation) : string list =
    raise Fail "TODO: emit function"

  fun emit_program (_ : L4.program, _ : (string * Allocation) list) : string =
    raise Fail "TODO: emit program"
end
