signature L4emit =
sig
  type Var = L4utils.Var
  type EdgeArgs = L4utils.EdgeArgs




  type Reg = L4regalloc_new.Reg
  type Alloc= L4regalloc_new.Allocation

  datatype InstrSig=
      BinArith of string * Reg * Reg
    | UniArith of string * Reg
    | ImmArith of string * Reg * int
    | BranchReg of string * Reg
    | BranchOff of string * string
    | BranchRegOff of string * Reg * string
    | Exch of string * Reg * Reg
    | Lbl of string

  (* Emits an entire program. *)
  val emit_program : L4.program * (string * Allocation) list -> string list





  (* Emits one function to a target textual form. *)
  val emit_function : L4.func * Allocation -> string list



  val 
  val neutralize_dead_reg: 


  val build_exit: L4.block -> InstrSig list
  val const_transfer: EdgeArgs -> InstrSig list
  val edge_reg_alignment: EdgeArgs -> InstrSig list
  val build_entry: L4.block -> InstrSig list

  val uncall_conversion: L4.Uncall -> InstrSig list
  val call_conversion: L4.Call -> InstrSig list
  val prim_conversion: L4.Prim -> InstrSig list
  val emit_atomic: InstrSig -> string
end
