structure L4emit :> L4emit =
struct
  type Var = L4utils.Var
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc

  datatype InstrSig=
      BinArith of string * Reg * Reg
    | UniArith of string * Reg
    | ImmArith of string * Reg * int
    | BranchReg of string * Reg
    | BranchOff of string * string
    | BranchRegOff of string * Reg * string
    | Exch of string * Reg * Reg
    | Lbl of string

  fun instr_emit (BinArith (keyword, regd, regs)) : string =
      keyword ^ " " ^ "reg" ^ Int.toString regd ^ ", " ^ "reg" ^ Int.toString regs
    | instr_emit (UniArith (keyword, regd)) = 
      keyword ^ " " ^ "reg" ^ Int.toString regd
    | instr_emit (ImmArith (keyword, regd, imm)) =
      keyword ^ " " ^ "reg" ^ Int.toString regd ^ ", " ^ Int.toString imm
    | instr_emit (BranchReg (keyword, regd)) = 
      keyword ^ " " ^ "reg" ^ Int.toString regd
    | instr_emit (BranchOff (keyword, ref)) = 
      keyword ^ " " ^ ref
    | instr_emit (BranchRegOff (keyword, regd, ref)) = 
      keyword ^ " " ^ "reg" ^ Int.toString regd ^ ", " ^ ref
    | instr_emit (Exch (keyword, regd, rega)) = 
      keyword ^ " " ^ "reg" ^ Int.toString regd ^ ", " ^ "reg" ^ Int.toString rega 
      
  fun instr_map (operator: string, dRegs: Reg list, sRegs: Reg list) : InstrSig =
    case operator of 
      "+" => BinArith ("ADD", hd dRegs, hd sRegs)
    | "-" => BinArith ("SUB", hd dRegs, hd sRegs)
    | "rol1" => [UniArith ("MUL2", hd dRegs)
    | "ror1" => [UniArith ("DIV2", hd dRegs)
    | _ => NONE

  fun emit_prim (instr: L4.Prim (op, in_args, ro_args, out_args,_), alloc: Alloc) : InstrSig =
    let
      val in_vars_list = L4utils.from_decllist_to_varlist in_args
      val ro_vars_list = L4utils.from_decllist_to_varlist ro_args
      val out_vars_list = L4utils.from_decllist_to_varlist out_args
    in
      []
  end


(*Contract: reg_c has to be 0 on entry*)
  fun emit_entry (block : L4.block) : InstrSig list =
    let
      val lbls = L4utils.get_block_labels (block, Entries)
      fun go ([], accum) = List.rev (UniArith ("NEG", reg_c) :: accum)
        | go (lbl::rest, accum) =
            go (rest,
                UniArith ("SUB1", reg_c)
                :: BranchRegOff ("BGEZ", reg_c, lbl ^ "s")
                :: Lbl (lbl ^ "d")
                :: acc)
    in
      go (lbls, [])
    end

  fun emit_exit (block : L4.block) : InstrSig list =
    let
      val lbls = L4utils.get_block_labels (block, Exits)
      fun go ([], acc) = List.rev acc
        | go (lbl::rest, acc) =
            go (rest,
                UniArith ("ADD1", reg_c)
                :: BranchRegOff ("BGEZ", reg_c, lbl ^ "d")
                :: Lbl (lbl ^ "s")
                :: acc)
    in
      UniArith ("NEG", reg_c) :: go (lbls, [])
    end






  fun emit_function (_ : L4.func, _ : Allocation) : string list =
    raise Fail "TODO: emit function"

  fun emit_program (_ : L4.program, _ : (string * Allocation) list) : string =
    raise Fail "TODO: emit program"
end
