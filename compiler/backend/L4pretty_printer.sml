
  fun emit_atomic (BinArith (keyword, regd, regs)) : string =
      keyword ^ " " ^ "reg" ^ Int.toString regd ^ ", " ^ "reg" ^ Int.toString regs
    | emit_atomic (UniArith (keyword, regd)) = 
      keyword ^ " " ^ "reg" ^ Int.toString regd
    | emit_atomic (ImmArith (keyword, regd, imm)) =
      keyword ^ " " ^ "reg" ^ Int.toString regd ^ ", " ^ Int.toString imm
    | emit_atomic (BranchReg (keyword, regd)) = 
      keyword ^ " " ^ "reg" ^ Int.toString regd
    | emit_atomic (BranchOff (keyword, ref)) = 
      keyword ^ " " ^ ref
    | emit_atomic (BranchRegOff (keyword, regd, ref)) = 
      keyword ^ " " ^ "reg" ^ Int.toString regd ^ ", " ^ ref
    | emit_atomic (Exch (keyword, regd, rega)) = 
      keyword ^ " " ^ "reg" ^ Int.toString regd ^ ", " ^ "reg" ^ Int.toString rega 
    | emit_atomic (Lbl (lbl)) = 
      "_" ^ lbl ^ "_" 
