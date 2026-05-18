structure L4pretty_printer =
struct
  open L4emit_core

  fun emit_int (n : int) : string =
    let
      val s = Int.toString n
    in
      if String.size s > 0 andalso String.sub (s, 0) = #"~"
      then "-" ^ String.extract (s, 1, NONE)
      else s
    end

  fun emit_atomic (BinArith (keyword, regd, regs)) : string =
      keyword ^ " reg" ^ Int.toString regd ^ ", reg" ^ Int.toString regs
    | emit_atomic (UniArith (keyword, regd)) =
      keyword ^ " reg" ^ Int.toString regd
    | emit_atomic (ImmArith (keyword, regd, imm)) =
      keyword ^ " reg" ^ Int.toString regd ^ ", " ^ emit_int imm
    | emit_atomic (BranchReg (keyword, regd)) =
      keyword ^ " reg" ^ Int.toString regd
    | emit_atomic (BranchOff (keyword, ref_lbl)) =
      keyword ^ " " ^ ref_lbl
    | emit_atomic (BranchRegOff (keyword, regd, ref_lbl)) =
      keyword ^ " reg" ^ Int.toString regd ^ ", " ^ ref_lbl
    | emit_atomic (Exch (keyword, regd, rega)) =
      keyword ^ " reg" ^ Int.toString regd ^ ", reg" ^ Int.toString rega
    | emit_atomic (Lbl lbl) =
      "_" ^ lbl ^ "_"
    | emit_atomic (Cmt cmt) =
      "# " ^ cmt

  fun emit_lines (instrs : InstrSig list) : string list =
    List.map emit_atomic instrs

  fun emit_text (instrs : InstrSig list) : string =
    String.concatWith "\n" (emit_lines instrs) ^ "\n"

  fun has_basm_suffix (path : string) : bool =
    let
      val n = String.size path
      val suf = ".basm"
      val m = String.size suf
    in
      n >= m andalso String.extract (path, n - m, NONE) = suf
    end

  fun ensure_basm_path (path : string) : string =
    if has_basm_suffix path then path else path ^ ".basm"

  fun write_basm (path : string, instrs : InstrSig list) : string =
    let
      val out_path = ensure_basm_path path
      val out = TextIO.openOut out_path
      val _ = TextIO.output (out, emit_text instrs)
      val _ = TextIO.closeOut out
    in
      out_path
    end
end
