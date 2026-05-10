structure L4emit_prim =
struct
  open L4emit_core
  type Arg = L4emit_core.Arg
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc
  type InstrSig = L4emit_core.InstrSig

  val NumRegs = 15
  val Reg0 = 0
  val RegControl = 1
  val RegConst = 2
  val RegInter = 3
  val RegKill = 4
  val RegStack = 5

  fun one (xs : 'a list, msg : string) : 'a =
    case xs of
      [x] => x
    | _ => raise Fail msg

  fun uni_arith (opn : string, in_decl : L4.decl, out_decl : L4.decl, alloc : Alloc) : InstrSig list =
    let
      val in_arg = get_arg (in_decl, alloc)
      val out_arg = get_arg (out_decl, alloc)
      val (setup, work_reg) =
        case in_arg of
          ConstArg imm => ([ImmArith ("XORI", RegConst, imm)], RegConst)
        | RegArg r => ([], r)
      val main_instr =
        case opn of
          "rol1" => [UniArith ("MUL2", work_reg)]
        | "ror1" => [UniArith ("DIV2", work_reg)]
        | "~" => [UniArith ("NEG", work_reg)]
        | _ => raise Fail ("uni_arith: unsupported op " ^ opn)
      val transfer =
        case out_arg of
          RegArg out_reg => xor_swap_regs (work_reg, out_reg)
        | ConstArg _ => raise Fail "uni_arith: out const should be assertion"
    in
      setup @ main_instr @ transfer
    end

  fun bin_arith (opn : string, in_decl : L4.decl, ro_decl : L4.decl, out_decl : L4.decl, alloc : Alloc) : InstrSig list =
    let
      val in_arg = get_arg (in_decl, alloc)
      val ro_arg = get_arg (ro_decl, alloc)
      val out_arg = get_arg (out_decl, alloc)

      val (setup, src_reg, ro_reg, reset) =
        case (in_arg, ro_arg) of
          (RegArg in_reg, RegArg ro_r) => ([], in_reg, ro_r, [])
        | (RegArg in_reg, ConstArg imm) =>
            ([ImmArith ("XORI", RegConst, imm)], in_reg, RegConst, [ImmArith ("XORI", RegConst, imm)])
        | (ConstArg imm, RegArg ro_r) =>
            ([ImmArith ("XORI", RegInter, imm)], RegInter, ro_r, [])
        | (ConstArg imm1, ConstArg imm2) =>
            ([ImmArith ("XORI", RegInter, imm1), ImmArith ("XORI", RegConst, imm2)], RegInter, RegConst, [ImmArith ("XORI", RegConst, imm2)])

      val main_instr =
        case opn of
          "+" => [BinArith ("ADD", src_reg, ro_reg)]
        | "-" => [BinArith ("SUB", src_reg, ro_reg)]
        | "xor" => [BinArith ("XOR", src_reg, ro_reg)]
        | _ => raise Fail ("bin_arith: unsupported op " ^ opn)

      val transfer =
        case out_arg of
          RegArg out_reg => xor_swap_regs (src_reg, out_reg)
        | ConstArg _ => raise Fail "bin_arith: out const should be assertion"
    in
      setup @ main_instr @ transfer @ reset
    end

  fun comp_proc (opn : string, in1 : Arg, ro1 : Arg, ro2 : Arg, lbl : string) : InstrSig list =
    let
      val comp_res =
        case in1 of
          RegArg r => ImmArith ("XORI", r, 1)
        | ConstArg _ => ImmArith ("XORI", RegConst, 1)

      val const_god =
        case in1 of
          RegArg _ => []
        | ConstArg in_imm => [ImmArith ("XORI", RegConst, in_imm)]

      fun less_than_proc (in1 : Arg, ro1 : Arg, ro2 : Arg, lbl : string) =
        const_god @
        (case (ro1, ro2) of
          (ConstArg i1, RegArg r2) =>
            [ ImmArith ("XORI", RegInter, i1)
            , BinArith ("SUB", RegInter, r2)
            , Lbl (lbl ^ "s")
            , BranchRegOff ("BGEZ", RegInter, lbl ^ "d")
            , comp_res
            , Lbl (lbl ^ "d")
            , BranchRegOff ("BGEZ", RegInter, lbl ^ "s")
            , BinArith ("ADD", RegInter, r2)
            , ImmArith ("XORI", RegInter, i1)
            ]
        | (RegArg r1, ConstArg i2) =>
            [ ImmArith ("XORI", RegInter, i2)
            , BinArith ("SUB", r1, RegInter)
            , Lbl (lbl ^ "s")
            , BranchRegOff ("BGEZ", r1, lbl ^ "d")
            , comp_res
            , Lbl (lbl ^ "d")
            , BranchRegOff ("BGEZ", r1, lbl ^ "s")
            , BinArith ("ADD", r1, RegInter)
            , ImmArith ("XORI", RegInter, i2)
            ]
        | (RegArg r1, RegArg r2) =>
            [ BinArith ("SUB", r1, r2)
            , Lbl (lbl ^ "s")
            , BranchRegOff ("BGEZ", r1, lbl ^ "d")
            , comp_res
            , Lbl (lbl ^ "d")
            , BranchRegOff ("BGEZ", r1, lbl ^ "s")
            , BinArith ("ADD", r1, r2)
            ]
        | (ConstArg i1, ConstArg i2) =>
            let val c = if i1 < i2 then 1 else 0
            in [ImmArith ("XORI", RegConst, c)] end)
        @ const_god

      fun greater_than_proc (in1 : Arg, ro1 : Arg, ro2 : Arg, lbl : string) =
        less_than_proc (in1, ro2, ro1, lbl ^ "_gt")

      fun less_equal_proc (in1 : Arg, ro1 : Arg, ro2 : Arg, lbl : string) =
        greater_than_proc (in1, ro1, ro2, lbl ^ "_le") @ [comp_res]

      fun greater_equal_proc (in1 : Arg, ro1 : Arg, ro2 : Arg, lbl : string) =
        less_than_proc (in1, ro1, ro2, lbl ^ "_ge") @ [comp_res]

      fun equal_proc (in1 : Arg, ro1 : Arg, ro2 : Arg, lbl : string) =
        less_than_proc (in1, ro1, ro2, lbl ^ "_eq_lt")
        @ greater_than_proc (in1, ro1, ro2, lbl ^ "_eq_gt")
        @ [comp_res]
    in
      case opn of
        "<" => less_than_proc (in1, ro1, ro2, lbl)
      | ">" => greater_than_proc (in1, ro1, ro2, lbl)
      | "<=" => less_equal_proc (in1, ro1, ro2, lbl)
      | ">=" => greater_equal_proc (in1, ro1, ro2, lbl)
      | "=" => equal_proc (in1, ro1, ro2, lbl)
      | _ => raise Fail "comp_proc: unsupported comparator"
    end

  fun comp_arith (opn : string, in_decl : L4.decl, ro_decls : L4.args, out_decl : L4.decl, alloc : Alloc) : InstrSig list =
    let
      val in_arg = get_arg (in_decl, alloc)
      val (ro1_decl, ro2_decl) =
        case ro_decls of
          [a, b] => (a, b)
        | _ => raise Fail "comp_arith: expected 2 ro args"
      val ro1 = get_arg (ro1_decl, alloc)
      val ro2 = get_arg (ro2_decl, alloc)
      val out_arg = get_arg (out_decl, alloc)
      val lbl = gen_lbl "cmp"
      val comp_instrs = comp_proc (opn, in_arg, ro1, ro2, lbl)
      val transfer =
        case (in_arg, out_arg) of
          (RegArg i1, RegArg o1) => xor_swap_regs (i1, o1)
        | (ConstArg _, RegArg o1) => xor_swap_regs (RegConst, o1)
        | (_, ConstArg _) => raise Fail "comp_arith: out const should be assertion"
    in
      comp_instrs @ transfer
    end

  fun emit_prim ((opn, in_args, ro_args, out_args), alloc) : InstrSig list =
    let
      val in_decl = one (in_args, "emit_prim: expected 1 in arg")
      val out_decl = one (out_args, "emit_prim: expected 1 out arg")
    in
      case opn of
         "rol1" => uni_arith (opn, in_decl, out_decl, alloc)
       | "ror1" => uni_arith (opn, in_decl, out_decl, alloc)
       | "~" => uni_arith (opn, in_decl, out_decl, alloc)
       | "+" => bin_arith (opn, in_decl, one (ro_args, "emit_prim '+': expected 1 ro arg"), out_decl, alloc)
       | "-" => bin_arith (opn, in_decl, one (ro_args, "emit_prim '-': expected 1 ro arg"), out_decl, alloc)
       | "xor" => bin_arith (opn, in_decl, one (ro_args, "emit_prim 'xor': expected 1 ro arg"), out_decl, alloc)
       | "<" => comp_arith (opn, in_decl, ro_args, out_decl, alloc)
       | ">" => comp_arith (opn, in_decl, ro_args, out_decl, alloc)
       | "<=" => comp_arith (opn, in_decl, ro_args, out_decl, alloc)
       | ">=" => comp_arith (opn, in_decl, ro_args, out_decl, alloc)
       | "=" => comp_arith (opn, in_decl, ro_args, out_decl, alloc)
       | _ => raise Fail "emit_prim: unsupported op"
    end
end
