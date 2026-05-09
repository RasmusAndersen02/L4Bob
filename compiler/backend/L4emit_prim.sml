structure L4emit_prim :> L4emit_prim =
struct
  type Var = L4utils.Var
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc
  val NumRegs = 15
  val Reg0 = 0
  val RegControl = 1
  val RegConst = 2
  val RegInter = 3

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


  fun uni_arith (opn : string, in_decl : L4.decl, out_decl : L4.decl) : InstrSig list =
    let
      val in_arg = L4emit.get_arg (in_decl)
      val out_arg = L4emit.get_arg (out_decl)
      val (build_consts, in_reg, reset_consts) =
        case in_arg of
          ConstArg imm => 
            ([ImmArith ("XORI", RegConst, imm)]
            , RegConst
            , [ImmArith ("XORI", RegConst, imm)])
        | RegArg reg => 
            ([], reg, [])

      val main_instr =
        case opn of
          "rol1" => [UniArith ("MUL2", in_reg)]
        | "ror1" => [UniArith ("DIV2", in_reg)]
        | "~"    => [UniArith ("NEG",  in_reg)]
        | _      => raise Fail ("uni_arith: unsupported op " ^ opn)
      val sig_list = build_consts @ main_instr @ reset_consts
    in
      case out_arg of
        RegArg out_reg =>
          if in_reg = out_reg then sig_list
          else sig_list @ L4emit.xor_swap_regs (in_reg, out_reg)
      | ConstArg _ =>
          raise Fail "uni_arith: [out]const -> should be assertion"
    end

  fun bin_arith (opn: string, in_decl: L4.decl, ro_decl: L4.decl, out_decl: L4.decl) =
    let
      val in_arg = L4emit.get_arg (in_decl)
      val ro_arg = L4emit.get_arg (ro_decl)
      val out_arg = L4emit.get_arg (out_decl)

      val (build_consts, src_reg, ro_reg, reset_consts) =
        case (in_arg, ro_arg) of
          (ConstArg imm, RegArg ro_reg) => 
            ([ImmArith ("XORI", RegConst, imm)]
            , RegConst
            , ro_reg
            , [ImmArith ("XORI", RegConst, imm)])
        | (RegArg in_reg, ConstArg imm) => 
            ([ImmArith ("XORI", RegConst, imm)]
            , in_reg
            , RegConst
            , [ImmArith ("XORI", RegConst, imm)])
        | (RegArg in_reg, RegArg ro_reg) => 
            ([]
            , in_reg
            , ro_reg
            , [])
            (* why would you do this? *)
        | (ConstArg imm1, ConstArg imm2) =>
            ([ImmArith ("XORI", RegConst, imm1)
            , ImmArith ("XORI", RegInter, imm2)]
            , RegConst
            , RegInter
            , [ImmArith ("XORI", RegConst, imm1)
            , ImmArith ("XORI", RegInter, imm2)])

      val main_instr =
        case opn of
          "+" => [BinArith ("ADD", src_reg, ro_reg)]
        | "-" => [BinArith ("SUB", src_reg, ro_reg)]
        | "xor" => [BinArith ("XOR", src_reg, ro_reg)]
        | _      => raise Fail ("bin_arith: unsupported op " ^ opn)
      val sig_list = build_consts @ main_instr @ reset_consts
    in
      case out_arg of
        RegArg out_reg => sig_list @ L4emit.xor_swap_regs (src_reg, out_reg)
      | ConstArg _ => raise Fail "bin_arith: [out]const: should be assertion"
  end

  fun comp_proc (opn: string, in1: Arg, ro1: Arg, ro2: Arg, lbl: string) =
    let
      val comp_res =
        case in1 of
          RegArg r => ImmArith ("XORI", r, 1)
        | ConstArg _ => ImmArith ("XORI", RegConst, 1)
      val const_god =
        case in1 of
          RegArg _ => []
        | ConstArg in_imm => [ImmArith ("XORI", RegConst, in_imm)]

      fun less_than_proc (in1: Arg, ro1: Arg, ro2: Arg, lbl: string) =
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
            let val comp_res = if i1 < i2 then 1 else 0
            in [ImmArith ("XORI", RegConst, comp_res)] end)
        @ const_god

      fun greater_than_proc (in1: Arg, ro1: Arg, ro2: Arg, lbl: string) =
        less_than_proc (in1, ro2, ro1, lbl ^ "_gt")

      fun less_equal_proc (in1: Arg, ro1: Arg, ro2: Arg, lbl: string) =
        greater_than_proc (in1, ro1, ro2, lbl ^ "_le")
        @ [comp_res]

      fun greater_equal_proc (in1: Arg, ro1: Arg, ro2: Arg, lbl: string) =
        less_than_proc (in1, ro1, ro2, lbl ^ "_ge")
        @ [comp_res]

      fun equal_proc (in1: Arg, ro1: Arg, ro2: Arg, lbl: string) =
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
      | _ => raise Fail "comp_proc: Invalid comparator operator"
  end

  fun comp_arith (opn: string, in_decl: L4.decl, ro_decls: L4.args, out_decl: L4.decl) =
    let
      val in_arg = L4emit.get_arg (in_decl)
      val left_ro = L4emit.get_arg (hd ro_decls)
      val right_ro = L4emit.get_arg (last ro_decls)
      val out_arg = L4emit.get_arg (out_decl)
      val lbl = L4emit.gen_lbl ("cmp")
      val comp_result =
        comp_proc (opn, in_arg, left_ro, right_ro, lbl)

      val sig_list =
        case (in_arg, out_arg) of
          (RegArg i1, RegArg o1) => 
            comp_result @ L4emit.xor_swap_regs (i1, o1)
        | (ConstArg _, RegArg o1) => 
            comp_result @ L4emit.xor_swap_regs (RegConst, o1)
        | (_, ConstArg _) => raise Fail "comp_arith: [in]_, [out]const: Should be assertion"
    in
      sig_list
    end


  fun emit_prim (L4.Prim (opn: string, in_args: L4.args, ro_args: L4.args, out_args: L4.args)) 
    : InstrSig list =
      case (L4emit.get_arg (hd in_args), L4emit.get_arg (hd out_args)) of
        (ConstArg _, ConstArg _) => 
          raise Fail "emit_prim: [in]const -> [out]const: not illegal but litterally meaningless?" 
      | (RegArg sp_reg, ConstArg _) => 
          [Exch ("EXCH", sp_reg, RegKill), UniArith ("ADD1", RegKill)] 
      | (_, RegArg _) =>  
        case opn of 
          "rol1" => uni_arith (opn, hd in_args, hd out_args) 
        | "ror1" => uni_arith (opn, hd in_args, hd out_args) 
        | "~"    => uni_arith (opn, hd in_args, hd out_args) 
        | "+" => bin_arith (opn, hd in_args, hd ro_args, hd out_args) 
        | "-" => bin_arith (opn, hd in_args, hd ro_args, hd out_args) 
        | "xor" => bin_arith (opn, hd in_args, hd ro_args, hd out_args) 
        | "<" => comp_arith (opn, hd in_args, ro_args, hd out_args)
        | ">" => comp_arith (opn, hd in_args, ro_args, hd out_args)
        | "<=" => comp_arith (opn, hd in_args, ro_args, hd out_args)
        | ">=" => comp_arith (opn, hd in_args, ro_args, hd out_args)
        | "=" => comp_arith (opn, hd in_args, ro_args, hd out_args)
        | _ => 
            raise Fail "emit_prim: unsupported op, how'd you get through the typechecker?"
      

  (* fun less_than_proc (in1: Arg, ro1: Arg, ro2: Arg, lbl: string) = *)
  (*   case (a1, a2) of *)
  (*     (RegArg r1, RegArg r2) => *)
  (*       [ BinArith ("SUB", r1, r2) *)
  (*       , Lbl (lbl ^ "s") *)
  (*       , BranchRegOff ("BGEZ", r1, lbl ^ "d") *)
  (*       , ImmArith ("XORI", RegConst, 1) *)
  (*       , Lbl (lbl ^ "d") *)
  (*       , BranchRegOff ("BGEZ", r1, lbl ^ "s") *)
  (*       , BinArith ("ADD", r1, r2) *)
  (*       ] *)
  (*   | (ConstArg i1, RegArg r2) => *)
  (*       [ ImmArith ("XORI", RegInter, i1) *)
  (*       , BinArith ("SUB", RegInter, r2) *)
  (*       , Lbl (lbl ^ "s") *)
  (*       , BranchRegOff ("BGEZ", RegInter, lbl ^ "d") *)
  (*       , ImmArith ("XOR", if in1 ConstArg then RegConst else RegArg r, 1) *)
  (*       , Lbl (lbl ^ "d") *)
  (*       , BranchRegOff ("BGEZ", RegInter, lbl ^ "s") *)
  (*       , BinArith ("ADD", RegInter, r2) *)
  (*       , ImmArith ("XORI", RegInter, i1) *)
  (*       ] *)
  (*   | (RegArg r1, ConstArg i2) => *)
  (*       [ ImmArith ("XORI", RegInter, i2) *)
  (*       , BinArith ("SUB", r1, RegInter) *)
  (*       , Lbl (lbl ^ "s") *)
  (*       , BranchRegOff ("BGEZ", r1, lbl ^ "d") *)
  (*       , ImmArith ("XORI", RegConst, 1) *)
  (*       , Lbl (lbl ^ "d") *)
  (*       , BranchRegOff ("BGEZ", r1, lbl ^ "s") *)
  (*       , BinArith ("ADD", r1, RegInter) *)
  (*       , ImmArith ("XORI", RegInter, i2) *)
  (*       ] *)
  (*   | (ConstArg i1, ConstArg i2) => *)
  (*       let val comp_res = if i1 < i2 then 1 else 0 *)
  (*       in [ImmArith ("XORI", RegConst, comp_res)] end *)
end
