structure L4emit_prim =
struct
  open L4emit_core
  type Arg = L4emit_core.Arg
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc
  type InstrSig = L4emit_core.InstrSig

  val NumRegs = 15
  val Reg0 = 0
  val RegConst = 15
  val RegInter = 14
  val RegStack = 13

  fun one (xs : 'a list, msg : string) : 'a =
    case xs of
      [x] => x
    | _ => raise Fail msg

  fun eval_unary_const (opn : string, x : int) : int =
    case opn of
      "rol1" => x * 2
    | "ror1" => x div 2
    | "~" => ~x
    | _ => raise Fail ("uni_arith: unsupported op " ^ opn)

  fun eval_binary_const (opn : string, x : int, y: int) : int =
    case opn of
      "+" => x + y
    | "-" => x - y
    | "xor" => L4utils.int_xor(x, y)
    | _ => raise Fail ("bin_arith: unsupported op " ^ opn)

  fun emit_bin_main (opn : string, dst : Reg, src : Reg) : InstrSig list =
    case opn of
      "+" => [BinArith ("ADD", dst, src)] 
    | "-" => [BinArith ("SUB", dst, src)]
    | "xor" => [BinArith ("XOR", dst, src)] 
    | _ => raise Fail ("bin_arith: unsupported op " ^ opn)

  fun uni_arith (opn : string, src_decl : L4.decl, src_is_ro : bool, out_decl : L4.decl, alloc : Alloc) : InstrSig list =
    let
      val in_arg = get_arg (src_decl, alloc)
      val out_arg = get_arg (out_decl, alloc)
      val isa_op =
        case opn of
          "rol1" => "MUL2"
        | "ror1" => "DIV2"
        | "~" => "NEG"
        | _ => raise Fail ("uni_arith: unsupported op " ^ opn)
    in
      case out_arg of
        RegArg out_reg =>
          (case in_arg of
             ConstArg imm =>
               [ImmArith ("XORI", out_reg, eval_unary_const (opn, imm))]
           | RegArg src_reg =>
               if src_is_ro then
                 [Cmt ("# uni arith"), BinArith ("XOR", out_reg, src_reg), UniArith (isa_op, out_reg)]
               else
                Cmt ("# uni arith") :: UniArith (isa_op, src_reg) :: xor_swap_regs (src_reg, out_reg))
      | ConstArg imm_out => 
          (case in_arg of
             ConstArg _ =>
               []
           | RegArg src_reg =>
               if src_is_ro then
                 []
               else
                 Cmt ("# Uni assertion") :: [UniArith (isa_op, src_reg), ImmArith ("XORI", src_reg, imm_out)])
    end

  fun bin_arith (opn : string, in_decl : L4.decl, ro_decl : L4.decl, out_decl : L4.decl, alloc : Alloc) : InstrSig list =
    let
      val in_arg = get_arg (in_decl, alloc)
      val ro_arg = get_arg (ro_decl, alloc)
      val out_arg = get_arg (out_decl, alloc)
    in
      case out_arg of
        RegArg out_reg =>
          let 
            val sig_list =
              case (in_arg, ro_arg) of
                 (ConstArg x, ConstArg y) =>
                   [ImmArith ("XORI", out_reg, eval_binary_const (opn, x, y))]

               | (RegArg in_reg, RegArg ro_reg) =>
                   emit_bin_main (opn, in_reg, ro_reg)
                   @ xor_swap_regs (in_reg, out_reg)

               | (RegArg in_reg, ConstArg imm) =>
                   [ImmArith ("XORI", RegConst, imm)]
                   @ emit_bin_main (opn, in_reg, RegConst) 
                   @ [ImmArith ("XORI", RegConst, imm)]
                   @ xor_swap_regs (in_reg, out_reg) 

               | (ConstArg imm, RegArg ro_reg) =>
                   [ImmArith ("XORI", RegConst, imm)]
                   @ emit_bin_main (opn, RegConst, ro_reg)
                   @ xor_swap_regs (RegConst, out_reg)
            in Cmt ("# Bin arith") :: sig_list end
      | ConstArg imm_out => 
          let 
            val sig_list =
              case (in_arg, ro_arg) of
                 (ConstArg x, ConstArg y) =>
                   []
               | (RegArg in_reg, RegArg ro_reg) =>
                   emit_bin_main (opn, in_reg, ro_reg)
                   @ [ImmArith ("XORI", in_reg, imm_out)]

               | (RegArg in_reg, ConstArg imm) =>
                   [ImmArith ("XORI", RegConst, imm)]
                   @ emit_bin_main (opn, in_reg, RegConst)
                   @ [ImmArith ("XORI", in_reg, imm_out)]
                   @ [ImmArith ("XORI", RegConst, imm)]

               | (ConstArg imm, RegArg ro_reg) =>
                   [ImmArith ("XORI", RegConst, imm)]
                   @ emit_bin_main (opn, RegConst, ro_reg)
                   @ [ImmArith ("XORI", RegConst, imm_out)]
            in Cmt ("# Bin assertion") :: sig_list end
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

      fun less_than_proc (ro1 : Arg, ro2 : Arg, lbl : string) =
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
            in
              case in1 of
                RegArg r => [ImmArith ("XORI", r, c)]
              | ConstArg _ => [ImmArith ("XORI", RegConst, c)]
            end)
        @ const_god

      fun greater_than_proc (ro1 : Arg, ro2 : Arg, lbl : string) =
        less_than_proc (ro2, ro1, lbl ^ "_gt")

      fun less_equal_proc (ro1 : Arg, ro2 : Arg, lbl : string) =
        greater_than_proc (ro1, ro2, lbl ^ "_le") @ [comp_res]

      fun greater_equal_proc (ro1 : Arg, ro2 : Arg, lbl : string) =
        less_than_proc (ro1, ro2, lbl ^ "_ge") @ [comp_res]

      fun equal_proc (ro1 : Arg, ro2 : Arg, lbl : string) =
        less_than_proc (ro1, ro2, lbl ^ "_eq_lt")
        @ greater_than_proc (ro1, ro2, lbl ^ "_eq_gt")
        @ [comp_res]
    in
      case opn of
        "<" => less_than_proc (ro1, ro2, lbl)
      | ">" => greater_than_proc (ro1, ro2, lbl)
      | "<=" => less_equal_proc (ro1, ro2, lbl)
      | ">=" => greater_equal_proc (ro1, ro2, lbl)
      | "=" => equal_proc (ro1, ro2, lbl)
      | _ => raise Fail "comp_proc: unsupported comparator"
    end

  fun comp_prim
    (opn : string, in_decl : L4.decl, ro_decls : L4.args, out_decl : L4.decl,
     alloc : Alloc, lbl_prefix : string)
    : InstrSig list =
    let
      val in_arg = get_arg (in_decl, alloc)
      val (ro1_decl, ro2_decl) =
        case ro_decls of
          [a, b] => (a, b)
        | _ => raise Fail "comp_arith: expected 2 ro args"
      val ro1 = get_arg (ro1_decl, alloc)
      val ro2 = get_arg (ro2_decl, alloc)
      val out_arg = get_arg (out_decl, alloc)
      val lbl = gen_lbl (lbl_prefix ^ "_cmp")
      val comp_instrs = comp_proc (opn, in_arg, ro1, ro2, lbl)
    in
     case (in_arg, out_arg) of
        (RegArg i1, RegArg o1) => comp_instrs @ xor_swap_regs (i1, o1)
      | (ConstArg _, RegArg o1) => comp_instrs @ xor_swap_regs (RegConst, o1)
      | (ConstArg _, ConstArg _) => []
      | (RegArg i1, ConstArg imm_out) => comp_instrs @ [ImmArith ("XORI", i1, imm_out)]
    end


  fun emit_prim ((opn, in_args, ro_args, out_args), alloc, lbl_prefix : string) : InstrSig list =
    let
      val out_decl = one (out_args, "emit_prim: expected 1 out arg")
      fun unary_src () =
        case (in_args, ro_args) of
          ([d], []) => (d, false)
        | ([], [d]) => (d, true)
        | _ => raise Fail "emit_prim: unary op expects exactly one input in either in_args or ro_args"
      fun one_in () = one (in_args, "emit_prim: expected 1 in arg")
    in
      case opn of
        "rol1" => let val (src_decl, src_is_ro) = unary_src () in uni_arith (opn, src_decl, src_is_ro, out_decl, alloc) end
      | "ror1" => let val (src_decl, src_is_ro) = unary_src () in uni_arith (opn, src_decl, src_is_ro, out_decl, alloc) end
      | "~" => let val (src_decl, src_is_ro) = unary_src () in uni_arith (opn, src_decl, src_is_ro, out_decl, alloc) end
      | "+" => bin_arith (opn, one_in (), one (ro_args, "emit_prim '+': expected 1 ro arg"), out_decl, alloc)
      | "-" => bin_arith (opn, one_in (), one (ro_args, "emit_prim '-': expected 1 ro arg"), out_decl, alloc)
      | "xor" => bin_arith (opn, one_in (), one (ro_args, "emit_prim 'xor': expected 1 ro arg"), out_decl, alloc)
       | "<" => comp_prim (opn, one_in (), ro_args, out_decl, alloc, lbl_prefix)
       | ">" => comp_prim (opn, one_in (), ro_args, out_decl, alloc, lbl_prefix)
       | "<=" => comp_prim (opn, one_in (), ro_args, out_decl, alloc, lbl_prefix)
       | ">=" => comp_prim (opn, one_in (), ro_args, out_decl, alloc, lbl_prefix)
       | "=" => comp_prim (opn, one_in (), ro_args, out_decl, alloc, lbl_prefix)
      | _ => raise Fail "emit_prim: unsupported op"
    end
end
