structure L4emit_call =
struct
  open L4emit_core
  type InstrInfo = L4utils.InstrInfo
  type Alloc = L4regalloc.Alloc
  type Reg = L4regalloc.Reg

  type Arg = L4emit_core.Arg
  type InstrSig = L4emit_core.InstrSig

  val NumRegs = 15
  val Reg0 = 0
  val RegControl = 1
  val RegConst = 2
  val RegInter = 3
  val RegKill = 4
  val RegStack = 5

  fun dependency_swap 
    (moves0 : (Reg * Reg) list, scratch : Reg) 
    : InstrSig list =
    let
      val moves0 = List.filter (fn (s, d) => s <> d) moves0
      fun remove_one (m, xs) =
        let
          fun go ([], acc) = List.rev acc
            | go (y::ys, acc) =
                if y = m then List.rev acc @ ys
                else go (ys, y::acc)
        in
          go (xs, [])
        end
      fun srcs (xs) = List.map #1 xs
      fun subst_src (old_r, new_r, xs) = List.map 
        (fn (s, d) => (if s = old_r then new_r else s, d)) 
        xs
      fun find_ready xs =
        let
          val sset = srcs xs
        in
          List.find 
            (fn (s, d) => s <> d andalso not (List.exists (fn r => r = d) sset))
            xs
        end
      fun loop ([], acc) = List.rev acc | loop (xs, acc) = (case find_ready xs of
               SOME (s, d) =>
                 let
                   val rest = remove_one ((s, d), xs)
                     val emitted = L4emit_core.xor_swap_regs (s, d)
                 in
                   loop (rest, List.revAppend (emitted, acc))
                 end
             | NONE =>
                 (case xs of
                    [] => List.rev acc
                  | (s, _)::_ =>
                      let
                        val emitted = L4emit_core.xor_swap_regs (s, scratch)
                        val moved = subst_src (s, scratch, xs)
                      in
                        loop (moved, List.revAppend (emitted, acc))
                      end))
    in
      loop (moves0, [])
    end
    
  fun resolve_parallel_transfer 
    (pairs : (Arg * Reg) list, scratch : Reg)
    : InstrSig list =
    let
      val reg_moves =
        List.mapPartial
          (fn (arg, dst) =>
            case arg of
              RegArg src => SOME (src, dst)
            | ConstArg _ => NONE)
          pairs
      val const_moves =
        List.mapPartial
          (fn (arg, dst) =>
            case arg of
              ConstArg k => SOME (k, dst)
            | RegArg _ => NONE)
          pairs
      val reg_instrs = dependency_swap (reg_moves, scratch)
      val const_instrs =
        List.concat
          (List.map (fn (k, dst) => [ImmArith ("XORI", dst, k)]) const_moves)
    in
      reg_instrs @ const_instrs
  end

  fun emit_call
    (prog : L4.program, instr_info : InstrInfo, caller_alloc : Alloc, callee_aloc : Alloc)
    : InstrSig list =
    let
      val (callee_name, in_args, ro_args, _) =
        case #instr instr_info of
          L4.Call (f, in_a, ro_a, out_a, _) => (f, in_a, ro_a, out_a)
        | _ => raise Fail "emit_call: expected Call"

      val (_, callee_ro_args, callee_blocks, _) =
        case List.find (fn (fname, _, _, _) => fname = callee_name) prog of
          SOME f => f
        | NONE => raise Fail "emit_call: callee not found"

      val ((_, callee_in_args, _), _, _) = hd callee_blocks

      val callee_ro_regs =
        List.map
          (fn d =>
            case get_arg (d, callee_aloc) of
              RegArg r => r
            | ConstArg _ => raise Fail "emit_call: callee ro formal const")
          callee_ro_args

      val callee_in_regs =
        List.map
          (fn d =>
            case get_arg (d, callee_aloc) of
              RegArg r => r
            | ConstArg _ => raise Fail "emit_call: callee begin in formal const")
          callee_in_args

      val ro_pairs : (Arg * Reg) list =
        ListPair.zipEq
          (List.map (fn d => get_arg (d, caller_alloc)) ro_args, callee_ro_regs)

      val in_pairs : (Arg * Reg) list =
        ListPair.zipEq
          (List.map (fn d => get_arg (d, caller_alloc)) in_args, callee_in_regs)

      val transfer_instrs = resolve_parallel_transfer (ro_pairs @ in_pairs, RegInter)
      val call_jump = [BranchOff ("BRA", callee_name ^ "_Begin_d")]
    in
      transfer_instrs @ call_jump
    end

end
