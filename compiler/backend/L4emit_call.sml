structure L4emit_call :> L4emit_call =
struct

  val alloc = L4emit.alloc

  fun emit_call (prog: L4.program, instr_info: InstrInfo) =
    let
      val instr = #instr instr_info
      val (callee_name, in_args, ro_args, out_args) = 
        case #instr instr_info of
          L4.Call (f_name, in_a, ro_a, out_a, _) => (f_name, in_a, ro_a, out_a)
        | L4.Prim _ => raise Fail "emit_call: used on Prim"
        | L4.Uncall _ => raise Fail "emit_call: used on Uncall"

      val in_regs = List.map 
        (fn decl => L4emit.get_arg (decl))
        in_args
      val ro_regs = List.map 
        (fn decl => L4emit.get_arg (decl))
        ro_args
      val out_regs = List.map 
        (fn decl => L4emit.get_arg (decl))
        out_args

      val live_vars = #live_in (#lv instr_info)
      val used_vars = L4utils.from_decllist_to_varset (in_args @ ro_args)
      val spilled_vars = Binaryset.difference (live_vars, used_vars)
      val spilled_regs = Binaryset.foldl
        (fn (spill_var, accum) => 
          case Binarymap.peek (alloc, spill_var) of
            SOME var => var::accum
          | NONE => accum)
        []
        spilled_vars

      val callee_func = List.find 
        (fn ((func_name, _, _, _)) => func_name = callee_name)
        prog
      val (_, callee_ro_args, callee_blocks, _) = case callee_func of
        SOME fnc => fnc
      | NONE => raise Fail "dsfasdfas"
      val callee_ro_regs = List.map 
        (fn decl => L4emit.get_arg (decl))
        callee_ro_args
      val ((_, callee_in_args,_), _, _) = (hd callee_blocks)
      val callee_in_regs = List.map
        (fn decl => L4emit.get_arg (decl))
        callee_in_args

      val ro_transfer = case (ro_regs, callee_ro_regs) of
        (_, ConstArg _) => raise Fail "emit_call: [const]callee RO -> senseless"
        (* even if r2 was occupied by caller var, it has been spilled *)
      | (ConstArg c1, RegArg r2) => [ImmArith ("XORI", r2, c1 )]
      | (ConstArg c1, RegArg r2) => [ImmArith ("XORI", r2, c1 )]



      val a = List.partition
    in
  end
    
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
      fun loop ([], acc) = List.rev acc
        | loop (xs, acc) =
            (case find_ready xs of
               SOME (s, d) =>
                 let
                   val rest = remove_one ((s, d), xs)
                   val emitted = L4emit.xor_swap_regs (s, d)
                 in
                   loop (rest, List.revAppend (emitted, acc))
                 end
             | NONE =>
                 (case xs of
                    [] => List.rev acc
                  | (s, _)::_ =>
                      let
                        val emitted = L4emit.xor_swap_regs (s, scratch)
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
      val const_instrs =
        List.concat
          (List.mapPartial
            (fn (arg, dst) =>
              case arg of
                ConstArg k => SOME [ImmArith ("XORI", dst, k)]
              | RegArg _ => NONE)
            pairs)
    in
      dependency_swap (reg_moves, scratch) @ const_instrs
    end


      (* RO-arguments are passed to the funciton RO's, in-arguments are passed in the Begin block *)
      (* i partition the ro's and in's from the ones not used in the func-call. *)
      (* spill the not used. The out's will have a reg allocated, we'll have to *)
      (* merge the exit args of the End block with these. And likewise match the in *)
      (*   arguments with the entry args of the Begin block *)

end
