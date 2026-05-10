structure L4emit :> L4emit =
struct
  open L4emit_core
  type Var = L4utils.Var
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc
  type EdgeArgsMap = L4utils.EdgeArgsMap
  type Liveness = L4liveness.Liveness
  val NumRegs = L4emit_core.NumRegs
  val Reg0 = L4emit_core.Reg0
  val RegControl = L4emit_core.RegControl
  val RegConst = L4emit_core.RegConst
  val RegInter = L4emit_core.RegInter
  val RegKill = L4emit_core.RegKill
  val RegStack = L4emit_core.RegStack

  type EmitReqs = L4backend.EmitReqs
  datatype Arg = datatype L4emit_core.Arg
  datatype InstrSig = datatype L4emit_core.InstrSig
  val gen_lbl = L4emit_core.gen_lbl
  val get_arg = L4emit_core.get_arg
  val xor_swap_regs = L4emit_core.xor_swap_regs


  fun emit_program (prog : L4.program, _ : (string * Alloc) list) : string =
    let
      val emit_reqs = L4backend.build_emit_rq (prog) 
      val alloc_map_f = #alloc_map_f emit_reqs
      val edge_args_map_f = #edge_args_map_f emit_reqs
      val liveness_map_f = #liveness_map_f emit_reqs

    fun emit_instr (instr: L4.instr, alloc, liveness) =
      case instr of
        L4.Prim (opn, in_args, ro_args, out_args, _) => 
          L4emit_prim.emit_prim ((opn, in_args, ro_args, out_args), alloc)
      | L4.Call (f_name, in_args, ro_args, out_args, pos) => 
          let 
            val callee_alloc = Binarymap.find (alloc_map_f, f_name)
            val instr_info = case Binarymap.peek (#instr_live liveness, pos) of
              SOME info => info
            | NONE => raise Fail "emit_program: call instr liveness missing"
          in L4emit_call.emit_call (prog, instr_info, alloc, callee_alloc) end
      | L4.Uncall (f_name, in_args, ro_args, out_args, pos) => 
          let 
            val callee_alloc = Binarymap.find (alloc_map_f, f_name)
            val instr_info = case Binarymap.peek ((#instr_live liveness), pos) of
              SOME info => info
            | NONE => raise Fail "emit_program: uncall instr liveness missing"
          in L4emit_call.emit_call (prog, instr_info, alloc, callee_alloc) end

    fun emit_block (block: L4.block, edge_map: EdgeArgsMap, alloc: Alloc,
      liveness: Liveness) : InstrSig list=
      let
        val (entry, instr_list, exit) = block
        val (_,_,(block_id,_)) = entry
        val entry_emit = L4emit_bounds.emit_entry (block)
        val instr_emit = List.concat(List.map (fn (instr) => emit_instr (instr, alloc, liveness)) instr_list)
        val exit_emit = L4emit_bounds.emit_exit (block, edge_map, block_id )
      in entry_emit @ instr_emit @ exit_emit end

    fun emit_function (func : L4.func) : InstrSig list =
      let
        val (f_name, ro_args, block_list, _) = func 
        val alloc: Alloc = Binarymap.find (alloc_map_f, f_name)
        val edge_map: EdgeArgsMap = Binarymap.find (edge_args_map_f, f_name)
        val liveness: Liveness = Binarymap.find (liveness_map_f, f_name)

        val block_emits = List.foldl
          (fn (block, accum) =>
            emit_block (block, edge_map, alloc, liveness) :: accum) 
          []
          block_list
        val name_emit = [Lbl ("func_" ^ f_name)]
      in name_emit @ List.concat(block_emits) end



      val (main_func, rest) = (hd prog, tl prog)
      val a = [Lbl ("start")] @ emit_function (main_func) @ [Lbl ("terminate")]
      val b = List.map (fn func => emit_function (func)) rest
      val prog_instrs = a @ List.concat b
    in
      L4pretty_printer.emit_text prog_instrs
    end

  fun emit_function (_ : L4.func, _ : Alloc) : string list =
    raise Fail "emit_function: use emit_program"


end










