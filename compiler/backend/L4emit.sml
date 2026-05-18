structure L4emit =
struct
  open L4emit_core

  type SID = string
  type Alloc = L4regalloc.Alloc
  type EdgeArgsMap = L4utils.EdgeArgsMap
  type Liveness = L4liveness.Liveness
  type BlockMap = L4utils.BlockMap
  type CallRec = L4emit_call.CallRec

  type EmitCtx =
    { block_map_f : (SID, BlockMap) Binarymap.dict
    , alloc_map_f : (SID, Alloc) Binarymap.dict
    , edge_args_map_f : (SID, EdgeArgsMap) Binarymap.dict
    , liveness_map_f : (SID, Liveness) Binarymap.dict
    }

  fun lookup_or_fail (m, k, msg) =
    case Binarymap.peek (m, k) of
      SOME v => v
    | NONE => raise Fail msg

  fun instr_pos (L4.Prim (_, _, _, _, p)) = p
    | instr_pos (L4.Call (_, _, _, _, p)) = p
    | instr_pos (L4.Uncall (_, _, _, _, p)) = p

  fun entry_labels_of (((labels, _, _), _, _) : L4.block) = labels
  fun entry_args_of (((_, args, _), _, _) : L4.block) = args
  fun exit_of ((_, _, ex) : L4.block) = ex

  fun has_label (want : string, labels : string list) : bool =
    List.exists (fn l => l = want) labels

  fun begin_block_of (blocks : L4.block list) : L4.block =
    case List.find (fn b => has_label ("Begin", entry_labels_of b)) blocks of
      SOME b => b
    | NONE => raise Fail "emit: function has no Begin block"

  fun block_to_end_of (blocks : L4.block list) : L4.block option =
    List.find
      (fn b =>
        let val (_, labels, _) = exit_of b
        in has_label ("End", labels) end)
      blocks

  fun first_entry_stem (((labels, _, _), _, _) : L4.block) : string =
    case labels of
      l :: _ => l
    | [] => raise Fail "emit: block has no entry labels"

  fun source_label_for_exit_to
    (name_of : string -> string, block : L4.block, dst_label : string)
    : string =
    let
      val (_, exit_labels, _) = exit_of block
      val src_stem = name_of (first_entry_stem block)
    in
      if List.length exit_labels > 1
      then L4emit_bounds.arm_source_label (src_stem, dst_label)
      else src_stem ^ ".source"
    end

  fun name_of_instance (instance_id : string) (lbl : string) : string =
    "func." ^ instance_id ^ "_" ^ lbl

  fun instance_id_of_call (recd : CallRec) : string =
    #callee recd ^ "__" ^ #caller_site recd

  fun get_instr_info (lv : Liveness, pos : L4.pos) : L4utils.InstrInfo =
    let val instr_live = #instr_live lv
    in
      case Binarymap.peek (instr_live, pos) of
        SOME info => info
      | NONE => raise Fail "emit: missing liveness info for instruction"
    end

  fun emit_input_loads
    (alloc : Alloc, decls : L4.args, values : int list)
    : InstrSig list =
    let
      val pairs = ListPair.zip (decls, values)

      fun emit_one (d : L4.decl, k : int) : InstrSig list =
        case d of
          L4.VarD (v, _) =>
            (case Binarymap.peek (alloc, v) of
               SOME r => [ImmArith ("XORI", r, k)]
             | NONE => [])
        | L4.ConstD _ => []
    in
      List.concat (List.map emit_one pairs)
    end

  fun emit_prim_instr
    (alloc : Alloc, instance_id : string, instr : L4.instr)
    : InstrSig list =
    case instr of
      L4.Prim (opn, in_args, ro_args, out_args, pos) =>
        let
          val lbl_prefix = "func." ^ instance_id ^ "_pos." ^ Int.toString (#1 pos)
        in
          L4emit_prim.emit_prim ((opn, in_args, ro_args, out_args), alloc, lbl_prefix)
        end
    | _ => raise Fail "emit_prim_instr: expected primitive"

  fun emit_instrs_in_block
    (alloc : Alloc, liveness : Liveness, instance_id : string,
     call_acc : L4emit_call.CallMap, instrs : L4.instr list)
    : InstrSig list * L4emit_call.CallMap * CallRec list =
    List.foldl
      (fn (instr, (acc_emit, acc_call_map, acc_new_calls)) =>
        case instr of
          L4.Prim _ =>
            (acc_emit @ emit_prim_instr (alloc, instance_id, instr), acc_call_map, acc_new_calls)
        | L4.Call (callee, in_args, ro_args, out_args, pos) =>
            let
              val info = get_instr_info (liveness, pos)
              val spills = L4emit_call.spill_regs_for_call (info, alloc, in_args, ro_args)
              val recd =
                L4emit_call.make_record
                  (instance_id, callee, pos, in_args, ro_args, out_args, alloc, spills)
              val call_map' = L4emit_call.insert_call (acc_call_map, recd)
              val flow = L4emit_call.emit_callsite_flow recd
            in
              (acc_emit @ flow, call_map', acc_new_calls @ [recd])
            end
        | L4.Uncall _ =>
            raise Fail "emit: Uncall is not supported in this build")
      ([], call_acc, [])
      instrs

  fun emit_block
    (block_id : int, block : L4.block,
     block_map : BlockMap, edge_args : EdgeArgsMap, alloc : Alloc, liveness : Liveness,
     instance_id : string, call_acc : L4emit_call.CallMap)
    : InstrSig list * L4emit_call.CallMap * CallRec list =
    let
      val name_of = name_of_instance instance_id
      val (exit_emit, transfer_emit, entry_emit) =
        L4emit_bounds.emit_boundaries (block, block_map, edge_args, alloc, block_id, name_of)
      val (_, instrs, _) = block
      val (instr_emit, call_map', new_calls) =
        emit_instrs_in_block (alloc, liveness, instance_id, call_acc, instrs)
    in
      (transfer_emit @ entry_emit @ instr_emit @ exit_emit, call_map', new_calls)
    end

  fun emit_blocks
    (block_map : BlockMap, edge_args : EdgeArgsMap, alloc : Alloc, liveness : Liveness,
     instance_id : string, call_acc : L4emit_call.CallMap)
    : InstrSig list * L4emit_call.CallMap * CallRec list =
    List.foldl
      (fn ((bid, block), (acc_emit, acc_call_map, acc_calls)) =>
        let
          val (chunk, call_map', new_calls) =
            emit_block
              (bid, block, block_map, edge_args, alloc, liveness, instance_id, acc_call_map)
        in
          (acc_emit @ chunk, call_map', acc_calls @ new_calls)
        end)
      ([], call_acc, [])
      (Intmap.listItems block_map)

  fun emit_end_bridge
    (name_of : string -> string, blocks : L4.block list, return_dest : string,
     out_swap : InstrSig list)
    : InstrSig list =
    case block_to_end_of blocks of
      NONE => []
    | SOME b =>
        let
          val end_transfer = name_of "End" ^ ".transfer"
          val end_mm = name_of "End" ^ ".mm"
          val src = source_label_for_exit_to (name_of, b, "End")
        in
          [Lbl end_transfer, BranchOff ("BRA", src)]
          @ out_swap
          @ [Lbl end_mm, BranchOff ("BRA", return_dest)]
        end

  fun emit_function_instance
    (ctx : EmitCtx, f_name : string, f_ro : L4.args, blocks : L4.block list,
     instance_id : string, maybe_call : CallRec option,
     call_acc : L4emit_call.CallMap)
    : InstrSig list * L4emit_call.CallMap * CallRec list =
    let
      val block_map = lookup_or_fail (#block_map_f ctx, f_name, "emit: missing block map")
      val edge_args = lookup_or_fail (#edge_args_map_f ctx, f_name, "emit: missing edge args")
      val alloc = lookup_or_fail (#alloc_map_f ctx, f_name, "emit: missing alloc")
      val liveness = lookup_or_fail (#liveness_map_f ctx, f_name, "emit: missing liveness")

      val name_of = name_of_instance instance_id
      val begin_block = begin_block_of blocks
      val begin_entry_args = entry_args_of begin_block
      val callee_in_args =
        case begin_entry_args of
          [] => []
        | ctrl0 :: xs => xs

      val call_prologue =
        case maybe_call of
          NONE => []
        | SOME recd =>
            [ Lbl (L4emit_call.transfer_label recd)
            , BranchOff ("BRA", L4emit_call.source_label recd)
            ]
            @ L4emit_call.emit_transfer_in (recd, callee_in_args, f_ro, alloc)
            @ [ Lbl (#caller_site recd ^ "_call")
              , BranchOff ("BRA", "func." ^ instance_id)
              ]

      val entry_reset_prefix =
        case maybe_call of
          NONE => [Lbl ("func." ^ instance_id)]
        | SOME recd =>
            [ Lbl ("func." ^ instance_id)
            , BranchOff ("BRA", #caller_site recd ^ "_call")
            ]

      val (body_emit, call_map', new_calls) =
        emit_blocks (block_map, edge_args, alloc, liveness, instance_id, call_acc)

      val out_swap =
        case maybe_call of
          NONE => []
        | SOME recd =>
            (case block_to_end_of blocks of
               SOME end_block =>
                 let
                   val (end_args, _, _) = exit_of end_block
                   val end_nonctrl_args =
                     case end_args of
                       [] => []
                     | ctrl0 :: xs => xs
                   val out_transfer =
                     L4emit_call.emit_transfer_out (recd, end_nonctrl_args, alloc)
                   val ro_restore =
                     L4emit_call.emit_transfer_ro_restore (recd, f_ro, alloc)
                 in
                   out_transfer @ ro_restore
                 end
             | NONE => [])

      val return_dest =
        case maybe_call of
          NONE => "terminate"
        | SOME recd => L4emit_call.return_target_label recd

      val end_bridge = emit_end_bridge (name_of, blocks, return_dest, out_swap)
    in
      ( call_prologue
        @ entry_reset_prefix
        @ body_emit
        @ end_bridge
      , call_map'
      , new_calls
      )
    end

  fun emit_program (prog : L4.program, input_args : int list) : string =
    let
      val reqs = L4backend.build_emit_rq prog

      val block_map_f = L4backend.build_blockmap_f prog

      val ctx : EmitCtx =
        { block_map_f = block_map_f
        , alloc_map_f = #alloc_map_f reqs
        , edge_args_map_f = #edge_args_map_f reqs
        , liveness_map_f = #liveness_map_f reqs
        }

      val (main_name, main_ro, main_blocks, _) =
        case prog of
          [] => raise Fail "emit_program: empty program"
        | f :: _ => f

      val main_alloc = lookup_or_fail (#alloc_map_f reqs, main_name, "emit: missing main alloc")
      val main_begin = begin_block_of main_blocks
      val main_begin_args =
        case entry_args_of main_begin of
          [] => []
        | ctrl0 :: xs => xs

      val load_targets = main_begin_args @ main_ro
      val input_loads = emit_input_loads (main_alloc, load_targets, input_args)

      val empty_call_map = L4emit_call.empty_call_map ()

      val (main_emit, call_map_after_main, main_calls) =
        emit_function_instance
          (ctx, main_name, main_ro, main_blocks, main_name, NONE, empty_call_map)

      fun already_done (iid : string, done : string list) : bool =
        List.exists (fn x => x = iid) done

      fun find_func (fname : string) : (string * L4.args * L4.block list * L4.pos) =
        case List.find (fn (n, _, _, _) => n = fname) prog of
          SOME f => f
        | NONE => raise Fail ("emit: unknown callee '" ^ fname ^ "'")

      fun emit_call_instances
        (pending : CallRec list, done_ids : string list,
         acc_emit : InstrSig list, acc_call_map : L4emit_call.CallMap)
        : InstrSig list =
        case pending of
          [] => acc_emit
        | recd :: rest =>
            let
              val iid = instance_id_of_call recd
            in
              if already_done (iid, done_ids) then
                emit_call_instances (rest, done_ids, acc_emit, acc_call_map)
              else
                let
                  val (callee_name, callee_ro, callee_blocks, _) = find_func (#callee recd)
                  val (inst_emit, call_map', new_calls) =
                    emit_function_instance
                      (ctx, callee_name, callee_ro, callee_blocks, iid, SOME recd, acc_call_map)
                in
                  emit_call_instances (rest @ new_calls, iid :: done_ids, acc_emit @ inst_emit, call_map')
                end
            end

      val callee_emit = emit_call_instances (main_calls, [], [], call_map_after_main)

      val program_emit =
        [Lbl "start"]
        @ input_loads
        @ main_emit
        @ callee_emit
        @ [Lbl "terminate"]
    in
      L4pretty_printer.emit_text program_emit
    end
end
