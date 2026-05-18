structure L4emit_call =
struct
  open L4emit_core

  type Var = L4utils.Var
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc
  type InstrInfo = L4utils.InstrInfo

  type CallRec =
    { callee : string
    , caller_id : string
    , caller_site : string
    , return_site : string
    , call_line : int
    , in_args : L4.args
    , ro_args : L4.args
    , out_args : L4.args
    , caller_alloc : Alloc
    , spill_regs : Reg list
    }

  type CallMap = (string, CallRec list) Binarymap.dict

  fun empty_call_map () : CallMap = L4utils.ini_str_map ()

  fun line_of_pos ((ln, _) : L4.pos) : int = ln

  fun caller_site_of (caller_id : string, pos : L4.pos) : string =
    "func." ^ caller_id ^ "_pos." ^ Int.toString (line_of_pos pos)

  fun return_site_of (caller_id : string, pos : L4.pos) : string =
    "func." ^ caller_id ^ "_pos." ^ Int.toString (line_of_pos pos + 1) ^ "_return"

  fun source_label (recd : CallRec) : string = #caller_site recd ^ "_source"
  fun transfer_label (recd : CallRec) : string = #caller_site recd ^ "_transfer.in"
  fun return_label (recd : CallRec) : string = #return_site recd
  fun return_target_label (recd : CallRec) : string = #return_site recd ^ ".target"

  fun callee_instance_id (recd : CallRec) : string =
    #callee recd ^ "__" ^ #caller_site recd

  fun callee_end_mm_label (recd : CallRec) : string =
    "func." ^ callee_instance_id recd ^ "_End.mm"

  fun add_reg_unique (r : Reg, regs : Reg list) : Reg list =
    if List.exists (fn x => x = r) regs then regs else regs @ [r]

  fun spill_regs_for_call
    (instr_info : InstrInfo, alloc : Alloc, in_args : L4.args, ro_args : L4.args)
    : Reg list =
    let
      val live_in = #live_in (#lv instr_info)
      val live_vars = Binaryset.listItems live_in
      val keep_vars =
        L4utils.from_decllist_to_varset (in_args @ ro_args)

      fun fold_var (v : Var, regs : Reg list) : Reg list =
        if Binaryset.member (keep_vars, v) then regs
        else
          case Binarymap.peek (alloc, v) of
            SOME r =>
              if r > 0 andalso r <> RegStack then add_reg_unique (r, regs)
              else regs
          | NONE => regs
    in
      List.foldl fold_var [] live_vars
    end

  fun make_record
    (caller_id : string, callee : string, pos : L4.pos,
     in_args : L4.args, ro_args : L4.args, out_args : L4.args,
     caller_alloc : Alloc, spill_regs : Reg list)
    : CallRec =
    { callee = callee
    , caller_id = caller_id
    , caller_site = caller_site_of (caller_id, pos)
    , return_site = return_site_of (caller_id, pos)
    , call_line = line_of_pos pos
    , in_args = in_args
    , ro_args = ro_args
    , out_args = out_args
    , caller_alloc = caller_alloc
    , spill_regs = spill_regs
    }

  fun insert_call (call_map : CallMap, recd : CallRec) : CallMap =
    let
      val callee = #callee recd
    in
      case Binarymap.peek (call_map, callee) of
        SOME recs => Binarymap.insert (call_map, callee, recs @ [recd])
      | NONE => Binarymap.insert (call_map, callee, [recd])
    end

  fun list_records (call_map : CallMap) : CallRec list =
    List.concat (List.map #2 (Binarymap.listItems call_map))

  fun emit_spill (regs : Reg list) : InstrSig list =
    List.concat
      (List.map
        (fn r => [Exch ("EXCH", r, RegStack), UniArith ("ADD1", RegStack)])
        regs)

  fun emit_restore (regs : Reg list) : InstrSig list =
    List.concat
      (List.map
        (fn r => [UniArith ("SUB1", RegStack), Exch ("EXCH", r, RegStack)])
        (List.rev regs))

  fun emit_callsite_flow (recd : CallRec) : InstrSig list =
    emit_spill (#spill_regs recd)
    @ [Lbl (source_label recd)]
    @ [ BranchOff ("BRA", transfer_label recd)
      , Lbl (return_target_label recd)
      , BranchOff ("BRA", callee_end_mm_label recd)
      , Lbl (return_label recd)
      ]
    @ emit_restore (#spill_regs recd)

  fun reg_of_decl (d : L4.decl, alloc : Alloc) : Reg option =
    L4emit_bounds.reg_of_decl (d, alloc)

  fun int_of_const (d : L4.decl) : int option =
    L4emit_bounds.int_of_const d

  fun emit_decl_transfer
    (pairs : (L4.decl * L4.decl) list, src_alloc : Alloc, dst_alloc : Alloc)
    : InstrSig list =
    let
      fun classify_pair
        ((src_decl, dst_decl), (vv_pairs, assertions, const_loads)) =
        (case
          ( reg_of_decl (src_decl, src_alloc)
          , reg_of_decl (dst_decl, dst_alloc)
          , int_of_const src_decl
          , int_of_const dst_decl
          )
         of
           (SOME src_r, SOME dst_r, _, _) =>
             ((src_r, dst_r) :: vv_pairs, assertions, const_loads)
         | (NONE, SOME dst_r, SOME c_src, _) =>
             (vv_pairs, assertions, (dst_r, c_src) :: const_loads)
         | (SOME src_r, NONE, _, SOME c_dst) =>
             (vv_pairs, (src_r, c_dst) :: assertions, const_loads)
         | (NONE, NONE, SOME _, SOME _) =>
             (vv_pairs, assertions, const_loads)
         | _ => raise Fail "emit_decl_transfer: unsupported call arg shape")

      val (vv_pairs, assertions, const_loads) =
        List.foldl classify_pair ([], [], []) pairs

      val assertion_instrs =
        List.concat
          (List.map (fn (r, k) => [ImmArith ("XORI", r, k)]) assertions)

      val swap_instrs =
        L4emit_bounds.resolve_parallel_transfer_swaps (List.rev vv_pairs)

      val load_instrs =
        List.concat
          (List.map (fn (r, k) => [ImmArith ("XORI", r, k)]) (List.rev const_loads))
    in
      assertion_instrs @ swap_instrs @ load_instrs
    end

  fun emit_transfer_in
    (recd : CallRec, callee_in_args : L4.args, callee_ro_args : L4.args,
     callee_alloc : Alloc)
    : InstrSig list =
    let
      val in_pairs = ListPair.zipEq (#in_args recd, callee_in_args)
      val ro_pairs = ListPair.zipEq (#ro_args recd, callee_ro_args)
      val all_pairs = in_pairs @ ro_pairs
    in
      emit_decl_transfer (all_pairs, #caller_alloc recd, callee_alloc)
    end

  fun emit_transfer_out
    (recd : CallRec, callee_out_args : L4.args, callee_alloc : Alloc)
    : InstrSig list =
    let
      val out_pairs = ListPair.zipEq (callee_out_args, #out_args recd)
    in
      emit_decl_transfer (out_pairs, callee_alloc, #caller_alloc recd)
    end

  fun emit_transfer_ro_restore
    (recd : CallRec, callee_ro_args : L4.args, callee_alloc : Alloc)
    : InstrSig list =
    let
      val ro_pairs = ListPair.zipEq (callee_ro_args, #ro_args recd)
    in
      emit_decl_transfer (ro_pairs, callee_alloc, #caller_alloc recd)
    end
end
