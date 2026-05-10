structure L4emit_bounds =
struct
  open L4emit_core

  type ID = L4utils.ID
  type TID = L4utils.TID
  type EdgeArgs = L4utils.EdgeArgs
  type EdgeArgsMap = L4utils.EdgeArgsMap
  type Alloc = L4regalloc.Alloc

  val NumRegs = 15
  val Reg0 = 0
  val RegControl = 1
  val RegConst = 2
  val RegInter = 3
  val RegKill = 4
  val RegStack = 5

  fun edge_tag (lbl : string, src_id : ID, dst_id : ID) : string =
    lbl ^ "_e_" ^ Int.toString src_id ^ "_" ^ Int.toString dst_id

  fun edge_pairs_for_src
    (block : L4.block, edge_args_map : EdgeArgsMap, src_id : ID)
    : (string * ID * EdgeArgs) list =
    let
      val exit_labels = L4utils.get_block_labels (block, L4utils.Exits)
      val outgoing =
        List.mapPartial
          (fn ((src, dst), args) =>
            if src = src_id then SOME (dst, args) else NONE)
          (Binarymap.listItems edge_args_map)
    in
      ListPair.mapEq
        (fn (lbl, (dst, args)) => (lbl, dst, args))
        (exit_labels, outgoing)
    end

  fun transfer_pair (alloc : Alloc, src_decl : L4.decl, dst_decl : L4.decl) : InstrSig list =
    case (get_arg (src_decl, alloc), get_arg (dst_decl, alloc)) of
      (RegArg r1, RegArg r2) => xor_swap_regs (r1, r2)
    | (ConstArg c, RegArg r2) => [ImmArith ("XORI", r2, c)]
    | (RegArg r1, ConstArg c2) => [Exch ("EXCH", r1, RegKill)]
    | _ => []

  fun transfer_args (alloc : Alloc, edge_args : EdgeArgs) : InstrSig list =
    List.concat (List.map (fn (src_d, dst_d) => transfer_pair (alloc, src_d, dst_d)) edge_args)

  fun build_edge_transfers
    (block : L4.block, edge_args_map : EdgeArgsMap, src_id : ID, alloc : Alloc)
    : InstrSig list =
    let
      val pairs = edge_pairs_for_src (block, edge_args_map, src_id)
    in
      List.concat
        (List.map
          (fn (lbl, dst_id, edge_args) =>
            let
              val e = edge_tag (lbl, src_id, dst_id)
            in
              [Lbl (e ^ "d")]
              @ transfer_args (alloc, edge_args)
              @ [BranchOff ("BRA", lbl ^ "d"), Lbl (e ^ "s")]
            end)
          pairs)
    end

  fun emit_exit
    (block : L4.block, edge_args_map : EdgeArgsMap, src_id : ID)
    : InstrSig list =
    let
      val pairs = edge_pairs_for_src (block, edge_args_map, src_id)
      fun go ([], acc) = List.rev acc
        | go ((lbl, dst_id, _)::rest, acc) =
            let
              val e = edge_tag (lbl, src_id, dst_id)
            in
              go (rest,
                Lbl (lbl ^ "s")
                :: BranchRegOff ("BGEZ", RegControl, e ^ "d")
                :: UniArith ("ADD1", RegControl)
                :: acc)
            end
    in
      UniArith ("NEG", RegControl) :: go (pairs, [])
    end

  fun emit_entry (block : L4.block) : InstrSig list =
    let
      val lbls = L4utils.get_block_labels (block, L4utils.Entries)
      fun go ([], acc) = List.rev (UniArith ("NEG", RegControl) :: acc)
        | go (lbl::rest, acc) =
            go (rest,
              Lbl (lbl ^ "d")
              :: BranchRegOff ("BGEZ", RegControl, lbl ^ "s")
              :: UniArith ("SUB1", RegControl)
              :: acc)
    in
      go (lbls, [])
    end
end
