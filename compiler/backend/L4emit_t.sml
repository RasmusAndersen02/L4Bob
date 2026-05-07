structure L4emit_t =
struct
  type ID = L4utils.ID
  type Label = L4utils.Label
  type Var = L4utils.Var
  type Reg = L4regalloc.Reg
  type Alloc = L4regalloc.Alloc
  type EdgeArgs = L4utils.EdgeArgs
  type EdgeArgsMap = L4utils.EdgeArgsMap
  type BlockMap = L4utils.BlockMap

  val reg_c : Reg = 15

  datatype InstrSig =
      BinArith of string * Reg * Reg
    | UniArith of string * Reg
    | ImmArith of string * Reg * int
    | BranchRegOff of string * Reg * string
    | BranchOff of string * string
    | Exch of string * Reg * Reg
    | Move of Reg * Reg
    | Lbl of string

  fun instr_emit (BinArith (keyword, regd, regs)) : string =
      keyword ^ " reg" ^ Int.toString regd ^ ", reg" ^ Int.toString regs
    | instr_emit (UniArith (keyword, regd)) =
      keyword ^ " reg" ^ Int.toString regd
    | instr_emit (ImmArith (keyword, regd, imm)) =
      keyword ^ " reg" ^ Int.toString regd ^ ", " ^ Int.toString imm
    | instr_emit (BranchRegOff (keyword, regd, ref_lbl)) =
      keyword ^ " reg" ^ Int.toString regd ^ ", " ^ ref_lbl
    | instr_emit (BranchOff (keyword, ref_lbl)) =
      keyword ^ " " ^ ref_lbl
    | instr_emit (Exch (keyword, regd, rega)) =
      keyword ^ " reg" ^ Int.toString regd ^ ", reg" ^ Int.toString rega
    | instr_emit (Move (regd, regs)) =
      "MOVE reg" ^ Int.toString regd ^ ", reg" ^ Int.toString regs
    | instr_emit (Lbl lbl) = lbl ^ ":"

  fun reg_of_var (alloc : Alloc, var : Var) : Reg option =
    Binarymap.peek (alloc, var)

  fun reg_of_decl (alloc : Alloc, decl : L4.decl) : Reg option =
    case L4utils.from_decl_to_var decl of
      SOME var => reg_of_var (alloc, var)
    | NONE => NONE

  fun int_of_decl (L4.ConstD (num_s, _)) : int option = Int.fromString num_s
    | int_of_decl (L4.VarD _) = NONE

  fun enumerate (xs : 'a list) : (int * 'a) list =
    let
      fun go ([], _, accum) = List.rev accum
        | go (x::rest, i, accum) = go (rest, i + 1, (i, x)::accum)
    in
      go (xs, 0, [])
    end

  fun index_of_label (target : Label, labels : Label list) : int option =
    let
      fun go ([], _) = NONE
        | go (lbl::rest, i) =
          if lbl = target then SOME i
          else go (rest, i + 1)
    in
      go (labels, 0)
    end

  fun repeat_add1 (0 : int) : InstrSig list = []
    | repeat_add1 n = UniArith ("ADD1", reg_c) :: repeat_add1 (n - 1)

  fun edge_label (src_id : ID, dst_id : ID, edge_ix : int) : string =
    "E_" ^ Int.toString src_id ^ "_" ^ Int.toString dst_id ^ "_" ^ Int.toString edge_ix

  fun emit_align_pair (alloc : Alloc, src_decl : L4.decl, dst_decl : L4.decl) : InstrSig list =
    case (reg_of_decl (alloc, src_decl), reg_of_decl (alloc, dst_decl), int_of_decl src_decl) of
      (SOME src_r, SOME dst_r, _) =>
        if src_r = dst_r then []
        else [Move (dst_r, src_r)]
    | (NONE, SOME dst_r, SOME imm) => [ImmArith ("XORI", dst_r, imm)]
    | _ => []

  fun emit_align_args (alloc : Alloc, edge_args : EdgeArgs) : InstrSig list =
    List.concat (List.map (fn (src_d, dst_d) => emit_align_pair (alloc, src_d, dst_d)) edge_args)

  (* Contract: reg_c must be 0 on entry to this sequence. *)
  fun emit_entry_disambiguation (block : L4.block) : InstrSig list =
    let
      val labels = L4utils.get_block_labels (block, L4utils.Entries)
      fun go ([], accum) = List.rev (UniArith ("NEG", reg_c) :: accum)
        | go (lbl::rest, accum) =
          go (rest,
            UniArith ("SUB1", reg_c)
            :: BranchRegOff ("BGEZ", reg_c, lbl ^ "s")
            :: Lbl (lbl ^ "d")
            :: accum)
    in
      go (labels, [])
    end

  fun build_exit_targets
    (source_id : ID, block : L4.block, entry_map : (Label, ID) Binarymap.dict)
    : (int * Label * ID) list =
    let
      val exit_labels = L4utils.get_block_labels (block, L4utils.Exits)
      val indexed = enumerate exit_labels
    in
      List.mapPartial
        (fn (edge_ix, lbl) =>
          case Binarymap.peek (entry_map, lbl) of
            SOME dst_id => SOME (edge_ix, lbl, dst_id)
          | NONE => NONE)
        indexed
    end

  fun emit_exit_via_middleman
    (source_id : ID, block : L4.block, entry_map : (Label, ID) Binarymap.dict)
    : InstrSig list =
    let
      val targets = build_exit_targets (source_id, block, entry_map)
      fun go ([], accum) = List.rev accum
        | go ((edge_ix, _, dst_id)::rest, accum) =
          go (rest,
            UniArith ("ADD1", reg_c)
            :: BranchRegOff ("BGEZ", reg_c, edge_label (source_id, dst_id, edge_ix) ^ "d")
            :: accum)
    in
      UniArith ("NEG", reg_c) :: go (targets, [])
    end

  fun emit_edge_middleman
    (source_id : ID, edge_ix : int, target_label : Label, target_id : ID, block_map : BlockMap, edge_args_map : EdgeArgsMap, alloc : Alloc)
    : InstrSig list =
    let
      val edge_name = edge_label (source_id, target_id, edge_ix)
      val target_block = Intmap.retrieve (block_map, target_id)
      val target_entry_labels = L4utils.get_block_labels (target_block, L4utils.Entries)
      val target_entry_index =
        case index_of_label (target_label, target_entry_labels) of
          SOME i => i
        | NONE => 0

      val edge_args =
        case Binarymap.peek (edge_args_map, (source_id, target_id)) of
          SOME args => args
        | NONE => []
    in
      [Lbl (edge_name ^ "d")]
      @ repeat_add1 target_entry_index
      @ emit_align_args (alloc, edge_args)
      @ [BranchOff ("BRA", target_label ^ "d"), Lbl (edge_name ^ "s")]
    end

  fun emit_middleman_edges_for_block
    (source_id : ID,
     block : L4.block,
     block_map : BlockMap,
     entry_map : (Label, ID) Binarymap.dict,
     edge_args_map : EdgeArgsMap,
     alloc : Alloc)
    : InstrSig list =
    let
      val targets = build_exit_targets (source_id, block, entry_map)
    in
      List.concat
        (List.map
          (fn (edge_ix, target_label, target_id) =>
            emit_edge_middleman
              (source_id, edge_ix, target_label, target_id, block_map, edge_args_map, alloc))
          targets)
    end

  (* Prototype-only: emits only the control skeleton + middleman edges. *)
  fun emit_function_skeleton
    (blocks : L4.block list, alloc : Alloc)
    : string list =
    let
      val block_map = L4utils.map_id_to_block blocks
      val entry_map = L4utils.map_label_to_id (block_map, L4utils.Entries)
      val cfg = L4cfg.build_cfg blocks
      val edge_args_map = L4cfg.build_edge_args (block_map, cfg)

      val block_items = Intmap.listItems block_map

      fun emit_block_and_edges (block_id, block) =
        emit_entry_disambiguation block
        @ emit_exit_via_middleman (block_id, block, entry_map)
        @ emit_middleman_edges_for_block
            (block_id, block, block_map, entry_map, edge_args_map, alloc)

      val asm = List.concat (List.map emit_block_and_edges block_items)
    in
      List.map instr_emit asm
    end
end
