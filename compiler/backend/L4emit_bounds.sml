structure L4emit_bounds =
struct
  open L4emit_core

  type ID = L4utils.ID
  type EdgeArgs = L4utils.EdgeArgs
  type EdgeArgsMap = L4utils.EdgeArgsMap
  type BlockMap = L4utils.BlockMap
  type Alloc = L4regalloc.Alloc

  fun int_of_const (L4.ConstD (n, _)) =
        (case Int.fromString n of
           SOME k => SOME k
         | NONE => raise Fail ("emit_bounds: bad constant " ^ n))
    | int_of_const _ = NONE

  fun reg_of_decl (d : L4.decl, alloc : Alloc) : Reg option =
    case get_arg (d, alloc) of
      RegArg r => SOME r
    | ConstArg _ => NONE

  fun incoming_edges_for
    (edge_args_map : EdgeArgsMap, dst_id : ID)
    : (ID * EdgeArgs) list =
    List.rev
      (Binarymap.foldl
         (fn ((src_id, trg_id), edge_args, acc) =>
           if trg_id = dst_id then (src_id, edge_args) :: acc else acc)
         []
         edge_args_map)

  fun block_exit_labels_of_id (block_map : BlockMap, id : ID) : string list =
    let
      val (_, _, (_, exit_labels, _)) = Intmap.retrieve (block_map, id)
    in
      exit_labels
    end

  fun block_entry_stem_of_id (block_map : BlockMap, id : ID) : string =
    let
      val ((entry_labels, _, _), _, _) = Intmap.retrieve (block_map, id)
    in
      case entry_labels of
        l :: _ => l
      | [] => raise Fail "emit_bounds: source block has no entry labels"
    end

  fun arm_source_label (src_stem_named : string, arm_raw : string) : string =
    src_stem_named ^ "_" ^ arm_raw ^ ".source"

  fun enumerate (xs : 'a list) : (int * 'a) list =
    let
      fun go (_, []) = []
        | go (i, y :: ys) = (i, y) :: go (i + 1, ys)
    in
      go (0, xs)
    end

  fun remove_if_present (m : (int, int) Binarymap.dict, k : int)
    : (int, int) Binarymap.dict =
    case Binarymap.peek (m, k) of
      SOME _ => #1 (Binarymap.remove (m, k))
    | NONE => m

  fun resolve_parallel_transfer_swaps
    (pairs : (Reg * Reg) list)
    : InstrSig list =
    let
      val indexed = enumerate pairs
      val loc0 =
        List.foldl
          (fn ((v, (src_r, _)), m) => Intmap.insert (m, v, src_r))
          (Intmap.empty ())
          indexed
      val target =
        List.foldl
          (fn ((v, (_, dst_r)), m) => Intmap.insert (m, v, dst_r))
          (Intmap.empty ())
          indexed
      val pos0 =
        List.foldl
          (fn ((v, (src_r, _)), m) => Binarymap.insert (m, src_r, v))
          (Binarymap.mkDict Int.compare)
          indexed

      fun loop ([], loc, pos, acc) = (loc, pos, List.rev acc)
        | loop (v :: vs, loc, pos, acc) =
            let
              val r_have = Intmap.retrieve (loc, v)
              val r_want = Intmap.retrieve (target, v)
            in
              if r_have = r_want then
                loop (vs, loc, pos, acc)
              else
                let
                  val swap_instrs = xor_swap_regs (r_have, r_want)
                  val loc_v = Intmap.insert (loc, v, r_want)
                  val pos' = Binarymap.insert (remove_if_present (pos, r_have), r_want, v)
                in
                  case Binarymap.peek (pos, r_want) of
                    SOME v2 =>
                      let
                        val loc_v2 = Intmap.insert (loc_v, v2, r_have)
                        val pos'' = Binarymap.insert (pos', r_have, v2)
                      in
                        loop (vs, loc_v2, pos'', List.revAppend (swap_instrs, acc))
                      end
                  | NONE =>
                      loop (vs, loc_v, pos', List.revAppend (swap_instrs, acc))
                end
            end

      val values = List.map #1 indexed
      val (_, _, instrs) = loop (values, loc0, pos0, [])
    in
      instrs
    end

  fun emit_transfer
    (block : L4.block, block_map : BlockMap, edge_args_map : EdgeArgsMap, alloc : Alloc, dst_id : ID,
     name_of : string -> string)
    : InstrSig list =
    let
      val ((entry_labels, _, _), _, _) = block
      val incoming = incoming_edges_for (edge_args_map, dst_id)

      fun classify_edge_pair
        (arg_idx : int, (src_decl, dst_decl), (vv, asserts, loads)) =
        if arg_idx = 0 then
          (* Control argument handling:
           * - target 0:0 (single-entry): no-op
           * - target variable (multi-entry): reconstructed by entry ladder, no-op
           *)
          (vv, asserts, loads)
        else
          (case (reg_of_decl (src_decl, alloc), reg_of_decl (dst_decl, alloc), int_of_const src_decl, int_of_const dst_decl) of
             (SOME src_r, SOME dst_r, _, _) => ((src_r, dst_r) :: vv, asserts, loads)
           | (NONE, SOME dst_r, SOME c_src, _) => (vv, asserts, (dst_r, c_src) :: loads)
           | (SOME src_r, NONE, _, SOME c_dst) => (vv, (src_r, c_dst) :: asserts, loads)
           | (NONE, NONE, SOME _, SOME _) => (vv, asserts, loads)
           | _ => raise Fail "emit_transfer: unsupported edge arg shape")

      fun emit_one_edge
        ((entry_label, (src_id, edge_args)) : string * (ID * EdgeArgs))
        : InstrSig list =
        let
          val stem = name_of entry_label
          val src_exit_labels = block_exit_labels_of_id (block_map, src_id)
          val src_stem_named = name_of (block_entry_stem_of_id (block_map, src_id))
          val src_source_lbl =
            if List.length src_exit_labels > 1
            then arm_source_label (src_stem_named, entry_label)
            else src_stem_named ^ ".source"
          val edge_args_i = enumerate edge_args
          val (vv_pairs, assertions, const_loads) =
            List.foldl
              (fn ((i, pair), acc) => classify_edge_pair (i, pair, acc))
              ([], [], [])
              edge_args_i

          val assertion_instrs =
            List.concat (List.map (fn (r, k) => [ImmArith ("XORI", r, k)]) assertions)
          val swap_instrs = resolve_parallel_transfer_swaps (List.rev vv_pairs)
          val load_instrs =
            List.concat (List.map (fn (r, k) => [ImmArith ("XORI", r, k)]) (List.rev const_loads))
        in
          [ Lbl (stem ^ ".transfer")
          , BranchOff ("BRA", src_source_lbl)
          ]
          @ assertion_instrs
          @ swap_instrs
          @ load_instrs
          @ [ Lbl (stem ^ ".mm")
            , BranchOff ("BRA", stem ^ ".target")
            ]
        end
      fun edge_matches_label (lbl : string, (src_id, _) : ID * EdgeArgs) : bool =
        List.exists (fn x => x = lbl) (block_exit_labels_of_id (block_map, src_id))

      fun pick_edge_for_label (lbl : string) : (ID * EdgeArgs) option =
        List.find (fn e => edge_matches_label (lbl, e)) incoming

      val labeled_incoming =
        List.mapPartial
          (fn lbl =>
            case pick_edge_for_label lbl of
              SOME edge => SOME (lbl, edge)
            | NONE => NONE)
          entry_labels
    in
      List.concat (List.map emit_one_edge labeled_incoming)
    end

  fun emit_entry
    (block : L4.block, _ : BlockMap, edge_args_map : EdgeArgsMap, alloc : Alloc, block_id : ID,
     name_of : string -> string)
    : InstrSig list =
    let
      val ((entry_labels, entry_args, _), _, _) = block
      val rev_labels = List.rev entry_labels
      val ctrl_decl = case entry_args of [] => NONE | d :: _ => SOME d
      val incoming = incoming_edges_for (edge_args_map, block_id)
    in
      case (ctrl_decl, List.length entry_labels > 1) of
        (SOME _, false) =>
          (case entry_labels of
             [l0] =>
                let
                  val s0 = name_of l0
                in
                  if List.null incoming then
                    []
                  else
                    [Lbl (s0 ^ ".target"), BranchOff ("BRA", s0 ^ ".mm")]
                end
           | _ => [])
      | (SOME d, true) =>
          (case reg_of_decl (d, alloc) of
             SOME c_reg =>
               let
                 fun emit_ladder [] = []
                     | emit_ladder [l0] =
                         let
                           val s0 = name_of l0
                         in
                         [ Lbl (s0 ^ ".target")
                         , BranchRegOff ("BGEZ", c_reg, s0 ^ ".mm")
                         , UniArith ("NEG", c_reg)
                         ]
                         end
                     | emit_ladder (l :: ls) =
                         let
                           val s = name_of l
                         in
                         [ Lbl (s ^ ".target")
                         , BranchRegOff ("BGEZ", c_reg, s ^ ".mm")
                         , UniArith ("SUB1", c_reg)
                         ] @ emit_ladder ls
                         end
               in
                 emit_ladder rev_labels
               end
           | NONE => [])
      | _ => []
    end

  fun emit_exit
    (block : L4.block, _ : BlockMap, _ : EdgeArgsMap, alloc : Alloc, _ : ID,
     name_of : string -> string)
    : InstrSig list =
    let
      val ((entry_labels, _, _), _, (exit_args, exit_labels, _)) = block
      val src_stem =
        case entry_labels of
          l :: _ => name_of l
        | [] => raise Fail "emit_exit: block has no entry label"
      val ctrl_decl = case exit_args of [] => NONE | d :: _ => SOME d
    in
      case (ctrl_decl, List.length exit_labels > 1) of
        (SOME _, false) =>
          (case exit_labels of
             [l0] =>
               let
                 val t0 = name_of l0
               in
                 [Lbl (src_stem ^ ".source"), BranchOff ("BRA", t0 ^ ".transfer")]
               end
           | _ => [])
      | (SOME d, true) =>
          (case reg_of_decl (d, alloc) of
             SOME c_reg =>
               let
                 fun emit_steps [] = []
                    | emit_steps (l :: ls) =
                        let
                          val arm_source = arm_source_label (src_stem, l)
                          val s = name_of l
                        in
                        [ Lbl arm_source
                        , BranchRegOff ("BGEZ", c_reg, s ^ ".transfer")
                        , UniArith ("ADD1", c_reg)
                        ] @ emit_steps ls
                        end
               in
                 [UniArith ("NEG", c_reg)] @ emit_steps exit_labels
               end
           | NONE => [])
      | _ => []
    end

  fun emit_boundaries
    (block : L4.block, block_map : BlockMap, edge_args_map : EdgeArgsMap, alloc : Alloc, block_id : ID,
     name_of : string -> string)
    : InstrSig list * InstrSig list * InstrSig list =
    let
      val exit_emit = emit_exit (block, block_map, edge_args_map, alloc, block_id, name_of)
      val transfer_emit = emit_transfer (block, block_map, edge_args_map, alloc, block_id, name_of)
      val entry_emit = emit_entry (block, block_map, edge_args_map, alloc, block_id, name_of)
    in
      (exit_emit, transfer_emit, entry_emit)
    end

end
