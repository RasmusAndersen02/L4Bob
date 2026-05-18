structure L4backend =
struct
  type SID = string
  type BlockMap = L4utils.BlockMap
  type CFG = L4utils.CFG
  type EdgeArgsMap = L4utils.EdgeArgsMap
  type Liveness = L4liveness.Liveness
  type IGraph = L4interference.IGraph
  type Alloc = L4regalloc.Alloc

  type BlockMapF = (SID, BlockMap) Binarymap.dict
  type CFGMapF = (SID, CFG) Binarymap.dict
  type EdgeArgsMapF = (SID, EdgeArgsMap) Binarymap.dict
  type LivenessMapF = (SID, Liveness) Binarymap.dict
  type IGraphMapF = (SID, IGraph) Binarymap.dict
  type AllocMapF = (SID, Alloc) Binarymap.dict

  type EmitReqs = 
    { prog: L4.program
    , alloc_map_f: (SID, Alloc) Binarymap.dict
    , edge_args_map_f: (SID, EdgeArgsMap) Binarymap.dict
    , liveness_map_f: (SID, Liveness) Binarymap.dict}


  fun block_list_of_map (block_map : BlockMap) : L4.block list =
    List.map #2 (Intmap.listItems block_map)

  fun build_blockmap_f (prog : L4.program) : BlockMapF =
    List.foldl
      (fn ((f_name, _, block_list, _), accum) =>
        Binarymap.insert (accum, f_name, L4utils.map_id_to_block block_list))
      (L4utils.ini_str_map ())
      prog

  fun build_cfg_f (block_map_f : BlockMapF) : CFGMapF =
    Binarymap.foldl
      (fn (f_name, block_map, accum) =>
        let
          val cfg = L4cfg.build_cfg block_map
        in
          Binarymap.insert (accum, f_name, cfg)
        end)
      (L4utils.ini_str_map ())
      block_map_f

  fun build_edge_args_map_f (block_map_f : BlockMapF, cfg_map_f : CFGMapF) : EdgeArgsMapF =
    Binarymap.foldl
      (fn (f_name, block_map, accum) =>
        let
          val cfg =
            case Binarymap.peek (cfg_map_f, f_name) of
              SOME c => c
            | NONE => raise Fail ("build_edge_args_map_f: missing cfg for " ^ f_name)
          val edge_args = L4cfg.build_edge_args (block_map, cfg)
        in
          Binarymap.insert (accum, f_name, edge_args)
        end)
      (L4utils.ini_str_map ())
      block_map_f

  fun build_liveness_map_f
    (block_map_f : BlockMapF, cfg_map_f : CFGMapF, eam_f : EdgeArgsMapF)
    : LivenessMapF =
    Binarymap.foldl
      (fn (f_name, block_map, accum) =>
        let
          val cfg =
            case Binarymap.peek (cfg_map_f, f_name) of
              SOME c => c
            | NONE => raise Fail ("build_liveness_map_f: missing cfg for " ^ f_name)
          val eam =
            case Binarymap.peek (eam_f, f_name) of
              SOME e => e
            | NONE => raise Fail ("build_liveness_map_f: missing edge args for " ^ f_name)
          val liveness = L4liveness.analyze (block_map, cfg, eam)
        in
          Binarymap.insert (accum, f_name, liveness)
        end)
      (L4utils.ini_str_map ())
      block_map_f

  fun build_igraph_map_f (liveness_map_f : LivenessMapF) : IGraphMapF =
    Binarymap.foldl
      (fn (f_name, liveness, accum) =>
        let
          val instr_map = #instr_live liveness
          val graph = L4interference.interference instr_map
          val graph' = L4interference.backfill_empty_blocks (graph, liveness)
        in
          Binarymap.insert (accum, f_name, graph')
        end)
      (L4utils.ini_str_map ())
      liveness_map_f

  fun build_alloc_map_f 
    (block_map_f : BlockMapF, edge_args_map_f : EdgeArgsMapF, igraph_map_f : IGraphMapF, num_regs : int)
    : AllocMapF =
    Binarymap.foldl
      (fn (f_name, igraph, accum) =>
        let
          val edge_args =
            case Binarymap.peek (edge_args_map_f, f_name) of
              SOME e => e
            | NONE => raise Fail ("build_alloc_map_f: missing edge args for " ^ f_name)
          val block_map =
            case Binarymap.peek (block_map_f, f_name) of
              SOME b => b
            | NONE => raise Fail ("build_alloc_map_f: missing block map for " ^ f_name)
          val alloc = L4regalloc.graph_coloring (igraph, num_regs, edge_args, block_map)
        in
          Binarymap.insert (accum, f_name, alloc)
        end)
      (L4utils.ini_str_map ())
      igraph_map_f

  fun build_emit_rq (prog: L4.program) : EmitReqs =
    let
      val block_map_f = build_blockmap_f (prog) 
      val cfg_map_f = build_cfg_f (block_map_f)
      val edge_args_map_f = build_edge_args_map_f (block_map_f, cfg_map_f)
      val liveness_map_f = build_liveness_map_f (block_map_f, cfg_map_f, edge_args_map_f)
      val igraph_map_f = build_igraph_map_f (liveness_map_f)
      val alloc_map_f = build_alloc_map_f (block_map_f, edge_args_map_f,
      igraph_map_f, 12)
    in 
      { prog = prog
      , alloc_map_f = alloc_map_f 
      , edge_args_map_f = edge_args_map_f  
      , liveness_map_f = liveness_map_f
      }
  end
end
