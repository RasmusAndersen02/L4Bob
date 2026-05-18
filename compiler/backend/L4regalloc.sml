structure L4regalloc :> L4regalloc =
struct
  type Var = L4utils.Var
  type VarSet = L4utils.VarSet
  type BlockMap = L4utils.BlockMap
  type EdgeArgs = L4utils.EdgeArgs
  type EdgeArgsMap = L4utils.EdgeArgsMap

  type IGraph = L4interference.IGraph
  type Pref = L4interference.Pref

  type Reg = int
  type Node = (Var * VarSet)
  type Stack = (Var * VarSet) list

  type Alloc = (Var, Reg) Binarymap.dict

  
  fun get_qual_node
    (i_graph: IGraph, n: int)
    : Node =
    let 
      val i_list = Binarymap.listItems (i_graph)
      val ltn = List.find 
        (fn (_, interf) => Binaryset.numItems(interf) < n)
        i_list
    in
      case ltn of 
        SOME less_than => less_than
      | NONE => hd i_list
  end

  fun update_igraph
    (i_graph: IGraph, node: Node)
    : IGraph =
    let
      val (var, interf) = node
      val interf_list = Binaryset.listItems (interf)
      val (new_i_graph,_) = Binarymap.remove (i_graph, var)
      fun rem_var_refs ([], graph) = graph 
        | rem_var_refs (edge::interf_list, graph)
        : IGraph =
        let
          val curr_interfs = Binarymap.find (graph, edge)
          val rem_ref = Binarymap.insert (graph, edge, Binaryset.delete (curr_interfs, var))
        in
          rem_var_refs (interf_list, rem_ref)
      end
    in
      rem_var_refs (interf_list, new_i_graph)
  end

  fun build_stack (i_graph: IGraph, n: int, init_stack: Stack) : Stack =
    if Binarymap.numItems (i_graph) <= 0 then
      init_stack
    else
      let
        val node = get_qual_node (i_graph, n) 
        val updated_graph = update_igraph (i_graph, node)
      in
        build_stack (updated_graph, n, node::init_stack) 
      end
  (* 0: zero-register, 1: controlvar, 2: stack-pointer 3: stack-pointer (dumped vars) *)
  fun graph_coloring 
    (i_graph: IGraph, n: int, edge_map: EdgeArgsMap, block_map: BlockMap)
    : Alloc =
    let 
      val simp_stack = build_stack (i_graph, n, [])
      val edge_prefs = L4interference.build_edge_prefs(edge_map)
      val block_list = List.map #2 (Intmap.listItems block_map)
      val binarith_prefs = L4interference.build_binarith_prefs(block_list)
      val all_colors = Intset.addList (Intset.empty, List.tabulate(n, fn i => i+1))
      
      fun pop_stack ([], sym_table) = sym_table
        | pop_stack (node::stack: Stack, sym_table: Alloc)
          : Alloc =
        let
          val (nd, neighbor_set) = node 
          val inelig_colors = Binaryset.foldl
              (fn (neighbor, accum) => 
                case Binarymap.peek (sym_table, neighbor) of
                  SOME nb_reg => Intset.add(accum, nb_reg)
                | NONE => accum)
              Intset.empty
              neighbor_set

          fun prefs_to_colors (prefs: Pref list) : Intset.intset =
            List.foldl
              (fn ((_, pref), accum) =>
                case Binarymap.peek (sym_table, pref) of
                  SOME pref_reg => Intset.add(accum, pref_reg)
                | NONE => accum)
              Intset.empty
              prefs

          val pref_colors = prefs_to_colors (List.filter
            (fn (fst, _) => fst = nd)
            (edge_prefs @ binarith_prefs))

          val pref_allowed = Intset.intersection (pref_colors, all_colors)
          val prio_colors = Intset.difference (pref_allowed, inelig_colors)
          val elig_colors = Intset.difference (all_colors, inelig_colors)

          val color = 
            if not (Intset.isEmpty prio_colors) then
              hd (Intset.listItems prio_colors)
            else if not (Intset.isEmpty elig_colors) then
              hd (Intset.listItems elig_colors)
            else
              0          

          val new_sym_table = Binarymap.insert (sym_table, nd, color)
        in
          pop_stack (stack: Stack, new_sym_table)
      end
    in
      pop_stack (simp_stack, (L4utils.ini_str_map()))
  end



     

end
