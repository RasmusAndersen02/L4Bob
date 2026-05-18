structure L4interference :> L4interference =
struct
  type Var = L4utils.Var
  type VarSet = L4utils.VarSet
  type InstrInfo = L4utils.InstrInfo
  type TID = L4utils.TID

  type EdgeArgs = L4utils.EdgeArgs
  type EdgeArgsMap = L4utils.EdgeArgsMap
  type Boundary = L4utils.Boundary

  type IGraph = (Var, VarSet) Binarymap.dict
  type Pref = Var * Var
  type InstrInfo = L4utils.InstrInfo

  fun delete_if_present (set: VarSet, var: Var) =
    if Binaryset.member (set, var) 
      then Binaryset.delete (set, var)
    else set

  fun build_inline_interf 
    (instr_info: InstrInfo)
    : (Var * VarSet) list =
    let 
      val (in_args, ro_args, out_args) = 
        case #instr instr_info of
          L4.Prim (_, in_a, ro_a, out_a, _) => (in_a, ro_a, out_a)
        | L4.Call (_, in_a, ro_a, out_a, _) => (in_a, ro_a, out_a)
        | L4.Uncall (_, in_a, ro_a, out_a, _) => (in_a, ro_a, out_a)

      val in_vars_list = L4utils.from_decllist_to_varlist in_args
      val ro_vars_list = L4utils.from_decllist_to_varlist ro_args
      val out_vars_list = L4utils.from_decllist_to_varlist out_args

      val in_vars_set = L4utils.from_varlist_to_varset (in_vars_list)
      val ro_vars_set = L4utils.from_varlist_to_varset(ro_vars_list)
      val out_vars_set = L4utils.from_varlist_to_varset(out_vars_list)

      val ro_interfs = List.map
        (fn ro_var => (ro_var, Binaryset.union 
          (delete_if_present (ro_vars_set, ro_var),
          Binaryset.union ( in_vars_set , out_vars_set))))
        ro_vars_list
      val in_interfs = List.map
        (fn in_var => (in_var, ro_vars_set))
        in_vars_list
      val out_interfs = List.map
        (fn out_var => (out_var, ro_vars_set))
        out_vars_list
    in in_interfs @ ro_interfs @ out_interfs
  end

  fun build_live_interf
    (instr_info: InstrInfo) 
    : (Var * VarSet) list =
    let
      val defs = #defs (#ud instr_info)
      val def_vars = Binaryset.listItems defs

      val live_out = #live_out (#lv instr_info)
      val out_vars = Binaryset.listItems live_out

      val def_to_outs = List.map
        (fn def => (def, delete_if_present (live_out, def)))
        def_vars
      val out_to_defs = List.map
        (fn out => (out, delete_if_present (defs, out)))
        out_vars
    in
      def_to_outs @ out_to_defs 
  end
  
  fun insert_interf
    (i_graph: IGraph, var: Var, var_interf: VarSet)
    : IGraph =
    case Binarymap.peek (i_graph, var) of
      SOME curr_interf => Binarymap.insert(i_graph, var, Binaryset.union (curr_interf, var_interf))
    | NONE => Binarymap.insert(i_graph, var, var_interf)


  fun interference
    (instr_map : (TID, InstrInfo) Binarymap.dict) 
    : IGraph =
    let
      val init_interf = L4utils.ini_str_map()
    in
      Binarymap.foldl
        (fn (instr_id, instr_info, interf_map) => 
          let
            val interf_list = build_live_interf (instr_info) @ build_inline_interf (instr_info)
          in
            List.foldl 
              (fn ((var, interfs), interf_accum) =>
                insert_interf (interf_accum, var, interfs)
              )
              interf_map
              interf_list
        end)
        init_interf
        instr_map
    end

  fun backfill_empty_blocks
    (i_graph : IGraph, liveness : L4liveness.Liveness)
    : IGraph =
    let
      val boundary_map: Boundary Intmap.intmap = #boundary_by_block liveness
      
      fun build_boundary_interfs 
        (boundary: Boundary)
        : (Var * VarSet) list =
        let
          val entry_vars_ordered = #entry_vars_ordered boundary
          val exit_vars_ordered = #exit_vars_ordered boundary
          val entry_vars = #entry_vars boundary
          val exit_vars = #exit_vars boundary

          val entry_interfs = 
            List.foldl
              (fn (var, accum) =>
                (var, Binaryset.delete(entry_vars, var)) :: accum)
              []
              entry_vars_ordered
          val exit_interfs = 
            List.foldl
              (fn (var, accum) =>
                (var, Binaryset.delete(exit_vars, var)) :: accum)
              []
              exit_vars_ordered
        in
          entry_interfs @ exit_interfs
      end
      
      val boundary_interfs = Intmap.foldl
        (fn (_, boundary, accum) => build_boundary_interfs (boundary) @ accum)
        []
        boundary_map
    in 
      List.foldl
        (fn ((var, interfs), accum) =>
          case Binarymap.peek(accum, var) of
            SOME curr_interfs => 
              Binarymap.insert (accum, var, Binaryset.union (interfs, curr_interfs))
          | NONE => Binarymap.insert (accum, var, interfs)
        )
        i_graph
        boundary_interfs
  end



  fun build_edge_prefs 
    (edge_args_map: EdgeArgsMap)
    : Pref list =
    let 
      val (_, edge_args_list) = ListPair.unzip(Binarymap.listItems edge_args_map)  
      val prefs_list = List.foldl
        (fn ((src, dst), accum) => 
          let
            val src_var = L4utils.from_decl_to_var(src)
            val dst_var = L4utils.from_decl_to_var(dst)
          in
            case (src_var, dst_var) of
              (SOME s_var, SOME d_var) => (d_var, s_var)::(s_var, d_var)::accum
            | _ => accum
        end)
        []
        (List.concat (edge_args_list))
    in
      prefs_list
  end

  fun build_binarith_prefs
    (block_list: L4.block list)
    : Pref list =
    let
      val instr_list = List.foldl
        (fn ((_, instr, _), accum) => instr @ accum )
        []
        block_list

      fun check_instr 
        (instr: L4.instr) 
        : Pref list =
        let
          val (in_args, out_args) = 
            case instr of
              L4.Prim (_, in_a, _, out_a, _) => (in_a, out_a)
            | L4.Call (_, in_a, _, out_a, _) => (in_a, out_a)
            | L4.Uncall (_, in_a, _, out_a, _) => (in_a, out_a)
        in
          if List.length(in_args) = List.length(out_args) then
            List.foldl
              (fn ((in_arg, out_arg), accum) =>
                case (L4utils.from_decl_to_var in_arg, L4utils.from_decl_to_var out_arg) of
                  (SOME in_a, SOME out_a) => (out_a, in_a)::(in_a, out_a)::accum
                | _ => accum)
              []
              (ListPair.zipEq (in_args, out_args))
          else []
      end
    in
      List.foldl 
        (fn (pair, accum) => check_instr(pair) @ accum)
        []
        instr_list
  end

end
