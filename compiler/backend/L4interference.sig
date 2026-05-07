signature L4interference =
sig
  type Var = L4utils.Var
  type VarSet = L4utils.VarSet
  type InstrInfo = L4utils.InstrInfo
  type TID = L4utils.TID

  type IGraph = (Var, VarSet) Binarymap.dict
  type Pref = Var * Var

  val interference : (TID, InstrInfo) Binarymap.dict -> IGraph
  val backfill_empty_blocks : IGraph * L4liveness.Liveness -> IGraph
  val build_edge_prefs : L4utils.EdgeArgsMap -> Pref list
  val build_binarith_prefs : L4.block list -> Pref list
  (* val empty_graph : unit -> IGraph *)
  (* val add_undirected_edge : IGraph * Var * Var -> IGraph *)
  (* val build_instr_mapping : (TID, InstrInfo) Binarymap.dict -> IGraph *)
  (* val coalesce_boundaries : (TID, L4cfg.EdgeArgs) Binarymap.dict -> Preference list *)
end
