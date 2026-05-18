signature L4regalloc =
sig
  type Var = L4utils.Var
  type VarSet = L4utils.VarSet
  type BlockMap = L4utils.BlockMap
  type Reg = int
  type IGraph = L4interference.IGraph
  type Pref = L4interference.Pref
  type EdgeArgsMap = L4utils.EdgeArgsMap

  type Node = Var * VarSet
  type Stack = Node list

  type Alloc = (Var, Reg) Binarymap.dict

  val build_stack : IGraph * int * Stack -> Stack
  val graph_coloring : IGraph * int * EdgeArgsMap * BlockMap -> Alloc
end
