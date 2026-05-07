fun parse_program_from_file (path : string) : L4.program =
  let
    val input_stream = Nonstdio.open_in_bin path
    val lexbuf = Lexing.createLexer (fn buffer => fn requested => Nonstdio.buff_input input_stream buffer 0 requested)
    val program = L4parser.Program L4lexer.Token lexbuf
    val _ = BasicIO.close_in input_stream
  in
    program
  end

fun show_varset (variables : L4utils.VarSet) : string =
  let
    val names = Binaryset.listItems variables
  in
    "{" ^ String.concatWith ", " names ^ "}"
  end

fun show_stack_node ((v, interfs) : L4regalloc.Node) : string =
  v ^ " : " ^ show_varset interfs

fun print_stack (stack : L4regalloc.Stack) : unit =
  List.app (fn node => print ("  " ^ show_stack_node node ^ "\n")) stack

fun show_alloc_entry ((v, r) : L4utils.Var * L4regalloc.Reg) : string =
  v ^ " -> r" ^ Int.toString r

fun print_alloc (alloc : L4regalloc.Alloc) : unit =
  List.app (fn entry => print ("  " ^ show_alloc_entry entry ^ "\n")) (Binarymap.listItems alloc)

fun run_for_function (num_regs : int, function_name : string, blocks : L4.block list) : unit =
  let
    val block_map = L4utils.map_id_to_block blocks
    val cfg = L4cfg.build_cfg blocks
    val edge_args = L4cfg.build_edge_args (block_map, cfg)
    val liveness = L4liveness.analyze (blocks, cfg, edge_args)
    val graph0 = L4interference.interference (#instr_live liveness)
    val graph = L4interference.backfill_empty_blocks (graph0, liveness)
    val stack = L4regalloc.build_stack (graph, num_regs, [])
    val alloc = L4regalloc.graph_coloring (stack, num_regs, edge_args, blocks)
  in
    print ("Function: " ^ function_name ^ "\n");
    print ("  regs: " ^ Int.toString num_regs ^ "\n");
    print "  simplify stack:\n";
    print_stack stack;
    print "  allocation:\n";
    print_alloc alloc;
    print "\n"
  end

fun run_on_program (num_regs : int, program : L4.program) : unit =
  List.app (fn (function_name, _, blocks, _) => run_for_function (num_regs, function_name, blocks)) program

val _ =
  case CommandLine.arguments () of
    [num_regs_text, path] =>
      (case Int.fromString num_regs_text of
         SOME num_regs => run_on_program (num_regs, parse_program_from_file path)
       | NONE => print "Usage: regalloc_test <num-regs> <path-to-l4-file>\n")
  | _ => print "Usage: regalloc_test <num-regs> <path-to-l4-file>\n"
