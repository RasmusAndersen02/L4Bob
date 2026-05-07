fun parse_program_from_file (path : string) : L4.program =
  let
    val input_stream = Nonstdio.open_in_bin path
    val lexbuf = Lexing.createLexer (fn buffer => fn requested => Nonstdio.buff_input input_stream buffer 0 requested)
    val program = L4parser.Program L4lexer.Token lexbuf
    val _ = BasicIO.close_in input_stream
  in
    program
  end

fun show_decl_pair (src_decl : L4.decl, trg_decl : L4.decl) : string =
  L4.showDecl src_decl ^ " -> " ^ L4.showDecl trg_decl

fun print_edge_args (blocks : L4.block list) : unit =
  let
    val block_map = L4utils.map_id_to_block blocks
    val cfg = L4cfg.build_cfg blocks
    val edge_args = L4cfg.build_edge_args (block_map, cfg)
    val edge_items = Binarymap.listItems edge_args

    fun print_edge ((source_id, target_id), pairs) =
      let
        val shown_pairs = List.map show_decl_pair pairs
      in
        print ("  Edge " ^ Int.toString source_id ^ " -> " ^ Int.toString target_id ^ "\n");
        List.app (fn s => print ("    " ^ s ^ "\n")) shown_pairs
      end
  in
    List.app print_edge edge_items
  end

fun run_on_program (program : L4.program) : unit =
  List.app
    (fn (function_name, _, blocks, _) =>
      (print ("Function: " ^ function_name ^ "\n");
       print_edge_args blocks;
       print "\n"))
    program

val _ =
  case CommandLine.arguments () of
    [path] => run_on_program (parse_program_from_file path)
  | _ => print "Usage: edge_args_test <path-to-l4-file>\n"
