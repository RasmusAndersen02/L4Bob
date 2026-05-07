fun parse_program_from_file (path : string) : L4.program =
  let
    val input_stream = Nonstdio.open_in_bin path
    val lexbuf = Lexing.createLexer (fn buffer => fn requested => Nonstdio.buff_input input_stream buffer 0 requested)
    val program = L4parser.Program L4lexer.Token lexbuf
    val _ = BasicIO.close_in input_stream
  in
    program
  end

fun show_labels (labels : string list) : string =
  "[" ^ String.concatWith ", " labels ^ "]"

fun print_block_map (blocks : L4.block list) : unit =
  let
    val block_map = L4utils.map_id_to_block blocks
    val block_items = Intmap.listItems block_map

    fun print_block (block_id, block) =
      let
        val entry_labels = L4utils.get_block_labels (block, L4utils.Entries)
        val exit_labels = L4utils.get_block_labels (block, L4utils.Exits)
      in
        print ("  Block " ^ Int.toString block_id ^ "\n");
        print ("    entry labels: " ^ show_labels entry_labels ^ "\n");
        print ("    exit labels : " ^ show_labels exit_labels ^ "\n")
      end
  in
    List.app print_block block_items
  end

fun run_on_program (program : L4.program) : unit =
  List.app
    (fn (function_name, _, blocks, _) =>
      (print ("Function: " ^ function_name ^ "\n");
       print_block_map blocks;
       print "\n"))
    program

val _ =
  case CommandLine.arguments () of
    [path] => run_on_program (parse_program_from_file path)
  | _ => print "Usage: block_map_test <path-to-l4-file>\n"
