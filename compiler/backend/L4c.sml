structure L4c =
struct
  fun parse_program_from_file (path : string) : L4.program =
    let
      val input_stream = Nonstdio.open_in_bin path
      val lexbuf =
        Lexing.createLexer
          (fn buffer => fn requested => Nonstdio.buff_input input_stream buffer 0 requested)
      val program = L4parser.Program L4lexer.Token lexbuf
      val _ = BasicIO.close_in input_stream
    in
      program
    end

  fun has_basm_suffix (path : string) : bool =
    let
      val n = String.size path
      val suffix = ".basm"
      val m = String.size suffix
    in
      n >= m andalso String.extract (path, n - m, NONE) = suffix
    end

  fun ensure_basm_path (path : string) : string =
    if has_basm_suffix path then path else path ^ ".basm"

  fun default_output_path (input_path : string) : string =
    ensure_basm_path input_path

  fun write_text_file (path : string, text : string) : unit =
    let
      val out = TextIO.openOut path
      val _ = TextIO.output (out, text)
      val _ = TextIO.closeOut out
    in
      ()
    end

  fun main () : unit =
    case CommandLine.arguments () of
      [in_path] =>
        let
          val program = parse_program_from_file in_path
          val out_path = default_output_path in_path
          val basm = L4emit.emit_program (program, [])
          val _ = write_text_file (out_path, basm)
        in
          print ("Wrote " ^ out_path ^ "\n")
        end
    | [in_path, out_path_raw] =>
        let
          val program = parse_program_from_file in_path
          val out_path = ensure_basm_path out_path_raw
          val basm = L4emit.emit_program (program, [])
          val _ = write_text_file (out_path, basm)
        in
          print ("Wrote " ^ out_path ^ "\n")
        end
    | _ =>
        print "Usage: L4c <input.l4> [output.basm]\n"

  val _ = main ()
end
