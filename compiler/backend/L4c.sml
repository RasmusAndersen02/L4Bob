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

  fun validate_program (program : L4.program) : unit =
    let
      val _ =
        (L4check.check program)
        handle L4check.Error (msg, (ln, col)) =>
          raise Fail
            ("L4c check error at " ^ Int.toString ln ^ ":" ^ Int.toString col
             ^ " - " ^ msg)

      val _ =
        (L4type.check program)
        handle L4type.Error (msg, (ln, col)) =>
          (print
            ("Warning: L4c type checker mismatch at "
             ^ Int.toString ln
             ^ ":"
             ^ Int.toString col
             ^ " - "
             ^ msg
             ^ "\n");
           ())
    in
      ()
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

  fun strip_basm_suffix (path : string) : string =
    if has_basm_suffix path then
      let
        val n = String.size path
        val m = String.size ".basm"
      in
        String.extract (path, 0, SOME (n - m))
      end
    else
      path

  fun alloc_report_path (basm_path : string) : string =
    strip_basm_suffix basm_path ^ "_alloc.txt"

  fun find_end_exit_args (blocks : L4.block list) : L4.args =
    case List.find
      (fn (_, _, (_, exit_labels, _)) =>
        List.exists (fn l => l = "End") exit_labels)
      blocks
    of
      SOME (_, _, (exit_args, _, _)) => exit_args
    | NONE => []

  fun decl_reg_note (alloc : L4regalloc.Alloc, decl : L4.decl) : string =
    case decl of
      L4.VarD (v, _) =>
        (case Binarymap.peek (alloc, v) of
           SOME r => "reg" ^ Int.toString r
         | NONE => "<unallocated>")
    | L4.ConstD _ => "const"

  fun enumerate (xs : 'a list) : (int * 'a) list =
    let
      fun go (_, []) = []
        | go (i, y :: ys) = (i, y) :: go (i + 1, ys)
    in
      go (0, xs)
    end

  fun one_function_alloc_report
    (alloc_map_f : (string, L4regalloc.Alloc) Binarymap.dict,
     (f_name, _, blocks, _) : L4.func)
    : string =
    let
      val alloc =
        case Binarymap.peek (alloc_map_f, f_name) of
          SOME a => a
        | NONE => raise Fail ("L4c alloc report: missing alloc for " ^ f_name)

      val alloc_lines =
        List.map
          (fn (v, r) => "  " ^ v ^ " -> reg" ^ Int.toString r ^ "\n")
          (Binarymap.listItems alloc)

      val end_exit_args = find_end_exit_args blocks
      val end_lines =
        List.map
          (fn (i, d) =>
            "  ["
            ^ Int.toString i
            ^ "] "
            ^ L4.showDecl d
            ^ " -> "
            ^ decl_reg_note (alloc, d)
            ^ "\n")
          (enumerate end_exit_args)
    in
      "Function " ^ f_name ^ "\n"
      ^ "Allocation\n"
      ^ (if List.null alloc_lines then "  <empty>\n" else String.concat alloc_lines)
      ^ "EndExitArgs\n"
      ^ (if List.null end_lines then "  <none>\n" else String.concat end_lines)
      ^ "\n"
    end

  fun alloc_report_text (prog : L4.program) : string =
    let
      val reqs = L4backend.build_emit_rq prog
      val alloc_map_f = #alloc_map_f reqs
      val body =
        String.concat
          (List.map (fn f => one_function_alloc_report (alloc_map_f, f)) prog)
    in
      "# Register Allocation Report\n\n" ^ body
    end

  fun main () : unit =
    let
      val argv = CommandLine.arguments ()

      fun parse_int_arg (s : string) : int =
        case Int.fromString s of
          SOME n => n
        | NONE => raise Fail ("L4c: invalid integer argument '" ^ s ^ "'")
    in
      case argv of
        [] =>
          print "Usage: L4c <input.l4> [output.basm] [arg0 arg1 ...]\n"
      | in_path :: rest =>
          let
            val (out_path, arg_strs) =
              case rest of
                [] => (default_output_path in_path, [])
              | x :: xs =>
                  if has_basm_suffix x
                  then (ensure_basm_path x, xs)
                  else (default_output_path in_path, rest)

            val input_args = List.map parse_int_arg arg_strs
            val program = parse_program_from_file in_path
            val _ = validate_program program
            val basm = L4emit.emit_program (program, input_args)
            val report = alloc_report_text program
            val report_path = alloc_report_path out_path
            val _ = write_text_file (out_path, basm)
            val _ = write_text_file (report_path, report)
          in
            print ("Wrote " ^ out_path ^ "\n")
            ; print ("Wrote " ^ report_path ^ "\n")
          end
    end

  val _ = main ()
end
