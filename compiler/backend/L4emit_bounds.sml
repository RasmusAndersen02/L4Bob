structure L4emit_bounds :> L4emit_bounds =
struct

(*Contract: reg_c has to be 0 on entry*)
  fun emit_entry (block : L4.block) : InstrSig list =
    let
      val lbls = L4utils.get_block_labels (block, Entries)
      fun go ([], accum) = List.rev (UniArith ("NEG", reg_c) :: accum)
        | go (lbl::rest, accum) =
            go (rest,
                UniArith ("SUB1", reg_c)
                :: BranchRegOff ("BGEZ", reg_c, lbl ^ "s")
                :: Lbl (lbl ^ "d")
                :: acc)
    in
      go (lbls, [])
    end

  fun emit_exit (block : L4.block) : InstrSig list =
    let
      val lbls = L4utils.get_block_labels (block, Exits)
      fun go ([], acc) = List.rev acc
        | go (lbl::rest, acc) =
            go (rest,
                UniArith ("ADD1", reg_c)
                :: BranchRegOff ("BGEZ", reg_c, lbl ^ "d")
                :: Lbl (lbl ^ "s")
                :: acc)
    in
      UniArith ("NEG", reg_c) :: go (lbls, [])
    end

end
