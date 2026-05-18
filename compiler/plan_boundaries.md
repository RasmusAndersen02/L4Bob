Assume that control variables may lie in arbitrary registers.
L4emit_bounds.sml must contain the main function *fun emit_boundaries* which returns a tuple of 3 InstrSig list: one for exit, transfer and entry).

*emit_boundaries* calls auxillary functions: *emit_exit* and *emit_entry* and *emit_transfer*

*emit_transfer (block : L4.block, edge_args_map : EdgeArgsMap, alloc : Alloc, src_id : ID)*:
1. fetch entry labels 
2. fetch the blocks entry pos: type entry = string list * args * pos
3. find every edge_arg in edge_args_map, keyed by (_,2.).
4. for every edge-args tuple (exit args, entry args) solve the issue described below

Problem
You have two equal-length lists of variables, src (exit) and dst (entry). You must transfer the value currently in src[i] into dst[i] for all i, simultaneously (i.e. as a parallel move). Registers may overlap between the two lists e.g. a(1), b(2), c(3) and d(3), e(1) f(2).

Maintain two tables throughout:
loc: value → register — where is this value currently stored?
pos: register → value — which value is currently in this register? (the inverse of loc)

Initialize by pairing each value with its source register:
    loc[i] = src[i]
    pos[src[i]] = i

Also maintain target: value → register, built from the dst list:
    target[i] = dst[i]
Values here are just indices 0..n-1 — they are abstract labels for "the value that started in src[i]".

Algorithm
for each value v in 0..n-1:
    if loc[v] == target[v]: continue   # already in place, skip

    r_have = loc[v]        # where v currently is
    r_want = target[v]     # where v needs to go

    SWAP(r_have, r_want)

    # find who was displaced from r_want
    v2 = pos[r_want]

    # update loc and pos to reflect the swap
    loc[v]  = r_want
    loc[v2] = r_have
    pos[r_want] = v
    pos[r_have] = v2
After the swap, v is in its target register and marked done. v2 has been moved to r_have and will be handled when the outer loop reaches it (or may already be satisfied if r_have happened to be its target).

5. Once that code is in place, it is preceeded by
    _l0_transfer_
    BRA l0_source
    ... transfer logic ...
    _l0_mm_
    BRA l0_target
where l0 refers to the exit label i.e. the \_ in they EdgeArgsMap key (\_, 2.)
This is done for every edge-args that was keyd by (_,2.)

*emit_entry (block : L4.block, edge_args_map : EdgeArgsMap, alloc : Alloc, src_id : ID)*:
1. fetch entry labels 
2. fetch the entry control variable, and its allocated register from alloc.
3. build the following sequence:
_ln_
BGEZ C, ln_mm
SUB1 C    
_ln-1_
BGEZ C, ln-1_mm
SUB1 C
...
_l1_
BGEZ C, l1_mm
SUB1 C
_l0_
BGEZ C, l0_mm
NEG C

where C denotes the register of the control-variable, ln ... l0 denotes the entry variables in reverse order (ln: rightmost to l0: leftmost). 
*emit_exit (block : L4.block, alloc : Alloc, src_id : ID)*:
1. fetch exit labels 
2. fetch the exit control variable, and its allocated register from alloc.
3. build the following sequence:
`
NEG C 
_l0_source_
BGEZ C, l0_transfer
ADD1 C
_l1_source_
BGEZ C, l1_transfer
ADD1 C
...
_ln_source_
BGEZ C, ln_transfer
ADD1 C
`
where C denotes the control variables register and l0(first label) ... ln(last label) : li denotes the i'th exit-label from 0 to n


constants on edge args:
- if a constant is passed at a predecessor exit arg, it's positionally matched entry arg is simply XORI'ed the constants value. Thus, the variable and register are not included in the series of swaps but simply loaded afterwards.
- If a variable is passed at exit, and a constant is defined at entry its an assertion. I.e. that said variable must equal that constant. We XORI the exit variables register with the constant value defined at the entry.
- if both are constants dont emit anything.

For single-way entries we dont do anything as the control variables allocated register is already 0. If it is multi-way we emit the entry/exit BGEZ ladders as described.




