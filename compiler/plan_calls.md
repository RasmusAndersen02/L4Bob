
# Framework
## Main func
Once emit.sml encounters an instruction of type L4.Call it does the following:
- From the instruction, fetches in-registers, ro-registers, out-registers as L4.decl lists, and the callee function name. 
- From the propagated upstream labels, records the callers function name (func.[caller_name]) and instruction pos as "func.[fname]\_pos.[pos line num]" (dont include column). 
- Produces record {caller_name: "func.[caller_name]\_pos[pos line num]", in-regs, ro-regs, out-regs}
- Peeks a binarymap with the callee function name as key. If existing entry then add this record to the existing list. If empty then create the record as singleton list
- Finds all live variables and their registers from Liveness and spills all those that are not included in in-regs and ro-regs to the stack.
- Emits the "EXCH regx RegStack and ADD1 RegStack" required.
- Emits only
    \_func.[caller_name]\_pos.[pos line num]\_source\_
    BRA func.[caller_name]\_pos.[pos line num]\_transfer.in
    \_func.[caller_name]\_pos.[pos line num + 1]\_return\_
    ... remaining block instructions ...

- If another L4.Call occurs the same is done and that record is also added to the binarymap's list
- Once the main function has been traversed and an InstrSig list produced, it must also return that datastructure.
## Callee func
- Takes the datastructure as input. For each entry in the list that is in the binarymap keyed by the callee func name it does the following:
- Emits
    \_func.[caller_name]\_pos.[pos line num]\_transfer.in\_ (from record)
    BRA func.[caller_name]\_pos.[pos line num]\_source (from record)
- Emits the swap sequence via the in-regs, ro-regs and its own Begin entry regs and function RO regs.
    ... generic emission ...

- Then once the End block is reached it emits
- With the out-regs from the record, it gets the exit arguments of the End block and emits
    ... Swap sequence ...
    BRA func.[caller_name]\_pos.[pos line num + 1]\_return (from record)



