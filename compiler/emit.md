


# Function
A function consists of multiple blocks. Variables defined as read-only in the function def is locally scoped to the function. A function may in one of its block call other functions. These should be treated as unconditional jumps. All registers that are not transferred through in/ro arguments should be spilled to the stack.

# Block
Each block has an entry, instruction list, and exit. There can be multiple entries. This can presummably be resolved by consecutive BobISA labels (given they are not counted hence will refer to the same instruction). It demands that registers from the exit argument of its predecessor blocks are correctly mapped to the registers that the entry-arguments are set to.

# Instructions
Instructions come in 3 flavors: Primives, function calls and reverse function calls.
## Primitives
Primitives can be mapped to its corresponding BobISA instruction (for atomic translations). Registers should already be aligned from the entry, however they may require to be swapped if an instruction does not have same in/out register.
## Call
A function call requires spilling all unneeded registers (i.e. not in in/ro). When said function terminates at the *End* exit, the exit arguments must be swapped into the register specified from the callers out argument. The remaining are swapped with the previously spilled register-values to restore the previous state.
## Uncall
Similar to call, but instead it is the *Begin* entry args that are swapped so to be aligned with the *Uncall*'s out arguments (maybe in, since reverse).

# Control Flow
Control flow occurs at *Call/Uncall* and block *entry/exit* pairs. The former is unconditional, the later can be both.
## Block Control Flow
control-flow is based on how many potential predecessors and successors a block has. It can have multiple or one, which have different requirements to uphold reversibility
### Entry
Considerations for post-jump to ensure reversibility.
#### One
*One* is the easiest. we know which block we came from, hence we can swap the registers if there's a mismatch in edge argument regalloc. There is also only a single BobISA label at the entry, and a single matched Branch-instruction to reset the br-register. I believe reversibility is upheld without additional bookkeeping.
#### Multiple
If there are multiple blocks that point to the same successor we need to know from which we came from. This is encoded in the control-variable, which transferres over the edge. This also entails consecutive labels (or maybe label -> reset br-reg -> skip br resets of other entries: Nvm, this is stupid). With consecutive labels, resetting the br is conditional on predecessor as encoded in the control-variable. 

Maybe using consecutive BGEZ/BLZ. I propose something like:
_lbl2d_ 
BGEZ reg_c, lbl2s 
SUB1 reg_c 
_lbl1d_ 
BGEZ reg_c, lbl1s 
SUB1 reg_c 
_lbl0d_ 
BGEZ reg_c, lbl0s 
NEG reg_c 

This to me accomplishes the disambigioution task under the assumption that reg_c = 0, regardless the original value of c is restored due to NEG reg_c and the consecutive SUB1. If you came from lbl2, that entails you were the 3rd entry label hence the control-variable was 2 (0,1,2). 








