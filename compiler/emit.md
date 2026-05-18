


# Function
A function consists of multiple blocks. Variables defined as read-only in the function def is locally scoped to the function. A function may in one of its block call other functions. These should be treated as unconditional jumps. All registers that are not transferred through in/ro arguments should be spilled to the stack.

# Block
Each block has an entry, instruction list, and exit. There can be multiple entries. This can presummably be resolved by consecutive BobISA labels (given they are not counted hence will refer to the same instruction). It demands that registers from the exit argument of its predecessor blocks are correctly mapped to the registers that the entry-arguments are set to.

# Instructions
Instructions come in 3 flavors: Primives, function calls and reverse function calls.
## Primitives
Primitives can be mapped to its corresponding BobISA instruction (for atomic translations). Registers should already be aligned from the entry, however they may require to be swapped if an instruction does not have same in/out register.

Primitives can have constants in every argument. this requires use of the Const register. If it is in the out argument it can be assummed to be an assertion (Will ignore for now). If it is in either *in* or *ro* we must update the const reg to reflect the value then use it in the following instruction, and reset after.

### Comparators
comparators is a two-part procedure. First calculate the result of the comparisson. Then XOR said result with the in argument and place in out argument.

If comparator vars are both constant then the expression can be determined at compile time. If either is a reg it cannot and you'd have to emit the BobISA that computes said comparisson.
The result of a comparisson is always written to const-reg, this requires an additional scratch reg:
A snippet like:
```
    | (ConstArg i1, RegArg r2) => 
        [ ImmArith ("XORI", RegConst, i1)
        , BinArith ("SUB", RegConst, r2)
        , Lbl (lbl ^ "s")
        , BranchRegOff ("BGEZ", RegConst, lbl ^ "d")
        , UniArith ("ADD1", RegConst)
        , Lbl (lbl ^ "d")
        , BranchRegOff ("BGEZ", RegConst, lbl ^ "s")
        , BinArith ("ADD", RegConst, r2)
        , ImmArith ("XORI", RegConst, i1)
        , ]
```
has symmetry issues. If the BGEZ (which is the complement of BLZ), is true it means the original proposition (i1< val(r2)) is false, hence we skip the add1 and everything is okeydokey. If it is false then after adding one, the neutralizing BGEZ may actually be true if i1 - val(r2) = -1. Just bs, need another scratch reg.

Luckily, >, <=, >= and = can be derived from < with some extra instructions but on the same < base.

## Call
A function call requires spilling all unneeded registers (i.e. not in in/ro). When said function terminates at the *End* exit, the exit arguments must be swapped into the register specified from the callers out argument. The remaining are swapped with the previously spilled register-values to restore the previous state.

spill non in/ro args to mem, lastly spill offset to the last instr of the called func so its at the top of the stack. Then when the callee is done, it loads the top stack element and swbs (maybe with ADD1, to make it the instr after ther callers function call).


### Generic call procedure

a |> call ff b:u16 |> c
...
ff b1:u16
Begin |> 0:0 a1
...
0:0 c1 |> End

- Spill unused regs,
- Somehow figure out how the callee can return to the caller

- Shitfuck: transfer is hazardous. the register being swapped into calle regs could collide with regs that have yet to be swapped. Hence in regalloc -> need interference between all caller in/ro vars and callee func RO vars / Begin |> vars. Alternatively, said callee vars are hardcoded as regs of its caller counterpart.
- Shitdoublefuck: cant hardcode if two seperate bitches calls the function
- Dependency swap. Build dependency chain considering both in and ro. then swap in a safe manner (if cyclic, use inter-reg)

### In arguments
a[const], a1[const]
- non-sensical -> nothing to spill, ignore a1
a[reg], a1[const]
- non-sensical, pure consumption -> spill reg(a), ignore a1
a[const], a1[reg]
- pure creation -> transfer const-reg to reg(a1)
a[reg], a1[reg]
- pure propagation -> transfer reg(a) to reg(a1)

### RO arguments
b[const], b1[const]
- non-sensical -> nothing to spill, ignore b1
b[reg], b1[const]
- non-sensical+ cant even consume since read-only-> Fail
b[const], b1[reg]
- pure creation -> transfer const-reg to reg(b1)
b[reg], b1[reg]
- pure propagation -> transfer reg(b) to reg(b1)

### Out arguments
c[x], c1[const]
- non-sensical, pointless func -> Fail 
c[const], c1[reg]
- semi-non-sensical, assertion -> Fail / spill reg(c1)
c[reg], c1[reg]
- pure propagation -> transfer __reg(c1)__ to __reg(c)__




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
...
C a0 ... an |> b1 b2 b3

ex dx cx a2 |> C x0 ... xn
...
C=2
NEG C     : C=-2
_a0_
BGEZ C, b1: F
ADD1 C    : C=-1
_a1_
BGEZ C, b2 F
ADD1 C    : C=0
_a2_
BGEZ C, b3 T
ADD1 C    : N/A

_b3_
BGEZ C, a2: T
SUB1 C    : C=-1
_b2_
BGEZ C, cx: F
SUB1 C    : C=-2
_b1_
BGEZ C, dx: F
SUB1 C    : C=-3
_b0_
BGEZ C, ex: F

NEG C     : C=3

This to me accomplishes the disambigioution task under the assumption that reg_c = 0, regardless the original value of c is restored due to NEG reg_c and the consecutive SUB1. If you came from lbl2, that entails you were the 3rd entry label hence the control-variable was 2 (0,1,2). 


## Resetting Regs
I have a big-ass problem. Currently i dont reset the registers after the variable-value it carries is dead

my gut feeling somehow believes that resetting registers isnt even an issue:
Case 1:
- Prim => inline coalescing results in both ro-reg and out-reg(previously in) not needing a reset, as out-reg and ro-reg are yet to be consumed:w

Unless build by constants e.g. 9:u16 |> + 10:u16 |> j1:u16 
The amount of live variables cannot increase as one must be consumed for one to be created. Even with a mismatch in regallocation: post swap, the swapped from reg will be a 0 register post swap. Otherwise you'd have swapped in a live variable 

Any instruction that has a constant as its out-arg and a variable as its in-arg is practically destruction of information. Since it is consumed it can be regarded as dead, but since it is never swapped to another reg it retains the value it had at consumption. Any future allocation to that reg would be disastorous as the 0-assumption would be incorrect. Hence i believe it must be EXCH to memory, as it died but not transferred.






