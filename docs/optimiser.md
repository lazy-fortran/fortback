# Optimiser

Every procedure takes the same way from the [operations](ir.md) to machine code. There is no second path without optimisation.

```text
operations ── values ── edges ── promotion ⇄ simplify, temporaries, branches ── loops ── registers ── machine_code ── A2
```

| File in `src` | Task |
| --- | --- |
| `values.f90` | operations of a stack become numbered values in blocks (SSA form). Small procedures are read in place of their calls. A loop that begins with its test gets the test again at its end |
| `edges.f90` | reached blocks, blocks before each one, dominators, loops, fewer blocks |
| `promotion.f90` | local variables, their components and parameters become values if their address only serves to load and store |
| `simplify.f90` | constants, sums with the number at the end, equal values and loads once, division by constants as multiplication, unused values gone |
| `memory.f90` | which stores a load can see, by address and by `object`. Stores that a later one overwrites are gone |
| `branches.f90` | a jump over a known condition leads directly to its target, a choice between two whole numbers needs no jump |
| `temporaries.f90` | small memory for the length of a statement becomes a local variable |
| `loops.f90` | loops of up to 8 rounds are written out, equal calculations and loads stand in front of the loop, counters have the width of addresses |
| `registers.f90` | time in which each value is alive, one place for the values that a phi joins, registers by use for the time they are needed |
| `machine_code.f90` | instructions of x86-64 as bytes |
| `a2_lines.f90` | labels and addresses in the language of A2 |
| `optimiser.f90` | the order of the passes |

## Data

All values stand in arrays by their number, `code_of(v)`, `type_of(v)`, `x_of(v)`, all blocks in arrays by theirs. The arrays are
used again for the next procedure. An element of a growing array is never passed to a procedure that can grow it.

## Integers in registers

| Type | In the register |
| --- | --- |
| 8 and 16 bits | the number with 32 bits, the upper half of the register has no meaning |
| 32 bits | the lower half, the upper one has no meaning |
| 64 bits, addresses | the whole register |

Parameters and results of calls have 64 bits, each with the sign of its type.

## Registers

| Register | Use |
| --- | --- |
| `rax rcx rdx xmm0 xmm1` | within one operation |
| `rbx rbp` | values that live across calls. A procedure that uses them saves them, and calls to assembly do so |
| `rsi rdi r8` to `r13`, `xmm2` to `xmm15` | values. A call changes them |
| `r14`, `r15` | distance to the data in memory, frame |

A value that finds no free register takes that of others if together they are used less often than itself. How often a block runs
follows from its place: a loop eight times, each way of a branch equally often.

## What a front end has to give

`variable n bytes` begins the life of local memory from byte n on. Behind it, `local n` means this variable. An address that belongs
to no variable keeps the whole local memory out of registers, so inner procedures get the address of byte 0, where no variable
stands. If such a procedure is read in place of its call, its accesses find the variables of the host again. A procedure that calls `save_place` (setjmp) keeps all its variables in memory.

`fence` stands in front of each access to a `volatile` variable. Without it, a load from the same place gives the value of an earlier
load or store if no call and no store that could reach this place stands between them.

The sum of a 32-bit integer with sign and a small number does not leave its range, as in Fortran and C.
