# Kernels for Intel graphics

`ir_to_eu` reads the IR of one kernel and writes machine code for the execution units (EU) of generation 9.5, Kaby Lake:

```sh
fo exec ir_to_eu < test/kernels/sum.ir > sum.eu
```

A kernel is a procedure with the operation `round`, see [ir.md](ir.md). One thread does eight rounds, one in each lane.

## What a thread gets

| Place | Content |
|---|---|
| `r0` | as the hardware writes it for a compute thread: group number X in byte 4, Y in byte 24, Z in byte 28 |
| from `r1` | the parameters: number k from 0 in byte 8 k, filled up to a multiple of 32 bytes |
| lanes switched on | the rounds that exist |

A thread group has one thread. `round 0` is 8 times X plus the lane, `round 1` is Y, `round 2` is Z. For n rounds, the groups 0 to n/8 - 1
run with all lanes and, if a rest remains, group n/8 with the lowest `mod(n, 8)` lanes. Addresses are those of the address space of
the GPU, with 64 bits. Numbers in memory stand at multiples of their size. After the last instruction, the processor can read ahead 128 bytes, so these have to be
mapped. A kernel uses no binding table, no sampler, no scratch memory and no barrier.

## How operations become instructions

- The stack of the IR keeps descriptions: a constant, a parameter, a register with eight lanes. An instruction is made when a value is
  needed. So constants and parameters mostly need no instruction of their own.
- Each place in local memory is a register. More than 126 registers at once are an error, nothing is written to memory.
- `if`, `else` and `end` are the instructions of the same name. The EU keeps which lanes are on. Inside, a load or store
  reaches memory only for these lanes.
- The first instruction lets real numbers below the normal ones exist, as on x86-64. Products and sums are rounded one by one.

## What is refused

`block`, `loop` and `branch`, calls, data by name, `divide`, `remainder` and `square_root`, `f64`, types of 8 and 16 bits, products with 64 bits
except by a power of two, `and`, `or` and `xor` with 64 bits, and local memory whose address is calculated. The passes of the optimiser do not
run for kernels yet.

## Tests

`fo test` runs the kernels of `test/kernels` in [eu_machine.f90](../test/eu_machine.f90), an interpreter of the instructions they use, and compares all bits
with loops in Fortran. The assembler of the Intel Graphics Compiler can read the machine code: `iga64 -p=9 -d sum.eu -o sum.asm`, and `iga64 -p=9 -a sum.asm` has to make the same bytes again.
Neither shows what the hardware does.
