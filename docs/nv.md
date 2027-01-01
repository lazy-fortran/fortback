# Kernels for NVIDIA cards

`ir_to_nv` reads the IR of one kernel and writes machine code for the generation Blackwell, shader model 12.0:

```sh
fo run ir_to_nv < test/kernels/sum.ir > sum.nv
```

A kernel is a procedure with the operation `round`, see [ir.md](ir.md). Each thread does one round, and 32 threads form a group. The number of registers that a thread needs goes to the error output.

## What a thread gets

| Place | Content |
|---|---|
| table 0 of constants, bytes 0, 4, 8 | number of the first round of this start in the three directions, 4 bytes each |
| byte 16 + 8 k | parameter number k from 0 |
| special registers | numbers of the thread in its group and of the group. `round 0` is the first round + 32 times the group + the thread, `round 1` and `round 2` are the first round + the group in the other directions |

For n rounds, n/32 groups with 32 threads start first. If a rest remains, one group with `mod(n, 32)` threads follows, and its first round is n - `mod(n, 32)`. Addresses are those of the address space of the card, with 64 bits.

## How operations become instructions

- The IR is read twice. The first time shows the variables of the local memory and how long each is needed. Each one is a register or a pair, from its first use to the last. If a loop uses it, the loop counts as a whole.
- The stack keeps descriptions: a number, a constant of the table, a register, a condition in a predicate. An instruction is made when a value is needed.
- `if`, `loop` and `branch` are jumps. Threads that part in a region meet again at its end, if no jump leads from the region to a place further out.
- Real numbers below the normal ones exist, as on x86-64. Products and sums are rounded one by one.

## Corners and points

With `stage`, a header of 128 bytes stands in front of the machine code. It tells the card which attributes come and go and whether the program uses memory. Parameters are those of a kernel. The number of an image is its place in the table of images,
plus 2^20 times the place of its sampler in the table of samplers. An input in perspective is the number that the card interpolates, times the reciprocal of the interpolated 1/w, rounded toward zero as Mesa does.

## Waiting

The card does not notice when a result is read too early. [nv_waits.f90](../src/nv_waits.f90) is the last step and decides for each instruction how many clocks pass until the next one, and for which of six barriers it waits. At the end of each region everything is finished.
The card keeps two registers for itself, which the number of registers includes. A fixed result counts as ready after 30 clocks, the upper bound in Mesa for this generation. The true times are shorter and have to be measured.

## What is refused

Calls, data by name, `f64`, types of 8 and 16 bits, conversions between real numbers and 64 bits, `divide` and `remainder` of whole numbers, and local memory whose address is calculated. `divide` and `square_root` of real numbers need `quick` in front, because the card only has approximate functions.

## Tests

`fo test` runs the kernels of `test/kernels` in [nv_machine.f90](../test/nv_machine.f90), an interpreter that counts clocks and stops when an instruction does not wait long enough, and compares all bits with loops in Fortran.
`nvdisasm --binary SM120 sum.nv` of the CUDA Toolkit can read the machine code. Neither shows what the card does.

For a test on a card, `FORTBACK_KERNELS=FOLDER fo test` keeps each kernel with its constants and the memory before and after. On an RTX 5060 Ti all eight kernels left exactly the expected memory in 10,000 runs each (1 January 2027). `sum` added 1,000,003 pairs of random numbers 1,000 times without a wrong bit.
