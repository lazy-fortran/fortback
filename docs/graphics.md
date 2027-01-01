# Graphics processors

How Fortran kernels and shaders become machine code of a GPU. The steps G0 to G7 stand in the [plan](../PLAN.md#graphics-processors). Done of them: kernels for Intel and NVIDIA without groups, barriers and atomic operations.

```text
do concurrent ── ffc ───────┐
OpenMP, OpenACC ── ffc ─────┼── IR ── optimiser ──┬── Intel Gen9.5
SPIR-V ── reader ───────────┘                     ├── NVIDIA Blackwell
                                                  ├── Metal, as text
                                                  └── x86-64: the same kernel as loops, the reference
```

- **Machine code, not PTX.** PTX needs the compiler in NVIDIA's closed driver, which exists for a few systems only. It is not kept as a reference either: x86-64 judges the results, Mesa's NAK and `nvdisasm` judge the bytes, and
  existing CUDA programs judge the speed.
- **Submitting** is the task of the driver, on FortOS and on Linux. [fortrt](https://github.com/lazy-fortran/fortrt) has the operations that a Fortran program calls.
- **What may be read:** documents of the makers, headers under the MIT licence and the behaviour of tools. No source under the GPL or LGPL. The [rules](gpu_rules.md) name each source and the reasons.

## What the IR learns

| New | Needed by |
|---|---|
| `round d`: number of this round in direction d. A procedure that contains it is a kernel | Fortran, shaders |
| size and number of the work group, number of rounds | Fortran, shaders |
| kind of memory at an address: global, shared in the group, own, constant | Fortran, shaders |
| `barrier`, atomic operations with their order (step P2) | Fortran, shaders |
| `f16`, packed numbers of 8 and 16 bits | AI models, shaders |
| minimum, sum and similar over the lanes of a group | `reduce`, shaders |
| reading an image with a sampler (`sample`, done for NVIDIA), writing an image | shaders |
| input from the stage before (`input`, `flat_input`, `output`, done for NVIDIA), differences to the neighbour point, `discard` | shaders |

- An output may refuse the last two rows.
- Whether a value is the same for all lanes is found by a pass and not written in the IR.
- Lanes that are switched off in a branch are a matter of each output.

## Few values alive at once

The pass is common, the price of a value comes from the description of the processor (step P1):

| Target | Price |
|---|---|
| Intel | a thread always has 128 registers of 32 bytes: 64 numbers of 32 bits with 16 lanes, 128 with 8. Too many values mean fewer lanes or slow memory |
| NVIDIA | the fewer registers a thread has, the more threads run |
| x86-64 | 16 or 32 registers, then memory |

## NVIDIA

**Which generation first: Blackwell**, chip GB206, RTX 5060 Ti, PCI 2D04. Reasons:

- `fortai` was measured on it, so there are numbers to compare with. Two cards are available.
- It has a GSP. The firmware for it is in linux-firmware, version 570.144 [linux-firmware].
- Mesa has its encoding, under the name SM120 [Mesa]. The compute class is public: `BLACKWELL_COMPUTE_B`, 0xCEC0 [open-gpu-doc].
- tinygrad starts this family without the driver of NVIDIA, through a security processor (FSP) of the card. Its file for the start has 642 lines, and large tables beside it [tinygrad].

**Sources**

| Source | Offers | Licence |
|---|---|---|
| open-gpu-doc [open-gpu-doc] | methods of the compute queue, and the descriptor of a kernel (QMD), version 5.0 for this class. **No instructions** | MIT |
| NAK in Mesa [Mesa] | encoding for Volta and newer in one file of 4,923 lines, waiting times, QMD | MIT |
| open kernel modules [open modules] | messages to the GSP, tables of the address space | MIT, look at each file |
| work of others on the instructions [list of Mesa] | descriptions found by feeding `nvdisasm` | not used for now |

NVIDIA has published no description of its instructions [list of Mesa].

**The instruction word** has 128 bits. From NAK [Mesa], for this generation:

| Bits | Content |
|---|---|
| 105 to 108 | how many clocks to wait before the next instruction |
| 110 to 112 | barrier that this instruction opens for its result |
| 113 to 115 | barrier that it opens for its sources |
| 116 to 121 | barriers for which it waits, one bit for each of six |
| 109, 122 to 125 | in older generations a hint to change threads and to use a source again. Not set from SM120 on |

So the compiler does what other processors do in hardware:

- Instructions of fixed length need the right number of clocks. Others, such as loads, need a barrier.
- **A number that is too small gives wrong results without any message.** `nvdisasm` does not notice.
- The waiting times in NAK come from the B100, another chip of this family. For the RTX cards its authors add a margin "to get everything passing" [Mesa]. So the exact values of our card are not public.
- We start with their upper bound of 30 clocks for every result, and lower it by measurement on the card.

**The descriptor (QMD)** tells the card where the program is, its number of registers, size of the grid and of the groups, shared memory, tables of constants, and what to write at the end. The header names each field with its bits.
Its last part writes a number into memory: this is the completion, without help of the processor.

**What can be tested without a card**

| Test | Finds |
|---|---|
| each instruction encoded and compared with the bytes of NAK, built on Linux as a separate program | wrong fields |
| each instruction read by `nvdisasm`, text compared with ours. Mesa tests NAK in this way, up to SM120 [Mesa]. Optional, Linux only | errors that NAK has too |
| encode, decode with a reader of our own, encode again | gaps in the tables |
| a checker that follows every path and proves that each result is waited for, with the table of clocks as input | missing barriers |
| a small machine in Fortran that executes the instructions we write | wrong selection of instructions, branches |
| QMD: each field set alone and compared with the header | shifted fields |
| messages to the GSP: a partner in Fortran that checks form and order | errors in the start |

**What needs a card:** the start with FSP and GSP, faults and reset, the true waiting times, order of memory accesses, caches, speed. Also whether the table of clocks is right at all.

**Order**

| Step | Done when | Card |
|---|---|---|
| N1 encoder for the instructions of the kernels in `test/kernels`. **Done** | `nvdisasm` reads each one as it was meant | no |
| N2 registers, barriers, clocks with a margin. **Done**, [nv.md](nv.md) | the small machine, which counts clocks, gives the bits of Fortran | no |
| N3 QMD and queue, submitted through fortgpu on Linux. **Done** | **the sum of two arrays is right on the RTX 5060 Ti** | yes |
| N4 clocks measured and lowered | 1,000,000 runs with random data without an error. Speed as in G4 | yes |
| N5 shaders: inputs from the stage before, derivatives, images with samplers, `discard`, outputs | a set of 20 shaders gives the pictures of Mesa within one level for each colour | yes |
| N6 the driver starts the card in FortOS | the same kernel natively | yes |
| N7 `fortai` on it, then both cards | first the small model, then the one of its published table | yes |

- **NVIDIA does not wait for Intel.** N1 and N2 can begin after G0, without a card. N3 tests encoder and QMD on Linux, where start and reset are solved.
- The version of the firmware and of our messages must match. We take one version and stay with it. tinygrad keeps tables for five versions [tinygrad], which shows how much changes.
- Not available natively: CUDA, cuBLAS, NVML, unified memory with moving pages. CUDA programs need Linux.
- Licence of the firmware and of the tools: both stay where their maker installs them, and nothing of them is passed on.

[Mesa]: https://gitlab.freedesktop.org/mesa/mesa/-/tree/2f8478c/src/nouveau/compiler/nak
[tinygrad]: https://github.com/tinygrad/tinygrad/blob/master/tinygrad/runtime/drivers/nv.py
[linux-firmware]: https://gitlab.com/kernel-firmware/linux-firmware/-/blob/main/WHENCE
[open-gpu-doc]: https://github.com/NVIDIA/open-gpu-doc/tree/master/classes/compute
[open modules]: https://github.com/NVIDIA/open-gpu-kernel-modules
[list of Mesa]: https://docs.mesa3d.org/drivers/nvk/external_hardware_docs.html
