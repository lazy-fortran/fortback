# Plan of fortback

[ffc's plan](https://github.com/lazy-fortran/ffc/blob/main/PLAN.md) orders the compiler program.
This plan owns the back end alone. Each step is first made to work, then made fast by measurement.

## Destination

One optimiser and one emitter for every compiler of the chain, working on the IR. Three comparisons with gfortran, flang, ifx
and nvfortran decide, and in each case of the painter of fortgfx the fastest of the four is the measure:

| Comparison | The others | State, December 2026 |
|---|---|---|
| scalar code | `-O3` without vectors | 1.43 times the cycles of the fastest, geometric mean of ten cases, 1.15 to 2.17 |
| vector code | `-O3` for the same processor | 1.11 times the cycles of the fastest, 0.72 to 1.66, first in four cases. On average 0.8 times the cycles of each single compiler |
| time to compile, optimised | `-O0` | 0.08 s instead of 0.23 s, the fastest. Each step keeps this lead |

The other compilers serve only as a comparison in measurements.

## Steps

- [x] Move out of ffc with history (2026-12-29): `ir.f90`, `ir_text.f90`, `a2_output.f90`,
      `ir_to_a2.f90`, `object_file.f90`, `docs/ir.md`. ffc pins fortback at a fixed commit.
- [ ] **B0 Speed test.** The loops of a painter, `test_speed` of fortgfx, and five numerical ones, each with ffc, gfortran
      `-O2` and `-O3` and flang `-O3`. State, December 2026: 5 to 80 times slower than gfortran `-O2`.
- [x] **B1 Values.** All procedures become values in SSA form, [docs/optimiser.md](docs/optimiser.md).
- [ ] **B2 Machine code** written directly from the IR into memory, without A2 text in between.
      A2 remains for the chain and as a second judge. (Was ffc PLAN step 3.)
- [ ] **What only Fortran knows** reaches the optimiser as facts in the IR, so nothing has to be proved or tested at run time:
      written dummy arguments share no memory with others, `intent(in)` and `pure` leave memory unchanged, a variable without
      `target` has no address that outlives a call, the rounds of a `do` loop are fixed at its start and its counter does not
      overflow, elements of array expressions and rounds of `do concurrent` are independent, `contiguous` and explicit shapes
      fix the distance of elements.
  - [x] Different objects share no memory: operation `object`.
- [ ] The IR learns what is missing: independent iterations,
      alignment, local variables without an address, counted loops, properties of functions,
      places in the source, `volatile` and atomic access. For C also bit-fields, variable
      arguments, computed jumps and `setjmp`. (Was fortseed plan, common optimiser, order 4.)
- [ ] Optimisation passes on the IR, each only with a measured gain and a time limit per line in the tests:
  - [x] **B3 Registers** over the whole procedure, whole numbers and real ones, by use for the time they are needed.
  - [ ] Values that live across calls: more registers that calls keep, parameters and results in registers.
  - [x] **B4 Simplification:** constants, equal expressions once, unused values gone.
  - [x] Division by constants as multiplication or shift.
  - [x] Choices such as `min` and `max` without jumps, conditions with `.and.` without numbers in between.
  - [x] Equal loads once, with `fence` for `volatile`.
  - [x] Calculations moved out of loops, loops of up to 8 rounds written out, small temporaries in the frame.
  - [ ] **B5 Loops:** addresses by addition, checks of bounds once before a counted loop.
  - [x] **B6 Inlining** of small procedures within a file, up to 400 operations in a loop.
  - [x] Inlining from other files, operation `elsewhere`.
  - [x] **B7 Vectors:** independent loops of one block with AVX2, chosen by `cpuid`, in the narrowest lanes that keep the result.
  - [ ] Vectors for loops with branches, for indirect loads and for operations on narrow lanes beside wide ones.
  - [ ] **B8 Elementwise expressions** in one loop, together with ffc.
  - Done when each case of the painter is at least as fast as with the fastest other compiler.
- [ ] **B9 Processors.** `processor.f90` describes the processor, and every pass asks it instead of a name:
  - [x] AVX2 and FMA, the level x86-64-v3 (Haswell of 2013, Zen of 2017).
  - [ ] SSE4.1 and `popcnt`, the level x86-64-v2 (Nehalem of 2008, Bulldozer of 2011). Without an option v2 is the base, and a
        program tells at its start if the processor has less.
  - [ ] AVX-512, the level x86-64-v4. Measurements on Zen 5 and Skylake-X decide between 32 and 64 bytes at once.
  - [ ] Costs of instructions for each family of processors, `-mtune`.
  - [ ] Other processors, see below.
- [ ] **Building calls:** `begin_kernel`, `argument`, `add`, `multiply`, `call_function`, `end_kernel` for callers in the same process, such as
      fortgen. They are the interface, and the form of the IR can change behind them. They also say which values are independent, which arguments
      share no memory and which need only 32 bits. This replaces the binary form for pipes, see the
      [design of ffc](https://github.com/lazy-fortran/ffc/blob/main/DESIGN.md#one-library-three-ways-in).
- [ ] **Code as columns:** `code_list` keeps code, type, name and number of an operation in one record of 24 bytes. As one array
      for each property, a pass reads only what it needs. Measured first.
- [ ] `module_output.f90` and `ir_to_module.f90` move here once their dependence on the
      WebAssembly module writer of FortOS is solved.
- [ ] The IR tests of ffc (`test/ir.py`, `test/ir/`) move here and become Fortran, with the
      reference values computed in Fortran instead of Python. Node leaves the tests with them.
- [x] One thread per procedure, at most eight.
- [ ] Fast mode: one pass to machine code, results kept per procedure
      under their hash, so an edit relinks nothing.

## Other processors

About four fifths of the code do not depend on the processor. `machine_code.f90`, `instructions.f90`, `wide_code.f90` and the
output exist once for each processor. The rest asks `processor.f90`.

- [ ] **P1 Description.** Registers and which of them a call keeps, bytes of a vector register or none fixed, number of lanes that
      a mask can switch off, fused products, address forms, comparison with or without flags, order of memory accesses.
      x86-64 at the levels v2, v3, v4 and `native` is the first user, and its programs stay the same byte for byte.
  - [x] Registers for values, those that calls keep and those that a copy of memory changes.
- [ ] **P2 IR without x86-64.** `pure NAME n` names lanes and not `ymm0`, `vectors NAME` asks for a feature by its name, and the
      convention of calls belongs to the target. Atomic operations and `fence` say which order they need, because ARM and RISC-V
      reorder more than x86-64.
- [ ] **P3 ARM64.** One emitter in three steps. Each instruction is compared with the assembler of LLVM.
  - [x] Single numbers from the IR, as programs of A2 on Linux in `qemu-aarch64`.
  - [ ] The test programs of ffc, which need the library of ffc for ARM64.
  - [ ] Object files for macOS (Mach-O) and its calling convention. The linker of the system links and signs them.
  - [ ] NEON, 16 bytes at once, in place of AVX2 in `vectors.f90` and `bundles.f90`.
- [ ] **P4 RISC-V** RV64GC, single numbers, in `qemu-riscv64`. It has no flags: a comparison and its branch are one instruction, which P1 has to describe.
- [ ] **P5 Vectors whose length only the processor knows**, SVE and RVV: the loop asks in each round how many lanes it gets, and
      the last round is not special. The number of rounds at once becomes a value instead of a constant. Macs have no SVE outside of
      the streaming mode of SME.
- [ ] **P6 Generations of Macs**, with the names of `-mcpu`. Code for `apple-m1` is the base and runs on all of them.
  - [ ] `apple-m1`: NEON with fused products, whose use the options decide as on x86-64. Order and unrolling follow the measured costs.
  - [ ] Later ones: only what measurably gains on the 32 programs of fortsuite. `native` asks the system by `sysctl hw.optional.arm`.
  - [ ] From `apple-m4` on: SME for `matmul` and dense products, if it is faster than NEON including the change of mode.

Each step runs the same suites as x86-64. A pass that needs the name of a processor is a defect of the description.

## Graphics processors

One path for all kernels: ffc translates Fortran to the IR, and fortback writes the machine code of the GPU itself, for Intel and NVIDIA. Macs get Metal source text. fortgen writes Fortran, so there is one optimiser, and no toolkit
is needed. Shaders come in as IR. [docs/graphics.md](docs/graphics.md) has the reasons, what the IR learns, and the plan for NVIDIA.

- [ ] **G0 Kernels in the IR:** the operation `round`, then groups, kinds of memory, barriers, atomic operations. The x86-64 output runs a kernel as loops and is the reference for all others.
      Done when a sum of arrays, a stencil and a histogram give the same bits as the loops in Fortran.
- [ ] **G1 Machine code for Intel Gen9.5** (HD 620), from `do concurrent` with `local` and `reduce`: numbers with 16, 32 and 64 bits, branches, memory, barriers.
      Done when the kernels of G0 give the same bits on the GPU under Linux as on x86-64.
- [ ] **G2 Few values alive at once.** The order of operations keeps their number low, and short calculations are repeated instead of stored. Registers decided the comparison of G4 with OpenACC.
      Done when a kernel with 100 values alive runs with 8 lanes on Gen9.5 without slow memory.
- [ ] **G3 Library in fortrt:** kernels, memory, copies and waiting. It writes the commands of the GPU itself and gives them to the driver of the system
      ([step 8 of fortrt](https://github.com/lazy-fortran/fortrt#readme)). fortback knows neither the driver nor the system. Also elementary functions with 64 bits in
      Fortran, because the processors have only approximate ones with 32. Done when one program runs unchanged on the driver of Linux and on a second one.
- [ ] **G4 Machine code for NVIDIA Blackwell** (RTX 5060 Ti), steps N1 to N4 of [the plan](docs/graphics.md#nvidia). The midpoint step of [SIMPLE](https://github.com/itpplasma/SIMPLE) decides. Measure: its generated CUDA, 1.8 s for
      16384 particles on this card, where OpenACC with nvfortran took 4.9 s. Done when the kernels of G0 give the same bits and SIMPLE takes at most 1.25 times as long as its CUDA.
- [ ] **G5 OpenMP `target` and OpenACC** lead to the same kernels. They also say where data stay. Done when one program with each gives the bits of `do concurrent`.
- [ ] **G6 Metal.** It has no numbers with 64 bits. `real(8)` becomes a pair of 32-bit numbers with 48 bits of precision, as in
      SIMPLE, and the documentation says so.
- [ ] **G7 ffc as a library:** source text and result in memory, errors returned, several calls in one process, results kept by
      the hash of source and target. fortsym and fortgen can then compile a kernel while a program runs. Stable kernels stay in Git as
      generated Fortran with a test that compares them with their generator.

G0 needs the proof that rounds are independent, as the vectors of x86-64 do. N1 and N2 of G4 need no card, wait only for G0 and not for G1. After N4 the shaders follow (N5), for graphics on the same card.

## Rules

- The boundary is the IR. fortback never uses the sources of a front end, and a front end never
  reaches into fortback beyond the IR and its text form.
- No Python and no Node, in the build, in the tests and in the tools. fo builds and tests by `fpm.toml`, tests are Fortran.
- Every output is tested alone, and the halves are tested against each other through the text form.
- A defect is repaired in the project that causes it.
