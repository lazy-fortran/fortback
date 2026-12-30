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
  - [ ] ARM.
- [ ] A binary pipe form of the IR for compilers outside this program, so no text is parsed.
- [ ] `module_output.f90` and `ir_to_module.f90` move here once their dependence on the
      WebAssembly module writer of FortOS is solved.
- [ ] The IR tests of ffc (`test/ir.py`, `test/ir/`) move here and become Fortran, with the
      reference values computed in Fortran instead of Python. Node leaves the tests with them.
- [ ] Fast mode: one pass to machine code, one thread per procedure, results kept per procedure
      under their hash, so an edit relinks nothing.

## Rules

- The boundary is the IR. fortback never uses the sources of a front end, and a front end never
  reaches into fortback beyond the IR and its text form.
- No Python and no Node, in the build, in the tests and in the tools. Tests are Fortran or
  Makefile recipes that start programs.
- Every output is tested alone, and the halves are tested against each other through the text form.
- A defect is repaired in the project that causes it.
