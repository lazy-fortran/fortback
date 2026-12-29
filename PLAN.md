# Plan of fortback

[ffc's plan](https://github.com/lazy-fortran/ffc/blob/main/PLAN.md) orders the compiler program.
This plan owns the back end alone. Each step is first made to work, then made fast by measurement.

## Destination

One optimiser and one emitter for every compiler of the chain, working on the IR, as fast as
`clang -O3` and `flang -O3` without LLVM. LLVM serves only as a comparison in tests.

## Steps

- [x] Move out of ffc with history (2026-12-29): `ir.f90`, `ir_text.f90`, `a2_output.f90`,
      `ir_to_a2.f90`, `object_file.f90`, `docs/ir.md`. ffc pins fortback at a fixed commit.
- [ ] **B0 Speed test.** The loops of a painter, `test_speed` of fortgfx, and five numerical ones, each with ffc, gfortran
      `-O2` and `-O3` and flang `-O3`. State, December 2026: 5 to 80 times slower than gfortran `-O2`.
- [ ] **B1 Values.** Each operation that gives a value has a number. Blocks, edges and uses stand in arrays beside the
      operations, all with positions instead of addresses, and are used again for the next procedure. Local variables
      without an address become values (SSA form).
- [ ] **B2 Machine code** written directly from the IR into memory, without A2 text in between.
      A2 remains for the chain and as a second judge. (Was ffc PLAN step 3.)
- [ ] The IR learns what is missing: memory that does not overlap, independent iterations,
      alignment, local variables without an address, counted loops, properties of functions,
      places in the source, `volatile` and atomic access. For C also bit-fields, variable
      arguments, computed jumps and `setjmp`. (Was fortseed plan, common optimiser, order 4.)
- [ ] Optimisation passes on the IR, each only with a measured gain and a time limit per line in the tests:
  - [ ] **B3 Registers** over the whole procedure, whole numbers and real ones, innermost loops first.
  - [ ] **B4 Simplification:** constants, equal expressions once, division by constants as multiplication, unused values gone.
  - [ ] **B5 Loops:** calculations moved out, addresses by addition, checks of bounds once before a counted loop.
  - [ ] **B6 Inlining** of small procedures, also from other modules.
  - [ ] **B7 Vectors:** independent loops with SSE2, and AVX2 as a second version chosen once by `cpuid`. Bytes widened to
        16 bits and back, multiplication of 16-bit lanes, minimum, maximum and choice by mask, as painting needs them.
  - [ ] **B8 Elementwise expressions** in one loop, together with ffc.
  - Done when the painter's loops reach gfortran `-O2` after B5 and gfortran `-O3` after B7.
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
