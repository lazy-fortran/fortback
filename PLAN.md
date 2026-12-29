# Plan of fortback

[ffc's plan](https://github.com/lazy-fortran/ffc/blob/main/PLAN.md) orders the compiler program.
This plan owns the back end alone. Each step is first made to work, then made fast by measurement.

## Destination

One optimiser and one emitter for every compiler of the chain, working on the IR, as fast as
`clang -O3` and `flang -O3` without LLVM. LLVM serves only as a comparison in tests.

## Steps

- [x] Move out of ffc with history (2026-12-29): `ir.f90`, `ir_text.f90`, `a2_output.f90`,
      `ir_to_a2.f90`, `object_file.f90`, `docs/ir.md`. ffc pins fortback at a fixed commit.
- [ ] Machine code written directly from the IR into memory, without A2 text in between.
      A2 remains for the chain and as a second judge. (Was ffc PLAN step 3.)
- [ ] The IR learns what is missing: memory that does not overlap, independent iterations,
      alignment, local variables without an address, counted loops, properties of functions,
      places in the source, `volatile` and atomic access. For C also bit-fields, variable
      arguments, computed jumps and `setjmp`. (Was fortseed plan, common optimiser, order 4.)
- [ ] Optimisation passes on the IR in the order of measured gain: elementwise expressions in
      one loop, variables in registers, inlining and common expressions, loop-invariant motion
      and strength reduction, vector instructions for independent loops. Each pass lands only
      with a measured gain, and each stage has a time limit per line in the tests.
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
