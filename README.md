# fortback

The back end of the compilers of [lazy-fortran](https://github.com/lazy-fortran): the intermediate
representation (IR), its text form, and the outputs that read it. It began as the back end of
[ffc](https://github.com/lazy-fortran/ffc) and moved here with its history on 2026-12-29, so that
every compiler of the chain can share one optimiser and one emitter.

```text
front ends (ffc, others) ── IR, in memory or as bytes in a pipe ── fortback ── machine code
```

The boundary is the IR. Front ends produce it, fortback consumes it. fortback uses only the IR and
the shared `buffers` and `names` of [FortFront](https://github.com/lazy-fortran/fortfront), never
the sources of a front end. [docs/ir.md](docs/ir.md) defines the operations.

| File in `src` | Task |
| --- | --- |
| `ir.f90` | the table of all operations and types, the contract |
| `ir_text.f90` | reads and writes the text form, the test oracle and later the pipe form |
| `optimiser.f90` | operations to machine code, with the passes of [docs/optimiser.md](docs/optimiser.md) |
| `a2_output.f90` | procedures and data in the language of A2, so A2 resolves all names and no linker is needed |
| `../app/ir_to_a2.f90` | program: IR text to A2 text |
| `eu_instructions.f90` | one instruction of Intel graphics (EU, generation 9.5) to its 16 bytes |
| `eu_code.f90` | a kernel to machine code for Intel graphics, [docs/eu.md](docs/eu.md) |
| `../app/ir_to_eu.f90` | program: IR text of one kernel to machine code |
| `nv_instructions.f90` | one instruction of NVIDIA cards (Blackwell) to its 16 bytes |
| `nv_waits.f90` | how long these instructions wait for each other |
| `nv_code.f90` | a kernel to machine code for NVIDIA cards, [docs/nv.md](docs/nv.md) |
| `../app/ir_to_nv.f90` | program: IR text of one kernel to machine code |
| `../app/object_file.f90` | program: assembled bytes to an ELF object file for x86-64 |

```sh
fo test --all      # needs gfortran and fo. fpm test works as well
```

The tests compare the A2 written for `test/control.ir` with a regression golden, real arithmetic with that of the processor, and the
kernels for Intel graphics with the same loops in Fortran. The programs are in `app`. [ffc](https://github.com/lazy-fortran/ffc) reads the files in `src` for its build from the seed.

## Licence

MIT, as in ffc.
