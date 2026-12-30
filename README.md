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
| `ir_to_a2.f90` | program: IR text to A2 text |
| `eu_instructions.f90` | one instruction of Intel graphics (EU, generation 9.5) to its 16 bytes |
| `eu_code.f90` | a kernel to machine code for Intel graphics, [docs/eu.md](docs/eu.md) |
| `ir_to_eu.f90` | program: IR text of one kernel to machine code |
| `object_file.f90` | program: assembled bytes to an ELF object file for x86-64 |

```sh
make -j -O test    # needs gfortran and git, downloads fortseed at a fixed commit
```

The test compares the A2 written for `test/control.ir` with a regression golden. No Python and no Node are used anywhere.

## Licence

MIT, as in ffc.
