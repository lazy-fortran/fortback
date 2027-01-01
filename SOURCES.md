# Sources

What was read for code in this repository, and what was taken from it. The rules stand in [docs/gpu_rules.md](docs/gpu_rules.md).

| Source | Version | Licence as written | Taken |
|---|---|---|---|
| Mesa, `src/nouveau/compiler/nak/sm70_encode.rs` | 26.3.3 | `SPDX-License-Identifier: MIT` | codes of the instructions and places of their fields, for `nv_instructions.f90` |
| Mesa, `src/nouveau/compiler/nak/builder.rs` | 26.3.3 | `SPDX-License-Identifier: MIT` | sums and shifts of 64 bits with instructions of 32 |
| Mesa, `src/nouveau/compiler/nak/sm70.rs`, `api.rs`, `sm120_instr_latencies.rs`, `calc_instr_deps.rs` | 26.3.3 | `SPDX-License-Identifier: MIT` | which results come after a fixed time, its upper bound, rules for barriers, two registers that the card needs itself |
| Mesa, `src/nouveau/compiler/nak_private.h` | 26.3.3 | MIT, notice in the file | numbers of special registers, addresses of attributes |
| Mesa, `src/nouveau/compiler/nak/sph.rs`, `ir.rs`, `from_nir.rs` | 26.3.3 | `SPDX-License-Identifier: MIT` | header of a program for corners or points |
| Mesa, `src/nouveau/compiler/nak_nir_lower_fs_inputs.c`, `nak_nir_lower_tex.c` | 26.3.3 | `SPDX-License-Identifier: MIT` | inputs in perspective and their rounding, operands of an image |
| NVIDIA, `cla097sph.h`, `clc797sph.h` in Mesa | 26.3.3 | MIT, notice in the file | places of the fields of the header |

The Intel sources stand in the heads of `eu_instructions.f90` and `test/eu_machine.f90`.
