# Sources

What was read for code in this repository, and what was taken from it. The rules stand in [docs/gpu_rules.md](docs/gpu_rules.md).

| Source | Version | Licence as written | Taken |
|---|---|---|---|
| Mesa, `src/nouveau/compiler/nak/sm70_encode.rs` | 26.3.3 | `SPDX-License-Identifier: MIT` | codes of the instructions and places of their fields, for `nv_instructions.f90` |
| Mesa, `src/nouveau/compiler/nak/builder.rs` | 26.3.3 | `SPDX-License-Identifier: MIT` | sums and shifts of 64 bits with instructions of 32 |
| Mesa, `src/nouveau/compiler/nak/sm70.rs`, `api.rs`, `sm120_instr_latencies.rs`, `calc_instr_deps.rs` | 26.3.3 | `SPDX-License-Identifier: MIT` | which results come after a fixed time, its upper bound, rules for barriers, two registers that the card needs itself |
| Mesa, `src/nouveau/compiler/nak_private.h` | 26.3.3 | MIT, notice in the file | numbers of special registers |

The Intel sources stand in the heads of `eu_instructions.f90` and `test/eu_machine.f90`.
