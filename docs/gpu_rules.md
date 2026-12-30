# Rules for work on GPUs

What may be read and reused for the machine code of graphics processors. State: 30 December 2026. **This is not legal advice.** It says what the texts say, what we do, and why.

- **Reading is allowed, also reading GPL code.** Not reading it is our own precaution, see [why](#why-we-do-not-read-gpl-code-although-we-may).
- **Facts about hardware are free. The text that describes them is not.** We take numbers and rules, never sentences, tables or lines of code.
- **MIT code may be read and reused.** Then its notice comes along.
- **Firmware** is not in Git and nobody takes it apart.
- **Tools of NVIDIA only check our own output on Linux.**

## What the law protects

| Rule | Text | Consequence |
|---|---|---|
| only the expression | "Ideas and principles which underlie any element of a computer program, including those which underlie its interfaces, are not protected by copyright under this Directive" ([2009/24/EC](https://eur-lex.europa.eu/eli/dir/2009/24/oj), Art. 1(2)) | order of steps, meaning of registers and calls may be used |
| also algorithms | "to the extent that logic, algorithms and programming languages comprise ideas and principles, those ideas and principles are not protected" (recital 11) | the same. The words "to the extent" leave a border that only a court can draw |
| functions and languages | "neither the functionality of a computer program nor the programming language and the format of data files [...] constitute a form of expression of that program" (Court of Justice, [C-406/10](https://eur-lex.europa.eu/legal-content/EN/TXT/?uri=CELEX:62010CJ0406), SAS Institute, ruling 1) | a program that does the same is allowed |
| **manuals are protected** | copying parts of a manual into a program or its manual can infringe, if they are "the expression of the intellectual creation of the author" (the same, ruling 3) | do not copy names, sentences and tables of a manual without thought |
| observing and testing | who may use a program may "observe, study or test the functioning of the program in order to determine the ideas and principles" (Art. 5(3)) | running a tool or driver and noting what it does is allowed |
| taking apart | allowed without consent only if "indispensable" for the "interoperability of an independently created computer program with other programs", if the information is not "readily available", and only for the parts needed (Art. 6(1)) | a narrow exception. It speaks of programs, not of hardware. We do not use it |
| contracts against it | "Any contractual provisions contrary to Article 6 or to the exceptions provided for in Article 5(2) and (3) shall be null and void" (Art. 8) | a licence cannot forbid observing in the EU. Elsewhere it may |
| other rights stay | the directive is "without prejudice to [...] patent rights, trade-marks, unfair competition, trade secrets, [...] or the law of contract" (Art. 8) | these are separate questions |

These rules hold in the EU. Contributors and users elsewhere have other law.

## Why we do not read GPL code although we may

The GPL itself does not forbid it: "Activities other than copying, distribution and modification are not covered by this License; they are outside its scope"
([GPL 2](https://www.gnu.org/licenses/old-licenses/gpl-2.0.txt), section 0). "You are not required to accept this License in order to receive or run a copy of the Program" ([GPL 3](https://www.gnu.org/licenses/gpl-3.0.txt), section 9).

We leave it for these reasons:

1. **Proof.** Who has read a program and then writes a similar one has to refute that it was copied. Drivers for the same hardware look alike, because the hardware fixes the order. Who has not read it needs no such argument.
2. **A translation is a copy.** Turning C into Fortran line by line is a change of the form, not a new work.
3. **AI models can repeat what they have read.** A German court found that text kept in a model is a copy and that its output can infringe
   ([Munich Regional Court I, 11 November 2025, 42 O 14139/24](https://www.justiz.bayern.de/gerichte-und-behoerden/landgericht/muenchen-1/presse/2025/11.php)). The case was about song lyrics. The judgment was not final when it was reported.
4. **It is seldom needed.** For Intel there are manuals and MIT code, for NVIDIA there is MIT code.

## Sources

"Read" means: we do it. "Reuse" means: code may be taken over.

| Source | The deciding words | Read | Reuse | Pass on, use beside Linux |
|---|---|---|---|---|
| **Intel manuals** (PRM, [volume 1](https://www.x.org/docs/intel/KBL/intel-gfx-prm-osrc-kbl-vol01-preface.pdf)) | "You are free to Share - to copy, distribute, display, and perform the work". "No Derivative Works. You may not alter, transform, or build upon this work." "No license, express or implied, by estoppel or otherwise, to any intellectual property rights is granted" | yes, the first source | facts only | not needed, we link. No limit to a system |
| **Intel Graphics Compiler, IGA** ([LICENSE.md](https://github.com/intel/intel-graphics-compiler/blob/master/LICENSE.md)) | "SPDX-License-Identifier: MIT" | yes, if the manual is unclear | with notice | free. As a program for checks: yes |
| **Mesa** with anv, brw, NVK, NAK ([licence page](https://docs.mesa3d.org/license.html)) | "Most of the Mesa code is licensed under MIT license, but individual files may have their own licenses." "consult each source file SPDX identifier" | files with a notice of MIT. **`gen90.xml` has none**, so it is not used | with notice | free |
| **NVIDIA open kernel modules** ([COPYING](https://github.com/NVIDIA/open-gpu-kernel-modules/blob/main/COPYING)) | "Except where noted otherwise, the individual files within this package are licensed as MIT". "when linked together to form a Linux kernel module, the resulting Linux kernel module is dual licensed as MIT/GPLv2" | after a look at the head of the file | with notice | free. The second sentence is about Linux modules |
| **NVIDIA open-gpu-doc** ([classes](https://github.com/NVIDIA/open-gpu-doc/tree/master/classes/compute)) | "to deal in the Software without restriction" in the header checked, `clc6c0qmd.h` | yes | with notice | free |
| **NVIDIA firmware** (GSP), in linux-firmware ([text](https://gitlab.com/kernel-firmware/linux-firmware/-/blob/main/LICENSES/LICENCE.nvidia)) | "may be copied and redistributed solely for use on operating systems distributed under the terms of an OSI-approved open source license [...] provided that the binary files thereof are not modified, and Customer provides a copy of this license" | **no**: "may not reverse engineer, decompile, or disassemble" | no | the words name the licence of the system, not Linux. |
| **Intel firmware** (DMC, GuC, HuC) ([text](https://gitlab.com/kernel-firmware/linux-firmware/-/blob/main/LICENSES/LICENSE.i915)) | "Redistribution and use in binary form, without modification, are permitted". The patent licence holds "in combination with an operating system licensed under an approved Open Source license" | **no**: "No reverse engineering, decompilation, or disassembly" | no | allowed with the text of the licence. Not needed at first |
| **CUDA Toolkit with `nvdisasm`** ([EULA](https://docs.nvidia.com/cuda/eula/index.html), v13.5) | "You may not reverse engineer, decompile or disassemble [...] any portion of the SDK". "licensed for you to develop applications only for use in systems with NVIDIA GPUs". "You may not reverse engineer, decompile or disassemble any portion of the output generated using SDK elements for the purpose of translating such output artifacts to target a non-NVIDIA platform" | documents only | no | never passed on. Running it on **our own** code: see [Vendor tools](#vendor-tools) |
| **PTX compiler in the driver** | part of the closed driver. Debian: [non-free](https://packages.debian.org/sid/libnvidia-ptxjitcompiler1) | no | no | not used |
| **Descriptions of NVIDIA's instructions by others**, such as [nv_isa_solver](https://github.com/kuterd/nv_isa_solver) (MIT) | made "by fuzzing the nvdisasm program included in Cuda" | not for now. The licence covers their text. Whether NVIDIA's contract allowed the way to it is open | no | |
| **tinygrad** ([LICENSE](https://github.com/tinygrad/tinygrad/blob/master/LICENSE)) | "Permission is hereby granted, free of charge" | yes. Its tables made from other files follow the licence of those | with notice | free |
| **nouveau in Linux** | per file. `nvkm/subdev/gsp/rm/r535/gsp.c`: "Permission is hereby granted, free of charge" | after a look at the head | with notice | |
| **Nova in Linux** | "SPDX-License-Identifier: GPL-2.0" (`nova-core/gsp.rs`) | **no** | no | |
| **Vulkan test suite** ([LICENSE](https://github.com/KhronosGroup/VK-GL-CTS/blob/main/LICENSE)) | "Apache License Version 2.0" | yes | runs as a foreign program | free |
| **Genode, Haiku, Redox, Asahi, Magma** | not read | documents only | no | |

## Rules for people and agents

**Before reading**

1. First the manual, then the behaviour of the hardware, then code.
2. Fetch the first lines of a file alone and look for `SPDX-License-Identifier` or the text of the licence. No mark means: do not read.
3. MIT, BSD and Apache 2.0: may be read. GPL, LGPL, no licence, or a contract: not.
4. A search on the web can show pieces of GPL code. Go on, do not use them, do not write them down.

**While writing**

5. Write from your notes, not beside the open file. Take facts, not structure, names or comments.
6. An entry in `SOURCES.md` in the same change: file, version, licence as written, what was taken.
7. The file that uses facts says so in its head:

```fortran
! Facts from: Intel Kaby Lake PRM volume 6, "Execlists". i915 gt/intel_lrc.c (MIT), order of the saved registers.
```

8. If more than facts was taken over, such as a function translated from an MIT file, the complete notice of that file stands in ours:

```fortran
! Translated from Mesa src/nouveau/compiler/nak/qmd.rs at 2f8478c.
! Copyright © 2024 Collabora, Ltd.
! SPDX-License-Identifier: MIT, text in THIRD_PARTY_NOTICES.md
```

**Never**

9. Put firmware, manuals, tables of a manual or vendor tools into Git.
10. Take firmware, the driver of NVIDIA or a tool of the CUDA Toolkit apart.
11. Let a tool of the CUDA Toolkit translate or read programs of others for us.

**In addition for AI agents**

12. An agent does not open a GPL file even if a search leads to it, and says so in its report if it happened.
13. An agent that has a GPL text in its context does not write code for the same subject in this session.
14. A model may have seen GPL drivers during its training. This cannot be undone. So code of an agent for a driver names the source of each number. A number without a source is looked up in the manual or removed.
15. Large pieces that look like known drivers are compared with them before a release by a person who does not write our code.

## When only a GPL source has a fact

This can happen with a workaround or the start of a card. Then two separate roles:

| Role | Does | Does not |
|---|---|---|
| describer | reads the source. Writes in own words what the hardware needs: register, value, order, reason | write code for us, quote lines, keep names or structure |
| reviewer | checks that the description holds facts only | |
| writer | writes from the description | open the source, ask the describer about code |

- The description is stored with date, source and names of the roles.
- Two agents count as two roles only if they share no context and the writer cannot see the files of the describer.
- First ask whether an experiment on the hardware shows the same. That is better and free of all this.

This way is common practice and lowers the risk. It is no rule of law that makes everything safe.

## Vendor tools

- `nvdisasm` reads machine code and prints it as text. Mesa tests its compiler this way ([`nvdisasm_tests.rs`](https://gitlab.freedesktop.org/mesa/mesa/-/blob/main/src/nouveau/compiler/nak/nvdisasm_tests.rs)).
- We give it only bytes that fortback made. This is no taking apart of the SDK or of its output. The code is for GPUs of NVIDIA, as the contract demands.
- Finding out encodings by feeding it all patterns is something else and is not done.
- The contract also says: "You may not use the SDK in any manner that would cause it to become subject to an open source software license". So nothing of it enters a repository, and the test downloads nothing by itself.
- Without the tool every build and all other tests pass. The test with it is optional and runs on Linux.

## Patents

A separate and open risk. Copyright licences do not remove it.

- The MIT licence does not mention patents. Intel's manual says that it grants no licence to any rights.
- Khronos gives protection for patents through its contracts to those who sign and pass its tests ([adopters](https://www.khronos.org/conformance/adopters/)). We are not among them.
- Our practice: methods for drawing and compiling name a publication that is at least 20 years old, or are our own, as `fortgfx` does already. This lowers the risk and proves nothing.
- Nobody searches for patents by himself and writes the result into an issue. That is a matter for a lawyer.
