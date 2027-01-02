# Optimiser

Every procedure takes the same way from the [operations](ir.md) to machine code. There is no second path without optimisation.

```text
operations ── values ── edges ── copies, promotion ⇄ simplify, temporaries, branches ── loops, fixed_conditions, places, addresses ── vectors ── side_by_side ── counters ── registers ── machine_code ── A2
```

| File in `src` | Task |
| --- | --- |
| `values.f90` | operations of a stack become numbered values in blocks (SSA form). Procedures with up to 20 operations, 60 if they have neither branches nor calls, are read in place of their calls. A loop that begins with its test gets the test again at its end |
| `edges.f90` | reached blocks, blocks before each one, dominators, loops, fewer blocks, order of the blocks |
| `copies.f90` | a copy of up to 128 bytes from or to a local variable becomes loads and stores of its parts, such as the two of a complex number |
| `promotion.f90` | local variables, their components and parameters become values if their address only serves to load and store |
| `simplify.f90` | each value becomes simpler by the [rules](#rules), a constant, or an equal value or load in front of it. Unused values are gone |
| `simpler_values.f90` | the rules, written by `rules/write_rules.sh` |
| `value_facts.f90` | what rules and passes ask about a value: how many bits show it, whether it is 0 or 1 |
| `constant_results.f90` | operations whose operands are constants |
| `operands.f90` | the operands of any operation, and how often each value is used |
| `memory.f90` | which stores a load can see, by address and by `object`. Stores that a later one overwrites are gone |
| `branches.f90` | behind a branch its condition is a constant, a jump over a known condition leads directly to its target, stores to the same place at the end of all ways to a block become one, a choice between two whole numbers or between two loads from one object needs no jump, on x86-64 also the smaller or larger one of two real numbers, on ARM64 any of two. If one of them is what the round before has left, the jump stays, because a guess lets the next round begin earlier. If the program has just used the object, both loads take place and the condition chooses between the numbers, otherwise between the addresses |
| `tail_calls.f90` | a procedure that calls itself and then only returns begins again with a jump |
| `temporaries.f90` | small memory for the length of a statement becomes a local variable |
| `loops.f90` | loops of up to 16 rounds are written out if what stays of them is short, unless they call elementary functions and fill whole lanes, calculations and loads that stay the same stand in front of the loop, a load also from a later block if the first round reaches it before any way out and any call. Counters have the width of addresses |
| `fixed_conditions.f90` | a condition that stays the same during a loop is asked once in front, and each answer gets its own copy of the loop. So does the question whether the elements of the arrays in a nest of loops follow each other without gaps, and in a single loop for the elements that a short loop within it has left side by side |
| `places.f90` | a variable whose address is known elsewhere is a value during a loop, loaded in front and stored on each way out. Calls in the loop must not reach it |
| `addresses.f90` | the parts of an address that stay the same in a loop are added up in front of it |
| `strides.f90` | counter times a distance becomes a counter of its own if no address can multiply by this number |
| `joins.f90` | a division, root or function behind a join that one of the ways has already calculated is only calculated on the others |
| `vectors.f90` | several rounds of a loop at once with AVX2 or NEON, see below. It asks the next six one after the other |
| `flat_loops.f90` | an inner loop with branches becomes one block for `vectors.f90`: a condition chooses between numbers and says whether a store takes place. If the loop does not fit then, its branches come back |
| `vector_loops.f90` | which loops fit, and what each value is in a round: fixed, linear, a sum, the smallest or largest number so far, one per lane |
| `number_ranges.f90` | which numbers a whole number can be, and how many bits show it |
| `vector_lanes.f90` | how many bytes each number gets |
| `vector_steps.f90` | loads and stores whose places do not follow each other |
| `vector_places.f90` | which memory the rounds share, and what the program has to ask itself |
| `vector_code.f90` | the new loop |
| `side_by_side.f90` | up to eight rounds of an outer loop go through its inner loop together, if that loop waits for sums or other numbers it carries on. If neighbouring rounds read and write neighbouring numbers, they become the lanes of registers, several registers at once, then one, then pairs of rounds. Each round keeps its order. With six or more sums side by side their products are fused, as no sum waits for another any more. The stores of the outer loop have to be separate from all loads in front of them |
| `bundles.f90` | equal operations of one block become one with two or four lanes, see below |
| `register_calls.f90` | the first six parameters are values from the start, if the procedure only loads them. Functions with a form for one number get it in a register for real numbers, sine and cosine of the same number come from one call. A procedure marked with `n = -5` gets its own numbers there |
| `counters.f90` | one counter for the rounds and all addresses of a loop |
| `two_results.f90` | two long calculations of which bits choose one, such as the series of sine and cosine: a single number branches to one of them |
| `real_bits.f90` | operations on the bits of real numbers, and a whole number from them that becomes a real, stay in the registers for real numbers |
| `fixed_data.f90` | loads from tables that no program changes are numbers |
| `real_arithmetic.f90` | sums, products, quotients and comparisons of real constants, rounded as the processor does |
| `processor.f90` | what the processor of the program has, set by the front end, and its registers |
| `fused.f90` | a product that only sums use becomes one instruction with each of them, with one rounding (FMA), if the processor has it. It stays rounded if one of these sums depends on another, as in `y = a + p`, `rest = (a - y) + p`. `0 + x*y` is always one instruction, because its result is the same |
| `long_blocks.f90` | in a long block with more real numbers than registers, a number that is needed soon and much later becomes two |
| `registers.f90` | time in which each value is alive, one place for the values that a phi joins, registers by use for the time they are needed |
| `code_layout.f90` | where jumps lead and the order of the moves at the end of a block, for every processor |
| `machine_code.f90` | instructions of x86-64 as bytes |
| `arm64_code.f90`, `arm64_lanes.f90`, `arm64_instructions.f90` | the same for ARM64, see below |
| `arm64_addresses.f90` | sums of a base and a distance and real constants in front of loops, only for ARM64 |
| `instructions.f90`, `wide_code.f90` | the bytes of single instructions, those of AVX2 for `vectors.f90` |
| `a2_lines.f90` | labels and addresses in the language of A2 |
| `optimiser.f90` | the order of the passes |

## Rules

Which operations can be simpler stands in [`rules/src/rules_of_values.f90`](../rules/src/rules_of_values.f90), as Fortran expressions with operators of
their own:

```fortran
(x + a) + b .to. x + (a + b) .when. whole(to) .and. calm(a) .and. calm(b)
ieor(compare(r, x, y, old), 1) .to. compare(opposite(r), x, y, old) .when. whole(old)
```

`x`, `y`, `z` are any values, `a`, `b` constants, `to` is the type of the result. Of several rules that fit, the first one counts. Operands are simple
already. A constant stands second where the order is free, and each rule also counts for exchanged operands.

`rules/write_rules.sh` runs this as a program. It sorts the rules by operation, puts equal questions together and writes `src/simpler_values.f90`, so the
compiler has nested questions and no table to interpret. A rule that an earlier one always hides is an error. A new word such as `calm` stands in
`words_of_rules.f90` with the function of `value_facts.f90` behind it. `test/simpler_values.f90` calculates expressions of all whole types with edge
constants before and after the rules.

## Data

All values stand in arrays by their number, `code_of(v)`, `type_of(v)`, `x_of(v)`, all blocks in arrays by theirs. The arrays are
used again for the next procedure. An element of a growing array is never passed to a procedure that can grow it.

## Processes

`a2_output.f90` gives each procedure of a long program to the next of at most eight processes, which are copies of the first one (`workers.F90`). They
begin with the tables that all procedures share and give back texts. These follow each other in the order of the procedures, and labels count within
a procedure (`5.2` is label 5 of the second one), so the output does not depend on the number of processes. Module variables need no care. Threads
would need each of them on its own, which took more than half of the processor time on macOS.

`free_processors.F90` tells how many of them may run beside the first one. Under `make -j` each takes a byte from the jobserver, which is a pipe, and
gives it back. Under other builds, and alone, the compiler takes only processors that are idle. A full build with ninja then needs 12 % less time than
with eight processes for each long file.

## Integers in registers

| Type | In the register |
| --- | --- |
| 8 and 16 bits | the number with 32 bits, the upper half of the register has no meaning |
| 32 bits | the lower half, the upper one has no meaning |
| 64 bits, addresses | the whole register |

Parameters and results of calls have 64 bits, each with the sign of its type.

## Calls

| | x86-64 | ARM64 |
| --- | --- | --- |
| arguments 1 to 6, also real ones | `r8 r9 r10 r11 rsi rdi` | `x19 x20 x21 x22 x3 x4` |
| the others | `[rsp + 48]` and above | `[x28 + 48]` and above |
| result | `r8`, real `xmm0` | `x19`, real `d0` |
| address of the procedure, if it is a value | `rcx` | `x1` |

- **Places:** the caller keeps the 48 bytes at `rsp` free, and more for further arguments. A procedure stores an argument there if it needs its address, has too few registers, or looks for a variable number of them.
- **Stack:** `rsp` is a multiple of 16 at each call, as C expects it. The room for arguments belongs to the frame, so a call does not move it.
- **Without a frame:** a procedure that calls nothing and needs no memory has none.
- **Assembly:** a routine in A2 finds its first four arguments in `t0` to `t3`. If it calls a procedure with arguments, it reserves the 48 bytes.

## Registers

| Register | Use |
| --- | --- |
| `rax rcx xmm0 xmm1` | within one operation |
| `rdx` | values. Divisions, memory copies, calls and the other operations that `leaves_spare` does not list change it |
| `rbx rbp r12 r13` | values that live across calls. A procedure that uses them saves them, and so does assembly |
| `rsi rdi r8` to `r11`, `xmm2` to `xmm15` | values. A call changes them. In a procedure with vectors, `xmm15` serves within one operation |
| `r14` | distance to the data in memory. In an object file, where the linker knows the data, one more register for values, which a call keeps |
| `r15` | frame |

A value that is needed behind a call gets a copy for each loop without calls, in front of it if it comes from outside, behind it if
the loop gives it. So it has a register in the loop. This also holds for a value that a phi joins with such a value.

A real constant needs no register. It stands behind the code of the procedure, where an instruction reads it. An instruction also reads its last
operand from memory if this value has no register. A result that the operation before has just put there is still in a register, and is taken
from it.

A value without a register can still have one during a loop: one that no value of the loop needs. It is loaded in front of the loop and,
if the loop changes it, stored on each way out (`stay_in_loops`).

A number in all lanes needs its register least, because most instructions read it from memory as fast. So its use counts a quarter.

A comparison whose answer up to three branches and choices of its block need is made in front of each of them. This costs less than
the answer as a number.

If each register has a value there, it takes that of a value which the loop neither uses nor changes (`find_host`). This one goes to
memory in front of the loop and comes back on each way out. Each of these ways must lead to a block that only the loop reaches.

An innermost loop on x86-64 that would cross a border of 64 bytes begins at such a border if it then lies in fewer blocks of 64 bytes. The
assembler of the front end finds the place between the lines `.loop` and `.again`. On ARM64 an innermost loop begins at a multiple of 16 bytes.
On an M3 this takes a quarter of the time from a program with short loops, and 32 or 64 bytes bring no more.

Blocks of memory from 256 bytes on move with 64 bytes at once if the procedure allows `vectors` and the processor has AVX2, to
addresses that are multiples of 32.

A value that finds no free register takes that of others if together they are used less often than itself. How often a block runs
follows from its place: a loop eight times, each way of a branch equally often. Another value that finds a free register elsewhere
moves there and costs nothing.

A `switch` with at least five cases, of whose numbers from the first to the last at least a third have a case, jumps by a list
of distances, on ARM64 into a list of jumps. Others, and the parts of a larger one, are found by comparisons, which halve the cases.

Among registers that suit a value equally well, the one that others already have in the same blocks comes first. So values with a
short life share few registers. A result goes on in the register of an operand that ends there.

The frame has the saved registers first, then the values without a register, then the variables. So the distances to these values
are short: one byte on x86-64, one instruction on ARM64.

## Functions inserted late

A pure function that is always inserted (`pure` with -4, see [ir.md](ir.md)), such as `exp` or `erf` of fortrt, stays a call until the values of its procedure
are stable. So two calls with the same number become one, a call moves in front of a loop, and `joins.f90` calculates it only on the ways of a
branch that do not have it yet. Then `expand_calls` opens the block at each call and reads the function there, and the
passes up to `loops` run once more. Equal results would be hard to find in the operations themselves, which can have branches.

## Calls of unknown procedures

`candidate` names the procedures that a call through an address can reach. If the bodies are short, comparisons with their addresses
lead to copies of them. The address comes from the type of an object. This type stays the same while a procedure has the object as an
argument that is neither allocatable nor a pointer, so the comparison moves in front of the loop.

A loop is copied up to 400 values long, and a procedure grows by at most 1500 values.

## Vectors

A loop that counts its rounds gets a second one in front, which handles as many elements at once as fit into 32 bytes.
The loop as it was does the rest, and all rounds if one of the questions in front is answered with no: does the processor have AVX2,
does no store meet memory that another access reads or writes in the same step, and does an address with a distance known only at
run time move by one element.

- **Dependences:** `object`, equal bases with known distances and named variables answer most questions. Two counters with the same
  base, step and beginning are one, as in `u = u + a*p` with whole arrays. A load finds what its own round has stored. Up to 6 pairs of places
  are compared at run time.
- **Lanes:** from the results back to the loads, each value gets as few bytes as its users need. Either only its low bits count, or
  its range fits. `iand(x, 255)*77/256` needs lanes of 16 bits, although the program calculates with 32.
- No lane is narrower than the widest one that the loop needs, because the number of rounds at once stays the same and each change of width costs an instruction.
- A loop with at least 8 operations on whole numbers does its last rounds in one more round under a mask (`vpmaskmovd`). A masked store takes 12 cycles on Zen 3. The original loop then only runs if a question in front is answered with no.
- **Unrolled loops:** a loop with up to 12 operations and no division, root, function or table gets a third one in front, which does 2 or 4 of its
  rounds in one. Each copy has its own sums, so the next product need not wait for the last addition, and all copies use the address of the first one with other
  distances. On x86-64 only loops without a store, because Zen 3 is slower with several stores in a round (0.088 instead of 0.067 ns for each number of `y = y + a*x`). It leaves at least one round of the second loop, so the way out stays the same.
- **Branches:** both ways of a branch are calculated in every round if they have no division, root or call and all their loads are
  from memory that is there. What every round does anyway can be anything. A store on one way gets a mask (AVX2, numbers of 4 or 8 bytes), or the old value if another store to
  the same place always takes place. A choice between two truths is one between masks.
- **Tables:** a load of 8 bytes whose place comes from a lane, as in `t(iand(j, 127))` or `a(p(i))`, takes one load for each lane, if the
  loop has at least 6 other operations for it. Two neighbouring numbers from the same places are loaded as pairs and sorted into two registers.
- **Steps:** places of `f64` with a fixed step other than one element, as in `a(2*i)`, `a(n - i)` or the parts of complex numbers. For a step of two elements
  two loads are sorted into the even and the odd places, and a second load of the other places uses the same two. On x86-64 the
  lanes then hold the rounds 0, 2, 1, 3, which saves the exchange of the halves. Step -1 turns the lanes round, other steps take one load or store for
  each lane, or one for both parts of a complex number. Any two neighbours such as `u(2*i)` and `u(2*i+1)` also share one, if what stands between
  them uses other memory in every round. A step only known at run time, as in `w(k*n)`, needs no question in front: each round has its own address.
  A store with such a step must be distinct from all other accesses. The loop has to need at most 0.7 times the instructions of single rounds, on
  ARM64 0.85 times.
- **Rows:** a step behind which `distant` stands is hardly ever one element, so the loop gets the form for steps and no question whether it is one.
- **Sums behind the loop:** if only whole sums are used behind it, no round is left for the original loop. A block behind both loops takes each sum from the one that
  ran last. All other loops leave at least one round, which gives the last value of everything. A loop with branches does so as well, because its original form returns.
- **Counters with a step from run time:** `strides.f90` gives `w(k*n)`, `w(2*k*n)` and `w(3*k*n)` one counter that grows by `n` elements. In innermost loops
  an index of 32 bits such as `k*n + 1` is calculated with 64 for this.
- **In front of outer loops:** what stays the same around a loop with lanes moves out once more behind `make_vectors`, but no loads, because those of the
  new loops have no known state of the memory, and nothing with more than 16 bytes, because `vzeroupper` behind the inner loop would clear it.
- **Complex numbers on x86-64:** if a loop only has complex numbers and more loads and stores than products, its new form is two rounds side by side as single operations. A real number may multiply both parts, as in `c(i) = c(i) + a(i)*z`. `bundles.f90` joins them, so each register holds two whole numbers and no shuffle separates their parts. Both stores of a number stand side by side in the order of the rounds.
- **Divisions by constants:** of numbers with 32 bits, as products with 64. AVX2 has no shift by 64 bits that keeps the sign, so two more operations put it back.
- **Signs:** a narrow value widens by its own type up to the width of this type, and beyond it as the operation reads it.
- **Constants:** on x86-64, a number in all lanes stands 32 bytes long behind the procedure, as an operand from memory or, in a loop, in a register.
- **Operations:** loads, stores, sums, products, shifts by constants, logic, comparisons, `c_select`, conversions, square roots.
  Sums over the rounds only with whole numbers, because the order changes the result of real ones. For these the terms come from
  lanes and are added one after the other, if a round has at least 3 operations for each term. A division, a root and a function
  count as 4.

While the upper halves of the registers are in use, single real numbers get the AVX forms of their instructions as well. The older
forms keep the upper half, which costs up to 250 cycles each on Zen 3.

## Bundles

Outside of loops over elements, equal operations on `f64` often stand side by side: real and imaginary part, the components of a state, the same function of two
numbers. With `has_avx2` or on ARM64, `bundles.f90` puts two of them into one register of 16 bytes.

- **Beginning:** two stores to neighbouring places, then two quotients, two roots or two calls of one function that has a form for several numbers.
- **Growth:** the operands are taken in as long as they are equal operations. A sum beside a difference becomes `vaddsubpd` or `vfmaddsub`. Neighbouring loads are one load, also in reverse order.
- **Multiples:** `x*c` beside `x*d` or `x` becomes `(x, x)*(c, d)`. With four lanes one instruction fills them with `x`, or with two neighbouring numbers, each twice. `-x` is such a multiple, and if only signs change, `xorpd` does it.
- **Stores apart:** two rounds of a loop can store at places that are not neighbours, as `c(4*k)`. They share a register of 32 bytes, and each stores its half.
- **Exchanged parts:** if an operand has its two lanes in the other order, as in `a - i*b`, the operation is done in this order and its result turned once.
- **Gain:** each pair saves one instruction, a quotient, a root or a call saves more. Two single values joined, two lanes exchanged and a lane that is needed alone cost one each. Without a gain nothing changes.
- **Rounding:** of the two products in each part of a complex product, the front end marks the one that is rounded on its own. Operations with and without the mark never share a register, so lanes, bundles and single numbers give the same bits.
- **Loops:** numbers in all lanes that stay the same stand in front of the loop.
- **Order:** the block is written again. Accesses to memory keep their order unless `are_apart` shows that they do not meet. If a bundle would need itself, it is not made.
- **Four lanes:** with AVX2, a second round joins bundles to 32 bytes by the same rules. Before a call and behind the last use of 32 bytes, `vzeroupper` clears the upper halves, because single operations of older code wait for them.

Sine and cosine of the same number are joined before, and equal calls of functions without effects are one call.

## Functions in place of calls

A front end can name functions that always stand in place of their calls (`o_pure NAME, -4`), such as short series for `exp` or `sin`.
Loops and bundles take it in lanes. Its last operation is a call `rare(y, is_rare, x)`, marked with
`o_pure STUB, -3`. The value `c_rare` stands for it: `y`, or in the lanes where `is_rare` holds what the exact function gives for `x`.

- **Code:** one test and a jump behind the procedure, where `STUB` is called. It keeps all registers, so no value moves for it.
- **`STUB` on x86-64:** `eax` has one bit for each lane that is rare, `ymm0` the arguments, `ymm1` the results.
- **`STUB` on ARM64:** bit 0 of `x0` and one in every 64/lanes bits above it, arguments in `v0`, results in `v1`.
- **Second argument:** the front end passes it as `y` where `is_rare` holds, so that `STUB` finds it in the place of the result.
- **Exact sums:** `one_rounding` asks for FMA where a formula needs what a product lost in its rounding.
- **Length:** when a short loop is written out, the function counts as one operation, as its call did. It is known by `c_rare` and by loads from its tables.

## Processors

| `processor` | Effect |
| --- | --- |
| nothing set | SSE2 for single numbers. Loops ask at run time for AVX2 |
| `has_avx2` | no question at run time, and the AVX forms with three operands for all real numbers |
| `is_arm64` | machine code for ARM64 instead of x86-64 |
| `has_fma` | `x*y + z`, `x*y - z` and `z - x*y` with one rounding, unless `rounded` stands behind the product, a sum or difference if `y` is -1, in single numbers and in vectors |
| `rounds_products` | a product keeps its own rounding also with `has_fma`. Only `one_rounding` asks for one rounding of both |
| `has_free_sums` | sums marked with `any_order` are added in lanes, also if `+` and `-` are mixed |
| `inverts_divisors` | `x/y` becomes `x*(1/y)` if `y` is a constant or stays the same in a loop |

`has_fma`, `has_free_sums` and `inverts_divisors` change the last digits of results, so a front end sets them only if its options allow that.

### ARM64

The passes are the same. `arm64_instructions.f90` gives each number its register:

| Register | Use |
| --- | --- |
| `x0 x1 x2 d0 d1` | within one operation, as `rax rcx rdx xmm0 xmm1` |
| `x9 x15 x16 x17 d28` to `d31` | within one instruction of A2, an address, a number |
| `x23 x24 x27 x29` | values that live across calls |
| `x3` to `x8`, `x10` to `x14`, `x19` to `x22`, `d2` to `d27` | values. A call changes them |
| `x25 x26 x28` | distance to the data, frame, stack pointer. A2 calls the first two `t6` and `t7` |

- **Vectors:** NEON with 16 bytes (`arm64_lanes.f90`). Every ARM64 has it, so no loop asks for the processor. There are no accesses under a mask, so the loop as it was does the last rounds.
- **Bundles:** as with `has_avx2`.
- **Complex products:** the product with turned parts and the sum become one `fcmla`, and the product in front multiplies by one lane of the loaded number (`fused.f90`). Loops with only complex numbers stay with bundles.
- **Addresses:** an access has an index or a distance. In a loop, `arm64_addresses.f90` puts `base + distance` in front of it.
- **Object files:** constants stand behind the procedure and a conditional jump is one instruction, if the procedure is short enough for a distance of 1 MB.

Not used yet: addresses that change with the access, pairs of loads and stores. A load or number that x86-64 has within an operation gets an
instruction of its own.

## What a front end has to give

`vectors NAME` allows vectors in its procedure. `NAME` returns 2 in `rax` if the processor has AVX2 and the system keeps its
registers, otherwise 1, and changes no other register. ARM64 does not call it. Without the operation no instruction beyond SSE2 is used.


`variable n bytes` begins the life of local memory from byte n on. Behind it, `local n` means this variable. `shared n bytes` does the
same for a variable that inner procedures use. They get the address of byte 0 of the local memory, where no variable stands, and
while this address is used the shared variables stay in memory. All others can be in registers. If an inner procedure is read in place
of its call, its accesses find the variables of the host again. A procedure that calls `save_place` (setjmp) keeps all its variables
in memory.

What `object` says about an address stays known when the address is stored in a local variable, if all stores there say the same.

`fence` stands in front of each access to a `volatile` variable. A `local` directly behind it stays in memory. Without `fence`, a load from the same place gives the value of an earlier
load or store if no call and no store that could reach this place stands between them.

The sum of a 32-bit integer with sign and a small number does not leave its range, as in Fortran and C.
