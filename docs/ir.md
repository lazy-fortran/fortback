# Intermediate representation

One list of operations, produced from Fortran and from C, read by every output. As text it has one operation per line, `!` starts a comment.
[ir.f90](ir.f90) holds the table of all operations, [ir_text.f90](ir_text.f90) reads and writes the text.

```text
data x 4                     ! int x = 5; int next(int n) { return x + n; }
constant i32 5
end_data
procedure next 0
address x 0
load i32
parameter 0
load i32
add i32
return i32
end_procedure
```

Operations take their operands from a stack of values and put the result there. The first operand is put there first.

**Types:** `i8 i16 i32 i64 u8 u16 u32 u64 f32 f64`. An address is a `u64`. A value on the stack is always a number of its type: after `add u8`,
255 + 1 is 0. Constants of `f32` and `f64` are written as the integer with the same bits, those of `u64` from 2^63 as negative numbers.

| Operation | Operands | Result |
|---|---|---|
| `constant T n` | | n |
| `address NAME n`, `procedure_address NAME` | | address of data + n, of a procedure |
| `local n`, `parameter k` | | address of byte n of the local memory, of parameter k = 0, 1, ... |
| `load T` | address | value |
| `store T`, `assign T` | address, value | none, the value |
| `duplicate`, `discard` | value | value twice, none |
| `add subtract multiply divide remainder` `T` | a, b | rounded toward zero for integers. The smallest integer divided by -1 has no defined result |
| `and or xor shift_left shift_right` `T` | a, b | integers. `shift_right` keeps the sign of signed types |
| `negate T` | a | -a |
| `square_root T` | a | real types |
| `leading_zeros T` | a | `i64` or `u64`: zeros in front of the highest bit that is 1, 64 for a = 0 |
| `multiply_high u64` | a, b | the upper 64 bits of the product with 128 bits |
| `equal not_equal less less_equal greater greater_equal` `T` | a, b | `i32` 1 or 0 |
| `convert T U` | value of type T | the same as type U |
| `call NAME n T`, `call_address n T` | n values, then the address | value of type T, none without T |
| `return T` | value, none without T | |
| `copy_memory` | to, from, number of bytes | lowest byte first, in pieces of up to 32 bytes |
| `clear_memory` | address, number of bytes | |
| `mark NAME n`, `release NAME` | none, the value of `mark` | place in the memory for temporaries, everything taken since then is free. n = 1: only `take` takes memory in between |
| `take NAME` | number of bytes | address of new memory, `i64`. NAME is in all three the procedure that does it at run time |
| `round d` | | the number of this round in direction d = 0, 1 or 2, `i32` from 0. A procedure with it is a kernel: its body is one round, and all rounds can run in any order or at the same time, with the same parameters. Only the outputs for [Intel graphics](eu.md) and [NVIDIA cards](nv.md) have it |
| `quick` | | the `divide` or `square_root` of real numbers behind it may differ in its last bits. Only NVIDIA |
| `absolute T`, `round_down T` | a | real types: \|a\|, the largest whole number that is not greater than a. Only NVIDIA |
| `smaller T`, `larger T` | a, b | a if it is smaller or larger than b, otherwise b, also for equal numbers and if one is not a number. NVIDIA gives the other one then, and has both only for real types |
| `choose T` | a, b, condition `i32` | a if the condition is not 0, otherwise b. Both are calculated. Only NVIDIA |
| `stage n` | | this procedure calculates a corner of a triangle (n = 1) or the colour of a point (n = 2). For a corner, `round 0` is its number and `round 1` that of the copy. Only NVIDIA, as the next four |
| `input T n` | | number n of a corner, or number n that the corners of a triangle gave to a point between them, in perspective. n = -4 and -3: the place of a point on the screen in x and y, -2: its depth |
| `flat_input T n` | | number n that one corner gave for the whole triangle |
| `output T n` | value | number n for the points, or n = 0 to 3 of a colour. n = -4 to -1: the place x, y, z, w of a corner |
| `sample n` | u, v, number of the image `i32` | four `f32` from byte n of the local memory on: the image at this place, as its table says |
| `nest n` | | this procedure stands inside n others, in front of `object` see below |
| `elsewhere` | | first operation of a procedure whose code stands in another object file. It gets no code here and only serves to be read in place of its calls |
| `fence` | | loads behind it read memory again |
| `any_order` | | the `add` or `subtract` of real numbers behind it belongs to a sum whose terms can be added in any order. In front of `smaller` or `larger`: the numbers can be compared in any order |
| `waits` | | as `rounded`, but only for speed: the sum behind it waits for its last value. If enough such sums run side by side, they may take their products in |
| `rounded` | | the product in front of it keeps its own rounding, also if a sum follows |
| `distant` | | the `load` in front of it gives a number of bytes that is rarely the size of an element, as between two rows of a matrix |
| `one_rounding` | | the product and the `add` or `subtract` behind it, whose second operand it is, get one rounding. Only for processors with FMA |
| `pure NAME n` | | the function of the call behind it depends only on its operands and changes no memory. `NAME` does the same for `n` numbers at once, in `ymm0`, `ymm1` and `ymm0`, or for `n = 1` in the lowest lane of `xmm0`, `xmm1` and `xmm0`. `n = -1` and `n = -2`: `NAME` gives this function in `xmm0` or `xmm1` and at the same time its partner, the function with the other of the two numbers, such as sine and cosine. Several lines can stand in front of one call. `n = 0`: there is none. `n = -3`: the function is its first operand, or `NAME` of the third one if the second one is not 0. `NAME` changes no register. `n = -4`: the operations of the function always replace its call. `n = -5` stands inside a procedure and names the procedure itself: on x86-64 it gets its numbers in `xmm0` and `xmm1` and returns the result in `xmm0` |
| `spares n` | | the call behind it keeps no address of an argument after it has returned. `n = 1`: it also changes no descriptor of an argument. `n = 2`: of all objects it changes only those that `changes` lines between the two name, and local memory whose address it gets |
| `changes o` | | the call can change the object o of this procedure, with the numbers of `object` |
| `candidate NAME n T` | | in front of `call_address n T`: its address can be that of `NAME`. A comparison then leads to a direct call. Several lines can stand there, and other addresses stay possible |
| `vectors NAME` | | loops of this procedure can use AVX2 if the procedure `NAME` returns 2, see [optimiser](optimiser.md) |
| `object k n` | address | the same address. It belongs to object k of this procedure, and n bytes exist behind it. 0: not known. n < 0: -n bytes exist if the program uses any of them |

**Objects:** as long as a procedure runs, memory that changes belongs to one object only, which Fortran guarantees for variables,
arguments and allocatable components. The number is 4 i + kind:

| Kind | Object |
|---|---|
| 0 | variable i, or an allocatable component i of any variable. Components have negative numbers, which mean the same in every procedure |
| 1 | the descriptor of variable i. Number 1 itself adds to an address that some descriptor stands there, so no store of a real number changes it |
| 2 | as kind 0, but a pointer can reach it. Number 2 itself is everything that a pointer reaches |
| 3 | as kind 1, but no call changes the descriptor while the procedure runs. Number 3 itself is memory that never changes. With n > 0 all places that the program calculates from this address are in it, so it can be loaded before the program asks for it |

`nest n` says that a procedure stands inside n others, as contained procedures do. In front of `object`, it says so of the procedure that
has the variable. All procedures between the two then count the variable as one of their objects, with the same number.

An address without `object` can belong to anything. Where memory passes from one object to another, as in `move_alloc`, stands a `fence`.

**Parameters:** the first parameter is the last value before the call. Each has a place of 8 bytes, one behind the other, so a procedure with a
variable number of them finds them all through the address of one. The first six come in registers, see [the optimiser](optimiser.md#calls).

**Control:** `block`, `loop` and `if T` ... `else` ... `end` stand inside each other as in WebAssembly. `if` takes an `i32`. With a type, both parts leave a
value. `branch n` leaves the n-th block around it, from 0, or starts it again if it is a loop. `branch_if n` does so if its `i32` is not 0. For C there
are also `label l`, `jump l`, and `switch n` with `case NUMBER l` in the n lines behind it, in the order of the numbers. Without a fitting case the
next operation follows. A label stands where no value is on the stack.

**Processor:** the line `target aarch64` in front of all operations leads to machine code for ARM64, `target x86_64` or no such line to code for x86-64.

**Units:** `procedure NAME n` ... `end_procedure` with n bytes of local memory. `variable n b` within it: from here on the b bytes from n are
a new local variable, see [optimiser.md](optimiser.md). `shared n b` is the same for a variable that inner procedures reach through the address of byte 0.
`data NAME n` ... `end_data` at a multiple of n, containing `constant`,
`zeros n` and addresses. `fixed` as its first line says that no program changes it, so a load can become the number that stands there.

## Output for A2

[a2_output.f90](../src/a2_output.f90) writes the language of [A2](https://github.com/lazy-fortran/fortseed/blob/main/docs/assembly.md), so A2 resolves all names and no
linker is needed. [program_start.a2](program_start.a2) stands in front of it and calls the procedure `start`. `ir_to_a2` translates the text form.

## Output for WebAssembly

[module_output.f90](module_output.f90) writes a module for the interface in [webassembly](https://github.com/lazy-fortran/ffc/tree/main/webassembly) of ffc.
`ir_to_module` translates the text form. The stack of values and the blocks are those of the intermediate representation.

| Part | In the module |
|---|---|
| integers up to 32 bits, larger ones, real numbers | `i32`, `i64`, `f32` and `f64` |
| addresses | `i64` with sizes as on Linux, shortened to 32 bits for each load and store |
| local memory and parameters | in memory, on a stack below `sp` |
| procedures | one type for all: no parameters, an `i64` as result. A call through an address of another type works as on a processor |
| `linux`, if the program calls it without having it | the import `linux` of FortOS, a number and six arguments, all `i64`. The module then offers `handle(procedure, signal)`, by which the system calls a handler |
| addresses of procedures | numbers from 2 on, because signals use 0 and 1 |
| labels, `jump`, `switch` | the smallest block around all jumps to its labels becomes a loop with a table of its parts. This includes jumps into loops |
| `save_place`, `restore_place` for `setjmp`, `longjmp` | an exception of WebAssembly 3.0, which the procedure with the place receives. Only modules that use them need a browser with it: Chrome 137, Firefox 131, Safari 18.4, Node 24.15 |

Data take at most 15 MB, so that the stack keeps at least 1 MB.

`make test` builds the compiler from the seed and with gfortran, which have to write the same, and compares about 1,000 random operations and
60 expressions with values computed in Python, as machine code and as modules run by Node. The [C mode](c.md) has tests of its own.
