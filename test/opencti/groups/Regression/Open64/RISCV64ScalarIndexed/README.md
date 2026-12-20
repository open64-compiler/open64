# RV64 scalar indexed updates and conditional stores at `-O0`

The OpenCTI unit `Regression/Open64/RISCV64ScalarIndexed` exercises the
scalar C statement `dest[i] += src[indices[i]]` on RV64GC. Ten sources
use the update unconditionally and ten guard it with `if (cond[i])`.
The index arrays vary in signedness and element width. These 20 sources
run with LP64D. The original vectorization scans and RVV profiles
remain deferred.

Ten more GCC sources run the full `gather_load_run-{1..10}.c` programs
on LP64 and LP64D. Each main initializes local arrays, computes indices
through a cast to the element type, calls the included kernels and
checks 128 elements for each of eleven types. The freestanding
`array-assert.h` keeps every assertion active. Both compilers build the
original main and use the same test entry point. The `array-round`
control checks signed and unsigned conversion through half, including
ties in both directions, with and without a store and reload.

Another 22 complete scalar programs exercise initialized local half arrays
on both ABIs. The ten `mask_gather_load_run-{1..10}.c` programs use
`{0}` and check updated and untouched elements in separate branches.
The twelve `ternop_run_zvfh-{1..12}.c` programs use empty initializer
lists and check products with addition or subtraction. They use GNU C99
for their inline memory barriers. Both families use RV64GC at `-O0`.
The original vector profiles, fast math and instruction scans stay deferred.

The `array-init` control reads every element of empty, zero and partial
initializers before overwriting storage and calling the same function
again. It distinguishes a sum of 2049 in single precision from the
explicit half cast that rounds it to 2048. The freestanding entry point
provides byte filling and exits with failure if the program calls `abort`.

Nineteen more GCC programs run the original conditional arithmetic checks
on LP64 and LP64D. They include `cond_arith_run-{1,3,5,7,8,9,10}.c`,
`cond_fma_fnma_run-{1..6}.c` and `cond_fms_fnms_run-{1..6}.c`. The test
follows each half kernel call into the caller's verification loop, from
`U4CSELECT` through a two-byte local store and reload to the F4 comparison.
Both compilers use GNU C99 for the memory barriers. These are scalar
RV64GC executions. The vector and optimization directives remain deferred.

`local-choice` passes a null pointer to the unselected arm and checks
the index increments in both arms. It distinguishes rounding 2049 to
2048 before arithmetic from rounding only the final result. It also
checks that a conversion helper's return is protected while the caller
sets up earlier arguments on the same register bank.

Twelve more GCC files pass a half scalar by value to an array loop.
The eight variable-length files share four templates in `binop`. The
four files in `vls` use ordinary C loops with fixed bounds. All twelve
run on LP64 and LP64D. The original fast-math and no-fast-math wrappers
share the same scalar options here. The GCC caller checks payloads for
addition, subtraction, multiplication and division at twelve lengths
from 1 to 2048. The variable-length cases also check zero iterations.
These tests cover scalar arithmetic only.

Ten GCC sources select a half value using `<`, `>`, `<=` or `>=`.
Two use variable bounds and eight use fixed bounds. Each runs on both
ABIs. The caller checks the selected operand's exact bits for signed
zeros, subnormals, infinities, adjacent values and distinct NaNs. A
strict comparison chooses the right operand on a tie. Every unordered
comparison in these loops chooses the right operand. The two additional
`choice-lazy` checks exercise equality, inequality and branch-local
increments with a null pointer on the unselected side.

Nineteen GCC sources use arithmetic in a conditional arm. Seven cover
addition, subtraction, multiplication and division. Twelve combine
a product with addition or subtraction and vary the fallback operand.
Run each as unmodified scalar C on RV64GC with LP64 and LP64D. The
upstream RV32 vector profiles and instruction scans remain deferred.
These runs check separate scalar operations with exact inputs and make
no claim about fused arithmetic. The two `conditional-lazy` checks
compare integer, float, double and half selection, exercise signed
zeros and NaN predicates, and check branch-local effects and rounding.

Ten GCC sources call `__builtin_fminf16` or `__builtin_fmaxf16` directly
or in a conditional arm. Both ABIs use scalar F4 min/max in WHIRL.
The two array loops test all 289 pairs of 17 binary16 encodings.
Eight conditional loops exercise three exact integer limits and both
outcomes. The caller checks bits independently, including the sign of
zero, a single quiet NaN and a pair of NaNs. For the GCC 14.3 reference
only, Clang supplies the external half math definitions. The Open64
object must use scalar instructions with no math call relocations.
Two `minmax-lazy` checks pass a null pointer for the unselected arm and
check that only the selected volatile read advances its index.

Ten GCC sources cast half array elements to signed and unsigned integers.
Each ABI exercises all 95 half loops across four destination widths.
The generated `cast-cases.h` lists the routines and their trip counts.
Checks cover truncation toward zero, guard elements, fixed and variable
bounds, both kinds of fallback and a null source in an unselected arm.
Only the scalar loops run. Vectorization directives remain deferred.

Twelve GCC sources call `ceil`, `floor`, `rint`, `round`, `roundeven` and
`trunc` through their typed builtins. Per ABI the caller checks 78 half,
66 float and 60 double loops, including zero trips for variable bounds.
Inspect `rounding-cases.h` for the full list. Check the named calls and
store widths in WHIRL, assembly and ELF relocations. Both objects link
with the same Clang-built test callees in `rounding-library.c`. The GCC
caller compares result bits with independent tables for all five rounding
modes. This tests the call ABI and value transport. Application links need
the corresponding math symbols. Libm exception flags and signaling NaNs
are outside this test.

Another 15 GCC sources exercise `lrintf16`, `llrintf16`, `lroundf16`,
`llroundf16` and `nearbyintf16`. Eight have variable bounds and seven
instantiate fixed counts. The four filenames containing `rv32` run
as scalar C under RV64GC, with 64-bit `long`. The suite checks 80 half,
11 float and 10 double loops per ABI, plus five independent by-value
returns in `direct-*.c`. Each call must use the typed symbol in both
ELF objects. The integer calls take a half and return a signed XLEN
value. Only finite inputs are checked for these calls. The caller
checks ties away from zero for the round family and all five dynamic
rounding modes for the rint family and nearbyint. The test callees
provide the symbols for both executables. No vector code is required.

Fourteen additional sources exercise scalar sign copy, absolute value and
square root, including conditional and product expressions. Each ABI checks
81 half loops listed in `math-cases.h`. The GCC caller compares output bits
and guard elements independently for the two compiled objects. The test
callees in `math-library.c` provide the external symbols for both links.
The inputs include signed zero, distinct multiply operands and exact roots.
These checks cover scalar calls and result transport. They do not certify a
production math library, arbitrary root rounding or exception flags.

The two `half-update` checks use LP64 and LP64D to exercise scalar binary16
addition, subtraction, multiplication, division and single evaluation of
an indexed destination. Each positive check runs the same GCC caller against the
Open64 and GCC implementations in separate freestanding QEMU executables.

Another 27 GCC sources exercise converted half operands on both ABIs.
Twenty run their original mains, including conditional arithmetic,
width conversions, unary operations and comparisons with integers.
Seven of the programs include kernels that also have independent
compile tests. For those seven kernel tests, `operand-driver.c` drives
all 30 half specializations with both predicate outcomes. For minimum
and maximum it also checks both operand orders and equal inputs after
the upstream main. The original assertions compare the result with
a relational expression and can miss an incorrect answer.

The conditional programs retain their GNU C99 memory barriers. The
seven assertion programs use C99 and the existing assertion sink.
The absolute-value cases use `math-library.c`. For the conversion
programs, the GCC reference calls `__extendhfdf2`. The freestanding
caller implements that exact widening via compiler-rt's `__extendhfsf2`
and single-to-double conversion. The `operand-round` control tests
direct double-to-half rounding just above a midpoint, an integer tie,
single evaluation and a null pointer in each unchosen arm.

The scalar value checks cover another 33 source paths on both ABIs.
Two RV32-named inputs have identical bytes. All run as scalar RV64GC.
Fifteen use the upstream main with hosted C's implicit zero return.
Only Open64 sees the test header `value-stdint.h` as `stdint-gcc.h`
for these mains. Its typedefs come from the Clang target. GCC uses its
own header. The caller and link remain freestanding. Eighteen kernel
inputs use explicit callers. The integer conversion main exercises
only float, so its driver also invokes both half conversions directly.

`value-driver.c` checks signed and unsigned XLEN inputs at half ties,
overflow and the high bit. It supplies GCC's two integer conversion
helpers through compiler-rt narrowing. Independent expected bit patterns
check those answers. Eight former rejection probes per ABI now exercise
real values. The additional `value-bounds` control checks both signs of
zero, NaN, an unselected null pointer and a volatile indexed update just
above a half midpoint. It requires `F8F4CVT` and `fcvt.d.s`.

Twelve further upstream mains use LLVM libc headers on both ABIs.
They cover two pairwise and eight conditional minimum/maximum programs,
one reduction and one integer-to-half conversion program. Both compilers
trace their includes with `-H`. The driver verifies the actual LLVM
`math.h` and macro paths. Open64's `stdint-gcc.h` compatibility include
also reaches LLVM libc's `stdint.h`. The GCC reference supplies its own
compiler-private `stdint-gcc.h`.

The original mains use hosted C semantics with a freestanding link.
The ten min/max programs also run the independent bit-pattern checks
from `minmax-driver.c`. The reduction and conversion programs reuse
`value-driver.c`. Three programs use `nan` with the non-identifier
tags `"0.0"` and `"1.0"`. For these links only, Clang builds
`math-nan.c` against the LLVM prototype and returns a quiet NaN.
This checks the call boundary and infinity conversion on each ABI.
It does not test a production libm or payload selection.

The 20 sources previously checked only through frontend mapping in
the `491fa681eb` batch now run on both ABIs. Sixteen use their original
hosted C mains and the existing freestanding entry point.

- The seven `mask_struct_load_run` and seven `mask_struct_store_run`
  programs exercise widths two through eight. Each calls 76 scalar
  kernels. Check the four binary16 kernels separately for each width.
  A 16-bit integer predicate and a half payload both use `U2ILOAD`.
  Count source reads independently of that predicate.
- `struct_vect_run-10.c` checks all 14 interleave and deinterleave
  loops using global half arrays. `pr112694-1.c` multiplies in place.
- Four `cond_convert_float2float-rv{32,64}-{1,2}.c` compile fixtures
  use the same two headers as their run variants. The GCC-built
  [value driver](Src/value-driver.c) calls all six conversions per
  fixture with array or scalar fallbacks. Check signed-zero and NaN
  predicates, the smallest half subnormal, a guard element and a
  double just above a half midpoint.

Both compiler commands use `-O0` and scalar RV64GC. GCC can honor the
original per-function `optimize(1)` attributes on some test mains.
Open64 uses its ordinary `-O0` path. The original RV32 and vector
directives and instruction scans are outside this scalar check.

Twenty expected-error checks cover ten cases on each ABI. They check
an update consumed as a condition, a ninth half argument, assignment
to a half formal, inexact arguments to minimum and ceiling, a nested
call without a supported cast, conversions to and from 128-bit integers,
and long double in arithmetic and compound assignment. Each requires
a frontend diagnostic without a mapped image or assembly.

## Running the unit

Use the [scalar rounding unit](../RISCV64ScalarRounding/README.md) tool
settings and OpenCTI script driver. Keep `RISCV64ScalarRounding` beside
this unit under `$CTI_GROUPS/Regression/Open64`, or point
`OPEN64_RV64_ROUNDING_DIR` at its absolute unit directory. Its shared
helpers invoke the compiler, inspect the WHIRL image and allocated CG,
assemble with LLVM, and retain ELF headers, relocations and disassembly.

The scalar trailing-zero checks use one upstream program, `unop/popcount.c`.
Each ABI runs its original main, all 64 individual `DEFCTZ32` source and
destination pairs, and a word and XLEN post-increment control. OpenCTI
copies each invocation and its definition from the pinned source. The
independent caller counts low zero bits with shifts and checks the output
width, untouched guards and zero-length calls. It uses nonzero inputs after
conversion to unsigned int. The original program also calls CTZ on zero,
whose result is undefined, so its exit status alone cannot establish
correctness. The original vectorization checks remain deferred.

The indirect binary16 checks use the original `gather_load_32-11.c`,
`gather_load_64-11.c` and `gather_load_run-11.c` sources. Each ABI runs
the original main and two independent callers for the compile-only
kernels. The callers reverse the source pointers, leave a gap between
pointees and check all inputs and destination guards. The two compile
fixtures share a C body. The 32-bit filename refers to an upstream
profile. These tests select scalar RV64GC only.

The separate `indirect-half.c` test selects one address expression and
one of `=`, `+=`, `-=`, `*=` or `/=` per compiler invocation. Its eight
forms read or write through table entries, offsets, a local pointer or a
local pointer array. The post-increment case returns both final indices
so repeated address evaluation changes the result. Each of the 40 cases
runs on LP64 and LP64D with positive and negative exact values. The
caller checks guards and the unchanged source as well as the result.
The compiler command records both macros. The WHIRL and assembly checks
distinguish pointer loads from two-byte object accesses and require
conversion helpers only for arithmetic.

### Scalar record calls and returns

The 20 record checks use RV64GC, GNU C99 and `-O0` on LP64 and LP64D.
Seven GCC sources per ABI are scalar projections. The flattened pair
fixtures, `pr116720.c` and `bug-8.c` originally select RV32. The other
three skip `-O0`. These checks do not run upstream optimization,
diagnostic, Zcmp or vector scans.

`records.py` checks both compilers' assembly and relocations.
`record-probe.c` supplies a GCC peer that inspects both field orders,
integer and FP bank exhaustion, three-byte transport and the independence
of 21 indirect copies. The first and last complex fields distinguish
copies of repeated globals. The bit-field source has no named member.
Its separate three-byte control observes all three bytes.

`zero-extend-4.c` loops forever. `zcmp_push_fpr.c` passes an uninitialized
record and falls off a non-void function. Both stop at object inspection.
Separate defined controls exercise a 44-byte result and repeated
`__builtin_unwind_init` under QEMU. Each executable check runs the same
caller with an Open64 object and a GCC reference object.

### Scalar atomic updates, exit and integer intrinsics

The 14 scalar checks run four GCC sources and three controls on each ABI.
They test RV64GC at `-O0`. The original optimization and extension scans
for Zba and XTheadBb are outside this screen. The bit-field store in
`zba-shNadd-10.c` also goes through `ir_b2a -st -src -verify`.
The count tests cover all single-bit inputs of both widths and an all-ones
word. The swap tests include an input with only the high bit set.

`pr116308.c` increments an uninitialized automatic object. Stop at object
inspection for this fixture. The defined C peers in `Src/scalar-ops.c`
place two initialized atomic halves in adjacent lanes, exercise prefix
and postfix updates, and force one retry by wrapping the widening helper
at link time. A separate control checks explicit CAS failure writeback.
Both Open64 and GCC objects run with the same GCC caller. These probes
assume default floating-point behavior and do not test exception flags.

### External inputs and runtime

Set `OPEN64_GCC_RISCV_TESTSUITE` to the testsuite root containing
`gcc.target/riscv/` including the `rvv/autovec/struct` directory. The 280
unmodified GCC fixtures and their headers are external.
[The input manifest](Src/inputs.json) pins their SHA-256 digests and
selects the matching caller signatures. Supply LLVM
compiler-rt objects `extendhfsf2.o`, `truncsfhf2.o` and `truncdfhf2.o` under
`OPEN64_RV64_LP64_COMPILER_RT` for LP64 and `OPEN64_RV64_COMPILER_RT`
for LP64D. The integer checks require the following additional objects
in the matching directories. Build those
test runtime objects once from LLVM 23.1.7 before starting the workers.
Use `clang` from that distribution and set `LLVM_PROJECT` to its source root.

```sh
for abi in lp64 lp64d; do
    dest=$OPEN64_RV64_COMPILER_RT
    if [ "$abi" = lp64 ]; then dest=$OPEN64_RV64_LP64_COMPILER_RT; fi
    for name in ctzdi2 ctzsi2 ffsdi2 popcountdi2 clzdi2 clzsi2 bswapsi2 bswapdi2; do
        clang --target=riscv64-unknown-elf -march=rv64gc -mabi="$abi" \
            -O2 -ffreestanding -fno-builtin -fno-stack-protector \
            -c "$LLVM_PROJECT/compiler-rt/lib/builtins/$name.c" -o "$dest/$name.o"
    done
done
```

The callers and test programs use `-O0`. The separate native Zbb controls
live in `Regression/Open64/RISCV64` as `qemu-zbb-ctz-lp64{,d}.case`.

For the 12 math programs and 16 additional hosted mains using
`stdint-gcc.h`, set `OPEN64_RV64_LLVM_LIBC_INCLUDE` to
the absolute directory containing LLVM libc's generated Linux RISC-V
C headers. To reproduce the tested set, use LLVM tag `llvmorg-23.1.7`
(`6532c21545b74e8dbc62183785d397da73e2442e`), CMake 3.20 or later
and Python 3 with PyYAML. Run from this unit directory with
`LLVM_PROJECT` set to the absolute LLVM source root and `RUN_DIR` to
an absolute working directory. Generate the headers once before starting
parallel workers. The output directory must be new and accessible to
every worker.

```sh
export OPEN64_RV64_LLVM_LIBC_INCLUDE="$RUN_DIR/rv64-include"
cmake -DLIBC_SOURCE="$LLVM_PROJECT/libc" \
      -DOUTPUT_DIR="$OPEN64_RV64_LLVM_LIBC_INCLUDE" \
      -P prepare-llvm-headers.cmake
```

The script uses LLVM's RISC-V entry-point list and public header
generator. Generating every math declaration without selecting the
target also exposes `cbrtf16` in this LLVM release. The RISC-V profile
does not advertise the half math library. The tests use scalar builtins
and explicit test callees. No system header or sysroot is modified.

Run `script-driver.pl -unit Regression/Open64/RISCV64ScalarIndexed`
with a fresh host-mounted work directory and `CLEAN=false`. Inspect
each `*.case.artifacts` directory for sources, commands, diagnostics,
the mapped image, its `ir_b2a -st -src` dump, CG trace, assembly,
objects and the two QEMU exit statuses.
