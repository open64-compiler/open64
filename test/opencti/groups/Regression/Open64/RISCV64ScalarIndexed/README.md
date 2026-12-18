# RV64 scalar indexed updates at `-O0`

The OpenCTI unit `Regression/Open64/RISCV64ScalarIndexed` exercises the
scalar C statement `dest[i] += src[indices[i]]` on RV64GC. Ten sources
use the update unconditionally and ten guard it with `if (cond[i])`.
The index arrays vary in signedness and element width. All 20 external
sources run with LP64D. The original vectorization scans and RVV profiles
remain deferred.

The two `half-update` checks use LP64 and LP64D to exercise scalar binary16
addition, subtraction, multiplication, division and single evaluation of
an indexed destination. Each positive check runs the same GCC caller against the
Open64 and GCC implementations in separate freestanding QEMU executables.

Four expected-error checks exercise both ABIs. A compound update used
as a condition would need floating truth semantics for signed zero.
An update with a float right operand calls for a different computation
type. Both must produce a frontend diagnostic and leave no image or
assembly until those forms have typed lowering.

## Running the unit

Use the [scalar rounding unit](../RISCV64ScalarRounding/README.md) tool
settings and OpenCTI script driver. Keep `RISCV64ScalarRounding` beside
this unit under `$CTI_GROUPS/Regression/Open64`, or point
`OPEN64_RV64_ROUNDING_DIR` at its absolute unit directory. Its shared
helpers invoke the compiler, inspect the WHIRL image and allocated CG,
assemble with LLVM, and retain ELF headers, relocations and disassembly.

Set `OPEN64_GCC_RISCV_TESTSUITE` to the testsuite root containing
`gcc.target/riscv/rvv/autovec/gather-scatter`. The 20 unmodified GCC
fixtures are external. [The input manifest](Src/inputs.json) pins their
SHA-256 digests and selects the matching caller signatures. Supply LLVM
compiler-rt objects `extendhfsf2.o` and `truncsfhf2.o` under
`OPEN64_RV64_LP64_COMPILER_RT` for LP64 and `OPEN64_RV64_COMPILER_RT`
for LP64D.

Run `script-driver.pl -unit Regression/Open64/RISCV64ScalarIndexed`
with a fresh host-mounted work directory and `CLEAN=false`. Inspect
each `*.case.artifacts` directory for sources, commands, diagnostics,
the mapped image, its `ir_b2a -st -src` dump, CG trace, assembly,
objects and the two QEMU exit statuses.
