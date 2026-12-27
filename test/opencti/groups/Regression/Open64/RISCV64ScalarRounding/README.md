# RV64 scalar rounding builtin qualification

This OpenCTI unit exercises explicit integer-result ceil, floor, current-mode
and ties-away rounding at `-O0` using the scalar RV64GC profile. The 36 original GCC sources
and their required support-header digests are indexed in `Src/inputs.json`.
They request RVV optimization upstream; this unit qualifies the scalar body
and leaves their original vector optimization and execution oracles deferred.

Set `OPEN64_GCC_RISCV_TESTSUITE` to a testsuite root containing the pinned
`gcc.target/riscv` source and header files. Set
`OPEN64_GCC_RISCV_COMPAT_INCLUDE` to the existing regression group's
`clang-compat` directory, which supplies the LLVM stdint forwarding header.

The unit uses `OPEN64_RV64_DRIVER`, `OPEN64_RV64_PHASE_DIR`,
`OPEN64_RV64_FRONTEND_DIR`, `OPEN64_RV64_IR_B2A`,
`OPEN64_RV64_CLANG_RESOURCE_INCLUDE`, `OPEN64_RV64_LLVM_BIN`,
`OPEN64_RV64_GCC14`, and `OPEN64_QEMU_RISCV64`. Configure the usual OpenCTI
variables and invoke the script-driver with unit
`Regression/Open64/RISCV64ScalarRounding`. Each case retains commands,
diagnostics, mapped WHIRL, source-interleaved ASCII WHIRL, CG trace, assembly,
ELF headers and disassembly where appropriate. The two initial local QEMU cases
exercise the ten ceiling, floor and current-mode builtin spellings and
both scalar ABIs. The initial LP64D case also runs a separate GCC
reference executable at `-O0`. Four additional ties-away QEMU cases cover
`iround`/`iroundf` on LP64 and LP64D at `-O0`, with corresponding
freestanding GCC references compiled under `-fno-math-errno -frounding-math`.

The actual Open64-produced executables are freestanding. The GCC hosted
reference for the initial LP64D case is the only runtime check that uses
reference-toolchain libm. All ties-away references are freestanding.

Five additional scalar QEMU checks exercise the construction-time WHIRL
simplifier. The four `qemu-wn-simp-off-*` cases use the same iround sources,
cover both precisions and ABIs, and check abbreviated, full, repeated and
colon-separated options. The `qemu-wn-simp-restore-*` case reenables the
simplifier after disabling it. Each check verifies the ordered option groups
on both phase commands and the five literal returns in the mapped WHIRL.
With simplification off all nine operations reach native RMM conversion.
With the default or restored setting only the four dynamic operations do.
The same driver checks the integer results under all five rounding modes.

## Scalar IEEE constants and returns

The constant tests use the same Open64 and GCC driver, assembler, ELF,
allocated CG and WHIRL checks as the rounding tests. Supply six additional
GCC sources under `$OPEN64_GCC_RISCV_TESTSUITE/gcc.target/riscv` named
`zfa-fli-{4,5,6,7,8,zfh}.c`. Each file is checked against its pinned digest.
The two volatile-store tests also require `truncdfhf2.o` from LLVM
compiler-rt under `OPEN64_RV64_LP64_COMPILER_RT` and
`OPEN64_RV64_COMPILER_RT` for LP64 and LP64D respectively.

Run the same script-driver unit. The 20 new cases cover both ABIs.

* Twelve checks compile the six unmodified sources at scalar RV64GC
  `-O0`. The five numbered sources skip this level upstream. The original
  Zfa instruction scans and vector profiles are outside this qualification.
* Four repeat `zfa-fli-4.c` and `zfa-fli-8.c` with `-OPT:wn_simp=off`.
  Check the retained conversion and negation in WHIRL and assembly.
* Two run `half-constants.c` to check individual constants, volatile
  halfword initialization and a pointer store.
* Two require the mapper to reject `half-dynamic.c` without emitting an
  image or assembly. They have no executable.

Each positive check assembles a freestanding caller and links it separately
with the Open64 and GCC implementations. The caller checks low bits in
`a0` on LP64 and the full register in `fa0` on LP64D, including NaN boxes.
Its one-based failure exit identifies the comparison in the retained
`caller.s`. The original `foo_float16` has no externally visible result.
Check its 32 volatile stores in WHIRL and assembly and call it under QEMU.
The separate pointer probe checks the stored value and neighboring bytes.

## Mixed LP64D returns at -O2

The two o2-pr96759 cases use the original gcc.target/riscv/pr96759.c and
g++.target/riscv/pr96759.C from the same testsuite root. The manifest pins
both inputs. The main GNU++17 check uses default C++ exceptions. It verifies the
unsigned call-site fields, signed actions and assembled `.except_table`
for the single initializer call. The `no-eh` subdirectory retains the
exception-free mapping as a control. The linked test exercises normal
constructor completion. It does not throw or unwind.

Each executable links the unmodified caller or initializer against a separate
GCC-built callee. The freestanding peer invokes the C entry or the C++
constructor, checks the call count, and checks the signed integer and double
in the destination. QEMU exit codes 1, 2 and 3 identify a call-count,
integer-field or double-field mismatch. The GCC caller runs as a control.
