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
