# RV64 scalar rounding builtin qualification

This OpenCTI unit exercises explicit integer-result ceil, floor and current-mode
rounding at `-O0` using the scalar RV64GC profile. The 30 original GCC sources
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
ELF headers and disassembly where appropriate. The two local QEMU cases
exercise all ten builtin spellings and both scalar ABIs. The LP64D case
also runs a separate GCC reference executable at `-O0`.

The actual Open64-produced executables are freestanding. The GCC hosted
reference is the only runtime check that uses reference-toolchain libm.
