# RV64 scalar GNU compatibility

The unit pins 27 original GCC C sources from the OpenCTI handoff in
`Src/inputs.json`. Forty atomic cases cover all ten A.6 and ten Ztso
inputs on LP64 and LP64D. The normal Open64 compiler command emits a
warning and an object. Each strict override expects a clean source
diagnostic with no mapped image or assembly. GCC 14.3 compiles each
unchanged source. The freestanding peer supplies pointer bit patterns
with high bits and negative values, checks the selected integer width,
wraparound and untouched neighboring lanes, and runs each object.

Zbkb checks on both ABIs require native `pack`, `packh` and `packw`
and verify exact bits, including XLEN sign extension of packw. QEMU
7.2 needs `-cpu rv64,zbkb=true`. Ztso source assembly and objects use
the requested ISA. QEMU 7.2 executes their ordinary AMO or LR/SC
instructions, but does not expose a Ztso CPU property. The runtime
checks cover scalar values and lane isolation, not a memory-model stress
test or an optimized instruction-count oracle.

The two original GNU89 apply fixtures are compile-only at `-O0`
using their declared RV64GC/LP64D and RV64IMAC/LP64 profiles. The
defined `apply-probe.c` checks the result capsule from a GCC-generated
argument record. The peer verifies eight integer registers, eight
LP64D floating registers, two overflow stack words, restoration
between calls, both integer and floating result slots, and a call
with zero stack argument bytes. It consumes the capsule before the
owning procedure returns. GCC 14.3 provides the caller and the
independent apply implementation. No GNU library is needed for
execution. The fixture supplies its own byte-copy routine.

Use the OpenCTI environment and LLVM SDK documented in
`../RISCV64ScalarIndexed/README.md`. Supply the original fixtures in
the external GCC testsuite root referenced by
`OPEN64_GCC_RISCV_TESTSUITE`; their hashes are verified before
compilation. This unit retains .B, ir_b2a -st -src output, allocated
CG trace, assembly, ELF, disassembly and QEMU command receipts.

The additional profile cases compile the three unchanged cache-management
fixtures with their required LP64 ISA extensions and scan exact emitted
instructions. They contain invalid absolute addresses, so object inspection
is the correct validation. QEMU 7.2 also lacks the Zicbom CPU property.
The PIC fixture uses `-fpic` with LP64D, verifies its source predefine
assertions and executes both compiler objects.

The original cases default to `-O0`. The additional `cmo-zicbop-1-lp64-o2`
case and its RV32 peer `cmo-zicbop-2-o2` in RISCVScalarProfiles use `-O2`.
Both require completed scheduling trace entries for instruction, read
and write prefetch hints and compare the counts against GCC. The original
source uses address 1 for instruction prefetch. Check it by disassembly
and exercise all three hints separately with an aligned mapped buffer.
