# RV64 C++ frame recovery

Run Regression/Open64/RISCV64FrameRecovery through the OpenCTI script driver
with the RISCV64ScalarRounding environment. Set OPEN64_RV64_EXTREMA_DIR to
the staged RISCV64ScalarRounding unit for its shared compiler and ELF helpers.
Set OPEN64_RV64_EH_SYSROOT to a RISC-V LP64D musl root containing the
dynamic loader in lib and Scrt1.o, crti.o, crtn.o, libc++.so.1, libc++abi.so.1
and libunwind.so.1 in usr/lib. The recorded run used musl 1.2.5-r24 and LLVM
21.1.2-r0 target libraries. The LLVM bin directory must include clang++,
ld.lld, llvm-readelf, llvm-objdump and llvm-dwarfdump. QEMU uses this sysroot
with -L. These dependencies belong to the test worker only.

The four cases cover -O0 through -O3 with default exceptions. Open64 emits
seven scalar functions in one translation unit. Clang owns the throw sites,
typed catch and cleanup. Each case checks call-frame entries before linking
and validates saved return and frame pointer rules at linked call PCs with
both LLD relaxation settings. The Open64 object uses the shared assembler
helper's -mno-relax setting. Each image runs six normal paths and twelve
typed catches plus leaf and early-return controls. The peer verifies the
payload, cleanup count, call sequence and live s4 and fs5 values. Exit codes
10 through 27 encode 10 + 3 * bridge index + throw site in peer.cc.
Inspect the case artifacts for mapped WHIRL, assembly, decoded frames,
disassembly, link commands and QEMU exit codes.

Each level also compiles transit.cc with -CG:emit_unwind_directives=off.
The disabled directory holds the independent mapped image, phase trace
and ELF control. The check requires the same nonempty .text bytes and
zero control FDEs. The large frame forces a split address. Its physical
store displacement alone cannot describe the saved caller register.

## Destructor cleanup and resume

The four additional o[0123]-cleanup cases use the same test driver and ABI.
Open64 compiles cleanup.cc, including the destructor definition, one guard,
two guards and an adjacent transit-only function. The independent Clang
peer owns the throw and typed catch. Its observer records the guard tag and
clobbers a0 and a1. Check the original exception's identity and payload,
destructor order, single call and precisely one exception release. A normal
return and a throw are required for each function.

For every relaxed and unrelaxed image, read the linked FDE by procedure PC,
locate its LSDA, decode the protected call-site rows, and require a nonzero
landing address inside the same procedure with action zero. The neighboring
transit function and destructor must have no LSDA. The *-pads.txt reports
retain the throwing PC, table, landing address and action. Compare those
with *-disassembly.stdout and *.elf-frames.stdout. When runtime CFI is
disabled, a cleanup requires the explicit error stored in disabled/reject.stderr.
Transit-only disabled-CFI cases remain successful compilation controls.

## Open64 typed catches, throws and rethrows

Select o0-typed through o3-typed using the same environment as cleanup.
Open64 compiles typed.cc with GNU C++17 and PIC. A separate Clang++ translation
unit supplies the ABI peer, object destructor and checks. The dispatch test
distinguishes long, int, Item by reference and a double caught by catch-all.
It also requires a normal return, a balanced active exception stack, and
exactly one destructor per Item. The peer catches Open64 exceptions, observes
a mutation through a rethrown int reference and checks an unmatched long.
The last call uses an Open64 thrower and handler in the same translation unit.

For each ELF, compare *-typed.txt against the linked frames, disassembly and
symbol dump. Decode the dispatch call-site action, landing address and
backwards type entries. The signed displacements must resolve to the DW.ref
symbols, including any padding inside their sections. The final catch-all
entry must be zero. Both linker relaxation modes must exit zero under QEMU.
The previous aggregate-return control checks the same header encoding with
an empty landing pad. Cross-target comparisons in the design are by source.
