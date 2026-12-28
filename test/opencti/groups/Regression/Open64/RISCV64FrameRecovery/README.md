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

## Inheritance and handler lifetime

Run o0-bases through o3-bases with the same runtime and configuration as
the typed group. The test builds bases.cc with Open64 and bases-peer.cc
with Clang++. Both see bases.hpp. Check the unlinked Open64 descriptors
before the linker can select another weak RTTI definition. The second base
has offset 8 and public flag 2. Its combined descriptor word is 0x802.
Verify the linked dispatch LSDA with the same reader as the typed cases.

An exit of 11 means Clang caught the right type with a bad secondary-base
value. Codes 13 and 19 check adjusted addresses in opposite directions.
Codes 15, 16 and 18 detect inaccessible or ambiguous matches. Code 20
checks the original complete object after reference mutation and rethrow.
Codes 22 and 25 check the shared virtual base, 23 checks lifetime and
destruction, and 27 checks a null derived pointer. Code 29 checks slicing.
A normal path and checked throw sites prevent vacuous handler passes.

For lifetime review, find the Right load and .ret.val save in bases.T
before __cxa_end_catch. Compare the protected call, pad and action in
*-typed.txt against the linked disassembly in both relaxation modes.

## Construction and unwinding controls

Run the shared-CG design's four additional pairs at each of -O0 through -O3.
The Open64 source owns the operation under test. Clang compiles peer.cc
independently. Both LLD link modes must pass. The boundary case starts a
separate process per mode, so one successful termination cannot hide another
failure. The 16 new cases require 56 successful exits.

| Fixture | Observable contract | Failure localization |
| --- | --- | --- |
| diamond | Open64 builds and throws Join by value. Clang checks both paths to Root and the adjusted address after rethrow. Open64 mutates the base and rethrows to Clang. | 10–17 indicate a missing handler, payload or identity mismatch. Check the defining section of the vtable and RTTI relocations in class-layout.stdout. |
| lifetime | The sequence is 9658 on success and 0, 8, 58, 658 for failures at steps 1–4. ABI wrappers observe direct allocation and failed initialization. | 20–34 check unwinding order. 40–46 check external and local dispatch, storage identity, two frees and one destruction after ownership transfer. |
| boundary | The normal path catches internally and permits a separate throw to propagate. Modes 1, 2 and 3 cover noexcept mismatch, a destructor throwing during cleanup and an uncaught exception. | The termination observer checks the active exception and state. A normal return or escape to the enclosing catch fails the case. |
| dynamic | Each run uses eight sizes from 17 to 8195 bytes on both normal and exceptional paths. | Check both endpoints, 64-byte object alignment, 16-byte SP alignment, the caller canary and destructor count. The two rows in each *-dynamic.txt describe the call and cleanup pad. |

Examine the mapped .B and independent .T with symbols and source, then
the CG trace, object relocations, linked disassembly, unwind rows and QEMU
command logs in the case artifacts. This unit uses synchronous exceptions
with the normal driver. Native board tests and vectors are separate.

## Partial array construction

The four prefix cases protect an element constructor with a cleanup-only
region in exercise(). The independent peer throws at each of four positions,
after full construction, or never. It checks the original exception, number
of attempts and exact reverse destructor sequence, including the older guard
last. Codes 11–15 indicate missing propagation, 20–35 a changed exception,
and 40–45 a wrong prefix or guard order. Both link modes run all six paths.
Inspect prefix.T for .array.next, the constructor region and the handler
load before the reverse loop. The catch belongs to the peer.

## Conditional temporary lifetime

Each oN-temporary case runs 49 paths with and without linker relaxation.
Only the independent Clang peer catches the exception. It records object
addresses after constructor completion and checks the exact address, ID
and LIFO order on destruction. A failed constructor must leave no entry.
Step 5 can throw after the join while selected objects are still alive.
Marker 9 denotes the next statement, so a reference-extended object dies
after it. The cases also cover a throwing destructor on a normal exit,
a skipped short-circuit operand, nested arms, explicit throw, repeated
evaluation and destruction of an if-condition object before the body.

Read temporary.T with the source. Follow .temp.live from the zero stores
to the selected constructor's normal continuation. In the cleanup pad
the test precedes the clear, which precedes the destructor. A second
throw during unwinding uses the existing terminal pad. Failed paths
report the one-based index for a missed throw, 50 + index for a wrong payload,
100 + index for another type and 150 + index for a lifetime mismatch.

## Direct C++ scope exits

At each level from -O0 through -O3, goto_out, break_out, continue_out
and goto_inside retain the four original survey inputs. The separate
peer expects 12, 12, 112 and 21 respectively. Each digit records an
observation in execution order. Inspect the exercise function in the
mapped WHIRL dump for a Mark destructor before the first GOTO.
Run the linked images with and without relaxation.

The transfer case checks 11 paths per image. It exercises both sides of
a conditional jump, forward and backward jumps in one compound, switch
break versus loop continue, catch exits with and without a local, a
throwing destructor and two for-initializer lifetimes. Exit codes 11
through 23 identify the first failed assertion in transfer-control.cc.

## Constructor and destructor unwind order

The following six exercise functions are the original lifetime inputs.
Open64 owns the special members. A separately compiled Clang peer records
each event as a decimal digit and checks that the integer 41 escapes.
Run every case at -O0 through -O3 in both linker relaxation modes.

| Case | Required trace | Ownership boundary |
| --- | --- | --- |
| init_try | 13 | A later initializer throws. Destroy the first member before the handler, then rethrow implicitly. |
| ctortry | 123 | Construct the base, roll it back, then enter the constructor handler. |
| ctor_explicit | 123 | Destroy the member, enter the function handler and explicitly rethrow to an outer handler. |
| delegate | 12 | The target succeeded, so a delegating-body failure destroys the complete object once. |
| dtor_body | 321 | After the destructor body throws, destroy the second and first members in that order. |
| dtor_try | 12 | Destroy the member before the destructor handler. Falling through must rethrow. |

The subobject control handles its exceptions locally. It checks 14 after
target failure, 123 on normal delegation, and 32145 when the second
member throws during normal teardown. The last path must visit the first
member before the handler and reach the outer catch with the original value.
Inspect the corresponding .T, linked frames and the two QEMU receipts.
The source order of a detached landing pad in the dump does not establish
execution order. Follow its branch to the handler's filter label.

### Array and allocation lifetime checks

At each level from -O0 through -O3 the five study sources use an independent
exception observer (ownership-peer.cc). The event sequence for array_normal
and array_simple must be 321 exactly once. For new_one and delete_one expect
13, for new_array expect 213. The final 3 in these allocation cases denotes
release of the original address. The peer catches 41 and rejects any other
exception. Both link modes run the complete check.

The ownership-control.cc peer drives member_edges through normal exit,
failure at each of three element positions and a body throw. The older member
must die last (4). allocation_edges checks successful transfer and explicit
deletion, each construction boundary, allocation failure (92), teardown
failure in the middle element and both null deletes. It checks the original
address and outstanding storage separately. A later throw detects stale
actions left armed after normal completion.

### Catch parameter construction and cleanup

The catch_copy study catches a derived exception as a base by value. The
separately compiled observer requires 2133. Construction (2) must precede
the handler (1), then both the parameter and original object must die (33).
Check reopened WHIRL for the adjusted source, selected complete constructor
and catch entry in that order.

catch_edges distinguishes an empty handler (234), a borrowed reference
(44) and a handler local destroyed before the parameter (21534). It tests
fallthrough, return and propagation of 41. A separate process throws 41
during the copy. Only the installed termination handler may report success,
after seeing the copy attempt alone. Both link modes run both processes.

### Local static initialization and result-slot ownership

The frozen study programs static_ok, static_retry, result_ok and result
run with their original observers. A successful initializer commits once.
The first attempt in static_retry fails, the second commits and the third
does no work. The ABI passes the address of the final result directly.
result_ok checks the caller's destructor. In result, the local G throws
41 during exit from g. The observer requires event 1 followed by 2 and
the original payload. A successful construction and a successful return
are separate lifetime boundaries.

Two additional controls share the same four optimization levels and both
link modes. static_edges checks neighboring guards, repeated initialization
after both constructor and scalar failure, and later throws after release.
The separately compiled observer wraps application exit registration to
verify the live receiver and callback. slot_abi exchanges a nontrivial
record with a Clang peer in both directions. It checks the arguments after
the hidden destination, object contents, failed construction and exactly
one successful destructor. The fixtures require scalar RV64 LP64D.
