# Open64 RISC-V Code Generation Retargeting Plan

Version v0.2 · December 5, 2026 · Planning draft

The December 14 [shared-CG design decision](OPEN64-RISCV-SHARED-CG-DESIGN.md)
governs the native RV64 backend architecture and qualification. The
checkpoints below record the path to that decision.

The first native target remains little-endian RV64IM with the integer LP64 ABI,
hosted by an x86-64 Linux Open64 build. Open64 will consume target-matched
binary WHIRL and produce a GNU-style RISC-V `.s` file under `-S`. The
verification harness will assemble and link that output into a static,
freestanding executable and run it in QEMU user mode on the Linux host.
SimpLight remains the reference for Open64's target interfaces. The ratified
RISC-V psABI 1.0 defines the calling and native ELF conventions.
[RISC-V psABI 1.0](https://github.com/riscv-non-isa/riscv-elf-psabi-doc/releases/tag/v1.0)

This continuation expands milestones 1 and 2 and begins milestone 3 of the
[imported v0.1 design](../imported_docs/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.1.pdf).
Sections 2 and 3 of v0.1 retain the ISA comparison and SimpLight examples.
Sections 5 and 6 retain the later roadmap for broader LP64 interoperability,
optimized CG, hosted RV64GC/LP64D, and eventual RVV or a specific accelerator.

## Original planning checkout and evidence

Planning was reconciled against commit `cf2919101a5ef0aee40b5bdc7596dfca260dbca0`
on `codex/non-comment-dsl-node`. The imported baseline `2fc99993` is absent
from the local Git object database. The source links in v0.1 point to the other
computer's worktree. Its §2.1 Clang comparison is a prior reported result. The
linked source, commands, object reports, and checksums are absent here and may
be recovered or recreated as an independent reference.

| Area | Evidence at the original planning checkout |
| --- | --- |
| Configure | The build-system switch has a RISC-V host case. The output-target switch has no RV64 native CG case. An out-of-tree configure probe with x86-64 Linux build and host triplets and `--target=riscv64-unknown-linux-gnu` exits 1 with `open64 is not supported on riscv64-unknown-linux-gnu`. [configure.ac](../configure.ac#L261) · [output-target switch](../configure.ac#L283) |
| Existing RISC-V route | The wrapper invokes LLVM with a RISC-V LP64D configuration. The checked-in RISC-V runner selects `xcalcc` or `xcalc++` and compiles with `-c`. Those results cover the wrapper route. [xcalcc](../osprey/driver/xcalcc#L24) · [RISC-V regression runner](../test/riscv/runregr.py#L9) |
| Native build | The make setup validates the target key and maps it to a directory. Target-info consumes target-specific ISA, ABI, and processor directories. The shared build has separate backend and CG targets, and `ir_b2a` depends on `be`. [make target setup](../osprey/Makefile.gsetup.in#L360) · [target-info build](../osprey/common/targ_info/Makefile.gbase#L84) · [shared backend build](../Makefile.in#L287) · [IR tools build](../Makefile.in#L368) |
| Mapped WHIRL | The writer gets the machine ID from the target ELF hook. The reader selects a header class using `EI_CLASS`, checks machine identity when `Target_ABI` is initialized, and passes flags to target configuration. The standalone inspector path needs an explicit RV64 identity check even when initial ABI selection is deferred. [writer](../osprey/common/com/ir_bwrite.cxx#L330) · [reader](../osprey/common/com/ir_bread.cxx#L625) |

The configure probe established the current rejection only. On this machine,
the Docker CLI could not access its socket, and no RISC-V cross GCC or QEMU
user-mode executable was found on PATH. The Linux build and execution gates
below are pending. Record the host image digest, compiler revision, RISC-V GNU
binutils version, QEMU version, and independent cross-compiler version when
the validation environment is established.

## Milestone 1 Native target registration and input validation

### 1A. Configure and target identity

Add an isolated native target configuration using `BUILD_TARGET=RISCV64`,
`TARG_RISCV64`, and `RISCV64/` as proposed names. Register it in the
output-target switch, make target validation and directory mapping, and the
backend and CG source selection. Audit build rules that compare host architecture
with output target and rules with legacy MIPS or x86 defaults. Keep host
executables and target outputs in separate build directories. Build target-info
generators as x86-64 Linux host executables. Select the driver, backend, CG, and
IR tools explicitly for the first build. Defer legacy frontends and hosted
target libraries.
[CG source selection](../osprey/be/cg/Makefile.gbase#L114) ·
[backend make rules](../osprey/be/be/Makefile.gbase)

The driver resolves one supported combination, `-march=rv64im -mabi=lp64`,
with a generic processor. The compiler build target, user-selected ISA and ABI,
and processor row each have distinct roles. Preserve the complete driver
option set through the pipeline. Each phase interprets its own options. Check
that explicit RV32, LP64D, and unsupported-extension requests get a diagnostic
from the owning option handler. Inspect the resolved phase and tool paths to
verify they select native RV64 artifacts. Exercise an existing x86-64 build and
driver smoke through the same build changes.

### 1B. Generated tables and backend loading

Create target-info inputs for the admitted integer TOPs, register and literal
classes, operand roles, instruction properties and printing, ABI register
roles, and a generic processor resource model. Use the shared target-info
generators and `TI_Initialize`. The initial processor row supplies the
lookup and resource data necessary for initialization. Scheduling performance
qualification belongs to the optimized milestone.
[Target-info build](../osprey/common/targ_info/Makefile.gbase#L163) ·
[tuple initialization](../osprey/common/targ_info/access/ti_init.c#L74)

Generate twice in clean directories and compare corresponding outputs. Check
that admitted TOPs agree across subset, operand, print, and resource tables.
Validate reserved, argument, return, caller-clobbered, and callee-saved register
sets against the psABI. Run the target initialization in a fresh process and
record the ABI, subset, and processor selected. Link `be` and `cg.so` and
prove their actual load paths. Audit required and exported symbols for
target-local build changes. Reuse the current backend libraries and preserve
link closure for shared-library consumers such as `lw_inline` and the IR
tools. Gate unavailable lowering paths with explicit diagnostics before they
can emit executable output.

### 1C. Mapped WHIRL boundary

Build a host-side C++ fixture producer under the RV64 target configuration.
Use the existing Open64 type, symbol, scope, PU, source-position, and mapped-image
APIs. Emit a small integer leaf
with valid DST source positions. The existing `ir_a2b` rejects the newer symbol
table format. Keep its behavior and include an existing-target `ir_b2a` smoke
as a regression check.
[IR tool entry point](../osprey/ir_tools/ir_a2b.cxx#L348) ·
[source interleaving](../osprey/ir_tools/README.md#L130)

Define the RV64 mapped-image admission contract before implementing target ELF
hooks. Preserve `ET_IR`, historical `SHT_MIPS_WHIRL` section identifiers,
and table and WN layouts. For the RV64 reader, check `EM_RISCV`, ELF64,
little-endian data encoding, and LP64-compatible target flags before mapping
tables. Check both the backend path with an expected ABI and the standalone
`ir_b2a` path with deferred ABI selection. Use the existing typed header
dispatch to evaluate ELF class. Carry the fixed `rv64im` choice through target
selection, since the integer ELF ABI flags alone cannot distinguish RV64I from
RV64IM. Validate old x86 and any covered legacy images with their corresponding
tools. Test valid RV64 input and rejection of wrong machine, class, endianness,
and ABI in the native RV64 path. Confirm that an ordinary RISC-V ELF object
fails the mapped-image type check. Native object headers, relocations, and
attributes are produced by the external tools at milestone 2.
[RISC-V ELF object contract](https://docs.riscv.org/reference/abi/v1.0/riscv-elf-object-files.html)

Milestone 1 closes when the native driver and table tuple are observable,
the backend and CG load from the expected build, and the RV64 fixture producer
and inspector pass the mapped-image checks. Executable semantics are tested in
milestone 2.

## Milestone 2 Scalar assembly at -O0 with QEMU verification

The compiler acceptance path takes a valid RV64 `.B` and produces a `.s`
file through the normal `-S` driver path. The execution acceptance path takes
that exact assembly as input to a host-side test harness. The harness owns the
external assembler, linker, test entry point, and `qemu-riscv64` invocation.
It checks results against the fixture's expected values and reports setup,
assembly, link, timeout, and execution failures at the step where they occur.
Physical RISC-V hardware testing is deferred.

Begin with the proposed leaf `uint64_t add64(uint64_t a, uint64_t b)`. Its
WHIRL reads two scalar formals, adds the values, and returns a scalar. Carry it
through shared lowering, WN-to-OP expansion, mandatory allocation, and assembly
emission. The target owns PREG bindings and the selected return form. A
test-owned `_start` supplies two known pairs and checks full-width results
before reporting success or failure through the exit status. Include
`0xffffffff + 1 = 0x100000000` and `UINT64_MAX + 1 = 0`. Confirm the same
results using a separately compiled reference or an independent arithmetic
oracle. The leaf exercises the first integer calling and result path. Add the
following fixtures before declaring milestone 2 complete.

| Fixture | Required checks |
| --- | --- |
| Integer width and control flow | Check U32-to-U64 conversion, signed and unsigned branches, a loop, and multiply, divide, and remainder for the admitted WHIRL cases. Define required language-level checks independently of the hardware's divide results. |
| Addressing and stack | Exercise signed 12-bit displacement endpoints and adjacent values, aligned accesses of admitted widths, large constants, and a frame and spills requiring large offsets. Check late address legalization after allocation, including the scratch-register contract. |
| Calls and data | Add a scalar non-leaf caller and callee with values live across a call, callee saves, 16-byte stack alignment, indirect calls and returns, and an external symbol resolved at static link. Inspect relocations and high-site labels for a PC-relative data reference on each side of its target. Keep `gp` and `tp` reserved. Broader aggregate and variadic calling conventions remain in milestone 3. |
| Branch reach | Test near and far conditional transfers with byte-based layout, a longer transfer after inversion, and a path outside the admitted range. Account for emitted alignment and multi-instruction forms. Require correct transfer or a diagnostic according to the implemented reach contract. |
| Admission failures | Diagnose floating-point, atomics, unsupported calling conventions, inline assembly, and direct object or debug output at the boundary that owns each case. Admit unaligned ordinary accesses only when a validated target path implements their semantics. |

Assemble with explicit `-march=rv64im -mabi=lp64 -mno-relax` and link with
relaxation disabled. Use static medany for admitted symbols and require resolved
displacements within its reach. Inspect native ELF machine, class, flags,
attributes, and relocations with `readelf -h -A -r` and `objdump -dr`. Check
the disassembly for target-legal encodings and relocation pairing. Run the
static executable with a pinned `qemu-riscv64` and record the command, exit
status, and diagnostics. Keep compression,
relaxation, hosted libraries, and nonadmitted ISA or ABI combinations out of
this acceptance configuration.
[GNU assembler options](https://sourceware.org/binutils/docs/as/RISC_002dV_002dOptions.html) ·
[RISC-V ELF object contract](https://docs.riscv.org/reference/abi/v1.0/riscv-elf-object-files.html)

## OpenCTI test inventory and independent review

Use OpenCTI to collect and report all RISC-V retargeting acceptance tests,
including build checks, expected rejections, assembly inspection, QEMU
correctness, and existing-target regressions. Keep the suite and its expected
results in version control. Enroll a dedicated `Regression/Open64/RISCV64`
script unit and verify it is visible from its parent selection. Use OpenCTI's
`script-driver.pl` contract with a bounded collection hook that lists stable
case names and an invoker that runs one selected case. The invoker calls the
Open64 and QEMU harness on a pinned Linux/amd64 worker. Keep toolchain and
emulator configuration in the worker and test harness.

Use the proposed IDs below as case-family names under that unit. Enroll each
independently verifiable check with a stable case ID, for example
`whirl-reject-wrong-abi` or `scalar-width-u32-to-u64`. Run one assembly
fixture through discovery, execution, and the OpenCTI result view to verify
the integration, including a deliberately mismatched expected result to prove
the failure path. Then enroll the remaining implemented cases. Give each
negative case an expected rejection stage and a diagnostic or exit-status
check so an unrelated crash or missing tool cannot satisfy it.

| Milestone | Case family | Required evidence |
| --- | --- | --- |
| 1A | `target-config`, `target-options` | Native RV64 configure and phase selection. Explicit RV32, LP64D, and unsupported ISA extension diagnostics. |
| 1A, 1C | `x86-regression` | Existing x86-64 build, driver smoke, and WHIRL inspection. Record additional legacy-target checks when shared changes affect them. |
| 1B | `target-tables`, `target-load` | Deterministic generation, TOP and register consistency, resolved tuple, backend/CG loading, and symbol closure. |
| 1C | `whirl-round-trip`, `whirl-reject` | Producer and separate `ir_b2a -st -src` inspection. Wrong machine, class, endianness, ABI, and ordinary ELF object rejection through the applicable reader paths. |
| 2 | `asm-leaf`, `qemu-leaf` | The driver emits `.s` with `-O0 -S`. The harness uses that assembly and checks both full-width `add64` results. |
| 2 | `scalar-width`, `scalar-control`, `scalar-mul-div` | Width and sign conversions, loop and branch cases, and admitted multiply, divide, and remainder semantics. |
| 2 | `scalar-address`, `scalar-frame` | Signed 12-bit offsets and adjacent values, large constants, aligned accesses, and large frame and spill legalization. |
| 2 | `scalar-call`, `scalar-reloc`, `scalar-branch-reach` | Call/return and save rules, ELF and relocation checks, and near, far, and out-of-contract branch cases. |
| 2 | `scalar-reject` | The owning stage rejects unsupported FP, atomics, calling conventions, inline assembly, and output modes. |
| 3–6 | `lp64-interop`, `optimized-cg`, `hosted-lp64d`, `target-extension` | Expand the corresponding v0.1 acceptance gates into individually named cases as their contracts are specified. |

For each milestone review, publish a coverage view that joins the required
cases to the OpenCTI discovery list and latest results for the candidate
compiler revision. Include the requirement, stable case ID, expected outcome,
suite revision, worker profile, result, and evidence location. Show planned
but unenrolled, discovered but unrun, blocked or skipped, failed, and passed
cases explicitly. Report the number of required cases in each state and use
the full required set as the denominator. A milestone closes when its
required cases are individually enumerated, discoverable, and passing in
the appropriate worker profile. Keep the existing LLVM-wrapper regressions
identifiable as wrapper results when they are enrolled.

The first 1A configure checks are enrolled in the
[OpenCTI source suite](../test/opencti/README.md), with separate checks for
RV64 target registration, the existing x86-64 configure route, RV32 rejection,
and rejection of a non-x86-64 host. These cases cover configure and the
generated make setup. Linux backend builds and loading, and mapped WHIRL,
still require their own implementation and acceptance checks.

The driver and generated table increment adds OpenCTI cases for default and
explicit option handling, out-of-scope ISA and ABI requests, consistent
generated table contents, and repeatable generation. The driver emits the
canonical tuple through `-TARG:isa=rv64im:abi=lp64:processor=generic`.
The tables cover integer ALU, M-extension arithmetic, loads and stores,
control transfer, and shared compiler pseudos needed by target-info clients.
The generic resource row is a one-issue initialization model. Binary
decoding, object emission, and tuned scheduling are deferred.

The backend configuration now selects the same tuple and has an
`Initialize_Targ_Info` hook. The RV64 mapped-image reader verifies the
ELF64 class, little-endian encoding, `ET_IR`, RISC-V machine ID, and
integer ABI flags before it maps WHIRL tables. The target writer uses the
same machine ID and flags. The OpenCTI header, native backend-load, and
separate `ir_b2a -st -src` checks now run on the local Linux/amd64 worker.

## Milestone 2 review checkpoint

The [coverage inventory](../test/opencti/rv64-m2-coverage.csv) records 60
enrolled scalar behavior cases and the shared CG gate. The
scalar path consumes lowered WHIRL, binds LP64 registers, allocates stack
slots through shared data layout and selects target instructions for the
generated printer. Its static medany fixtures now verify an initialized
compiler-emitted U8 word, external resolution, and rejection of invalid
relocation pairs and distance. The call fixtures check `gp` and `tp`
against runtime canaries. The execution harness rejects a modified ELF
floating-point ABI claim before running the program.

The native RV64 plugin routes a return of two U8 formals added together
through `Convert_WHIRL_Binary_To_OPs` and shared basic-block LRA. The target
owns LP64 formal and return bindings and emits the allocated OPs. The
frameless leaf allocates caller-saved registers, and common LRA removes the
return copy when it assigns the sum to `a0`. The other admitted fixtures
continue to use the scalar route of the same plugin.

OpenCTI discovers `asm-shared-op-allocation.case` through
`Regression/Open64`. The gate runs carry and wraparound in QEMU and
correlates the unassigned U8ADD result or input TN in expansion with its
assigned register in the shared LRA trace. The native build and this gate
passed on the Linux/amd64 worker.

## Milestone 3 Integer LP64 interoperability

Open64 compiles mapped WHIRL at `-O0` and emits RV64IM/LP64 assembly. GCC
9.4.0 independently compiles the companion C fixture at `-O2`. Each case
assembles both outputs, inspects ELF and call relocations, and links a static
QEMU executable with relaxation disabled. The OpenCTI cases cover both
Open64-caller/GCC-callee and GCC-caller/Open64-callee link directions.

| OpenCTI case prefix | ABI behavior |
| --- | --- |
| `lp64-interop-` | Two fixed unsigned XLEN arguments, a scalar result with carry and unsigned wraparound, and inputs live across an external call |
| `lp64-interop-stack-` | Ten unsigned XLEN arguments, with argument positions nine and ten stored at 0(sp) and 8(sp) |
| `lp64-interop-vararg-` | Seven named unsigned XLEN arguments and two unnamed words spanning a7 and the incoming stack, with full-width register saves |
| `lp64-interop-pair-` | One aligned two-word by-value integer aggregate split between a7 and 0(sp) |
| `lp64-interop-return-pair-` | An aligned two-word integer aggregate returned in a0/a1 |
| `lp64-interop-hidden-` | An aligned three-word integer aggregate returned through the implicit first address, with guard words on both sides of the destination |

The assembly probes check 16-byte stack alignment at the external callee,
stack restoration at the executable entry point, and the saved-register and
reserved-register canaries. The existing RV64 cases cover mandatory OP
allocation, large stack frames, signed displacement limits, branch expansion,
out-of-range branch diagnostics, and PC-relative relocation pairing. Retain
each OpenCTI case's assembly, `ir_b2a -st -src` listing, lowering trace, ELF
header, relocations, linked disassembly, and QEMU result.

The native emitter currently accepts the reviewed integer procedure shapes.
The aggregate classifier handles contiguous naturally aligned XLEN integer
fields. Large by-value aggregate arguments that require caller-owned copies,
other field layouts, and variadic arguments outside the scalar unsigned XLEN
subset remain diagnostic. Procedure bodies must also match the supported
lowered forms. This milestone establishes freestanding interoperability
within that subset. The hosted and full ABI remain later work.

## Milestone 4 Optimized native CG

The mapped-WHIRL driver uses the existing phase selection. At `-O0` and
`-O1` it invokes native CG without WOPT or LNO. At `-O2` it runs WOPT then
CG. At `-O3` it runs LNO, WOPT, then CG. The RV64 LNO target hooks provide
structural integer cost estimates from the generated generic processor
table. Its one-issue model represents compiler scheduling resources.

Shared lowering provides the entry copies into WOPT-promoted PREGs.
Register-only integer expressions use shared WHIRL-to-OP expansion and
local allocation. At `-O2` and `-O3`, the allocated leaf block goes through
the shared local scheduler with physical-register dependencies and the
return ordered after the block. Either `-CG:local_sched=off` or
`-CG:post_local_sched=off` disables that pass. The optimized branch and
countdown path lowers local control flow and assigns virtual PREGs to
shared frame slots across the edges. Each local transfer fits the RV64
branch or JAL encoding, and the emitter restores SP at every return.

The OpenCTI optimization matrix uses the same mapped fixture and QEMU
oracles at all four levels. It covers a constant leaf, XLEN carry and
wraparound, unsigned word widening, signed and unsigned ordering, integer
multiply, divide and remainder, a structured countdown, and a scheduled
expression with independent producers. Its trace checks distinguish
WOPT, LNO, allocation and local scheduling. Separate cases check the CG
option controls and retain binary WHIRL outputs from the standalone WOPT
and LNO phases. The machine-code checks cover integer ELF flags, linked
relocations, scheduling dependencies and aligned stack slots.

The certified optimized path is the scalar arithmetic and control-flow
subset exercised by the matrix. Other optimized procedure shapes can
require additional lowering support. The Milestone 3 ABI cases continue
to use the assembly-first `-O0` paths. The generic scheduling table and
QEMU results establish functional behavior. Release performance
measurements require a matched compiler build and a defined processor.

## Milestone 5 Hosted RV64GC and LP64D

The first increment enables `-march=rv64ima -mabi=lp64`, also available as
`-TARG:isa=rv64ima:abi=lp64`. RV64IM is the default. The driver forwards the
selected ISA and the backend retains it when reading mapped integer LP64
WHIRL. The two profiles share the integer register file and mapped image
header contract.

The initial A-extension procedure reads a naturally aligned unsigned
64-bit object, adds an unsigned 64-bit delta, and returns the old value for
the legacy `__sync_fetch_and_add` intrinsic. Target info describes the
`amoadd.d.aqrl` instruction as a side-effecting eight-byte load and store.
The CG phase binds the operands and return through LP64, builds the OP,
and passes the leaf block through shared local allocation. The atomic
serves as a scheduling barrier. The WOPT path can use pointer and delta
PREGs copied from the entry formals.

OpenCTI verifies the target option forms and independent table regeneration.
It checks the encoding `0x06b5352f` and runs the same mapped leaf at `-O0`
through `-O3` in QEMU. A separate GCC procedure from the same C source
exercises the same old-value, new-value, guard-word, and stack assertions.
The default profile rejects the atomic image and RV64IMA rejects the
unsupported fence intrinsic. These execution checks use a static,
freestanding caller and cover single-thread observations.

The hosted profile is `-march=rv64gc -mabi=lp64d`. Its mapped image
uses the ELF double-float ABI flag and a dedicated FPR PREG range.
The mapped sections and WHIRL operators are shared with the integer
profiles. Integer LP64 images keep their original virtual PREG base.

The LP64D simulator assigns mixed named arguments independently in
`a0`–`a7` and `fa0`–`fa7` and returns real scalars in `fa0`.
Generated F/D tables cover scalar arithmetic and register copies.
OpenCTI runs F4 division and F8 addition through shared expansion and
local allocation at `-O0` through `-O3`. The reference checks include
signed zero, rounding toward positive infinity, and the divide-by-zero
flag. The hosted forwarding case checks an integer, double, integer
signature in both call directions.

The hosted program links with a pinned GNU toolchain and a Linux LP64D
sysroot. It loads Open64 assembly as a shared library with `dlopen`,
calls a GCC function through the PLT, and checks preemption of a global
through the GOT. An initial-exec TLS probe checks separate values in
two threads. Two workers contend on a native `amoadd.d.aqrl` and check
that every returned old value is unique. The same binary checks
`amoxor.d.aqrl` and an explicit `fence rw,rw` for the supported legacy
sync intrinsics.

Explicit `-CG:compressed=on:link_relax=on` enables assembler compression
and linker relaxation in the admitted LP64D floating procedures.
Their layout excludes distance-sensitive local branches. OpenCTI checks
the 16-bit return, the call relocation and its relaxation marker,
and the linked `jal` to the PLT entry. The same test reads the
DWARF line entry from the original source and walks the saved return
address across the Open64 frame from a GCC callback.

The native Clang frontend compiles a RISC-V C procedure to its own
mapped WHIRL image. The source-route check retains the Clang AST,
the `ir_b2a -st -src` listing, the WN-to-OP trace, and the GNU-assembled
ELF that runs in QEMU. Build it as `clangfe` with the Clang and LLVM
development libraries and select the RISC-V triple and LP64D ABI.

This gate covers admitted scalar code and direct mixed-register
forwarding. Other ABI layouts, floating stack arguments, other TLS
models, additional atomics and C11 orderings, and full variable-level
debugging remain outside the certified scope. Code generation still
produces assembly. GNU binutils and GCC supply the object and hosted
link steps.

## Milestone 6 First RVV loop

The initial RVV path selects ratified V 1.0 with
`-march=rv64gcv -mabi=lp64d`. The driver forwards the ISA selection to
the backend, and the mapped image records the ordinary LP64D calling
convention. The frontend emits the existing scalar WHIRL operators
and types for the C input.

The `-O0` array-add entry takes a writable `restrict`-qualified
U32 destination, two U32 source pointers, and an unsigned XLEN element
count. It returns the original count. CG checks the lowered loop and
its only store, the two unit-stride loads, the unsigned induction
condition and step, and the return before emitting any usable assembly.
The source pointers may alias each other. For a defined execution the
restricted destination cannot overlap an accessed source element.

The vector block uses `vsetvli` with `e32,m1,ta,ma`, two `vle32.v`
instructions, `vadd.vv`, and `vse32.v`. Local allocation selects
single caller-saved vector registers. Register metadata uses the
minimum register size and hardware VL determines the number of
elements processed. The scalar loop exits before accessing memory
for a zero count, subtracts returned VL, and advances every address
by four times VL. Its vector block bypasses scheduling and fixed-width
memory-dependence queries.

OpenCTI checks explicit feature selection, assembly and object encodings,
and rejection of a missing destination qualifier. A separate GCC-built
scalar oracle checks both confirmed VLEN 128 and VLEN 256 in QEMU,
including zero count, vector-length boundaries, uneven tails, modulo
32-bit results, source aliasing, and unchanged input and guard elements.
### Masked U32 array add

The masked entry inserts a naturally aligned, nonvolatile U32 mask
pointer before the count and guards the add and store with
`mask[index] != 0U`. CG verifies that the lowered conditional skips
the one store and its two data loads, then rejoins at the same induction
step. It retains the writable `restrict` destination and returns the
original count.

For each chunk, a unit-stride load reads the mask words and
`vmsne.vi v0, ..., 0` constructs the hardware predicate. The two
data loads, add, and store consume the same explicit v0 operand.
Local allocation reserves v0 for this predicate. All four pointers
advance by the hardware-selected VL times four. The agnostic register
policy is safe because the masked store commits only active lanes.

The OpenCTI assembly check verifies the predicate, masked instructions and
VL steps, with an additional rejection check for the inverted predicate.
At VLEN 128 and 256 the GCC-built scalar oracle checks mixed, all-enabled,
and all-disabled masks, guards, partial chunks, high-bit mask values, and
arithmetic wrap. An active lane lies immediately before an inaccessible
disabled lane in separate input and output checks, so speculative data
access to that disabled lane would fault.

### Masked and unmasked U64 array add

The same lowered loop accepts naturally aligned U64 data and, when
present, a U64 mask array. Any nonzero mask word enables its lane.
The validator requires matching element types for every array and
checks the eight-byte stride on each lowered address. The destination
contract, scalar count, and return value follow the U32 forms.

The U64 block selects `e64,m1,ta,ma` and uses `vle64.v` and
`vse64.v`. The add and mask comparison use the configured element
width. In the masked form the unmasked load of the mask words feeds
`vmsne.vi`, then both data loads, the add, and the store use `v0.t`.
The returned VL controls the eight-byte pointer steps in both forms.

OpenCTI checks each form's assembly and runs it at confirmed VLEN 128
and 256. The scalar reference checks carry across bit 31, modulo-64-bit
wrap, register-sized and partial chunks, and zero count. Masked checks
include nonzero masks with zero low halves and disabled reads and
writes at a protected page. The mixed-width case diagnoses a U32 mask
on the U64 loop before publishing assembly.

The gates cover `-O0` U32 and U64 array add with LMUL=1. Mixed-width
data or masks, other operations and predicate forms, general
vectorization, scalable spilling, and the vector calling-convention
variant remain later work.

## RV32I/ILP32 scalar checkpoint

The existing RISC-V driver selects `rv32i/ilp32` and invokes clang2whirl
with the RV32 source ABI. The existing mapped WHIRL writer emits ELF32.
The backend selects the generated ILP32/RV32I/generic tuple, then uses
shared procedure initialization, expansion, CFG, allocation, stack layout,
assembly emission and finalization. Four-byte address initializers retain
the common storage and initializer traversal. PIC uses PC-relative GOT
references, with four-byte GOT loads and no per-procedure GP setup.

The freestanding `-O0` gate covers word-sized scalar integer and pointer
operations, signed and unsigned branches, loops, direct and indirect
calls, narrow scalar returns, arguments beyond the eight register slots,
and GCC interoperability. Software arithmetic helpers, multi-register and
aggregate passing, and exception handling remain future scalar gates.
XCValu and XCVmac can proceed on this base. XCVelw has a separate memory
and event contract. All vector implementation stays deferred.

## Scalar CORE-V on RV32/ILP32

The `rv32i_xcvalu` and `rv32i_xcvmac` profiles use the existing shared
RV32/ILP32 backend. A single extension is selected per profile. The processor
tuple selects a conservative scheduling table for that subset. The source
interface follows the OpenHW builtin contract and GCC 14.3's observed
types and instruction selection. Reserved spellings map to private
frontend declarations to avoid conflicts with Clang's partial implementation.

The mapper uses existing typed WHIRL intrinsic call and parameter nodes.
It appends intrinsic IDs and retains the existing ELF32 image layout. The
backend uses the phase-selected ISA to interpret the target intrinsics.
Shared WHIRL-to-OP expansion evaluates arguments and retains constants
through the existing target immediate hook. XCValu normalized add/subtract
selects an immediate or register shift form. XCVmac normalized operations
require a five-bit constant. A tied accumulator is an explicit input and
result with one TN, so shared allocation and spilling preserve the read and
write in the same register. The assembler prints that register once.

The `-O0` gate checks the 21 original scalar XCValu and XCVmac fixtures
against pinned GCC 14.3.0. Positive cases retain `ir_b2a -st -src`, allocation
traces, assembly, and LLVM-assembled ELF32 objects. Diagnostic cases check
the source line and error or warning category. The installed RV32 QEMU
does not execute these CORE-V instructions. Native runtime verification
remains pending. XCVelw and all vector work keep their separate scope.

[OpenHW builtin contract](https://github.com/openhwfoundation/core-v-sw/blob/master/specifications/corev-builtin-spec.md)
· [OpenHW instruction encodings](https://github.com/openhwfoundation/cv32e40p/blob/master/docs/source/instruction_set_extensions.rst)

## Next Steps After the First RVV Gate

**Current priority decision.** Defer all new vector implementation,
including fixed-size vectors, scalable RVV, shuffle, vector ABI variants,
auto-vectorization, and CORE-V packed SIMD. The steps below describe the
later RVV work. During the deferral, qualify CORE-V fixtures separately at
their declared RV32/ILP32 profile using GCC as the external reference.
Review the [fixed-size vector WHIRL and shared CG proposal](OPEN64-RISCV-FIXED-VECTOR-DESIGN.md)
before starting vector implementation.

1. Qualify the admitted cases on RVV 1.0 hardware. Run the same OpenCTI
   correctness oracles at the board's advertised VLEN. Collect the CPU
   and ISA identities, tool versions, ELF attributes, and failing seeds
   or diagnostics. Keep native performance measurements separate from
   emulator correctness. Benchmark lengths around VLMAX and across
   multiple chunks against scalar Open64 and vectorized GCC builds.
2. Review the RVV operation boundary before expanding the admitted
   subset. The current target-specific CG recognizer provides executable
   bring-up fixtures. Define the explicit RVV operation and its operand,
   type, and memory-effect contracts for direct lowering. Put conversion
   from general scalar C loops under the canonical loop vectorizer at
   `-O3`, with alias, dependence, and profitability checks and scalar
   fallback. Exercise the optimization level boundaries independently.
3. Expand lane widths, operations, and mask representations one family
   at a time. Start with unit-stride cases and keep explicit alignment,
   legality, and inactive-lane memory contracts. Add positive and
   negative encoding tests and scalar differential oracles for tails,
   carry, predicate values, and guard pages at multiple VLENs.
4. Make `vl`, `vtype`, and `v0` dependencies visible to shared
   scheduling and allocation before introducing movable RVV operations.
   Validate vector state across basic blocks and calls, register-group
   overlap and pressure, and scalable spills and reloads with forced
   register-pressure cases.
5. Qualify the vector calling-convention variant independently of
   scalar LP64D. Add two-way GCC interoperability for vector arguments
   and results, preservation across non-leaf calls, scalable frame
   layout, unwind, and debug records. Keep explicit admission for each
   supported ABI and instruction-set tuple.
6. Add an isolated build-and-OpenCTI job to CI. Publish both passing
   and failing case source, commands, assembly, disassembly, QEMU
   results, and source-correlated WHIRL evidence for review. Use the
   exact tested compiler revision and toolchain identities in the job
   receipt.

## Validation artifacts

Use a separate host-visible directory under `artifacts/riscv-cg/` for each
milestone and fixture. Bind-mount the designated directory when running in
Docker. Record the tool paths and versions, build and host identities,
compiler options, selected tuple, and code model with the commands. Retain
fixture source at the recorded DST path, the completed `.B`, output from
`ir_b2a -st -src leaf.B leaf.T`, phase traces, assembly, ELF inspection output,
executable, diagnostics, and checksums as applicable. Rename driver-produced
`leaf.t` to a non-colliding descriptive name before writing `leaf.T` on a
case-insensitive filesystem. Publish complete `.B` files atomically. Keep
failure logs and retain the most recent run's evidence until the next run of
that fixture. Report absolute host paths, including a direct trace link and a
representative excerpt when a trace is part of acceptance.
