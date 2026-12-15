# Open64 atomic intrinsics at `-O0`

Design for review · December 8, 2026

**Proposal.** Define one atomic contract for Clang-to-WHIRL and shared code generation. Each backend supplies the instructions, fences, alignment rules, and lock-free widths for its target. Implement RV64 first and use x86-64 and SimpLight to review the shared boundary.

## Requirement and evidence

The OpenCTI ledger has **33 RV64 atomic admission failures**. The mapped WHIRL shows 15 word compare-exchange cases, 10 halfword add-and-fetch cases, six byte or halfword inline-atomic cases, one word fetch-add in an interrupt handler, and one word store. All 33 were screened as `rv64gc` with LP64 or LP64D. The Ztso-named cases therefore provide baseline compile evidence. Their upstream Ztso assembly expectations are separate. The screen used compiler commit `5287c6e4ba`. [OpenCTI compile-screen reproduction](../test/opencti/groups/Regression/riscv-gcc-regression/README.md#compile-coverage)

| Source operation | Required observable behavior |
| --- | --- |
| Fetch-op, op-fetch, exchange | Perform one indivisible read-modify-write. Return the old value for fetch-op and exchange, or the new value for op-fetch. Integer arithmetic wraps at the object width. The update still occurs when the result is discarded. |
| Compare-exchange | Compare at the object width. On success, write the desired value and return true. On failure, leave the target unchanged, write the observed value to `*expected`, and return false. Strong compare-exchange retries a failed reservation. Weak compare-exchange may fail spuriously and may use the strong implementation. |
| Store and ordering | Store exactly the object width. Carry relaxed, acquire, release, acquire-release, and sequentially consistent ordering as applicable, with separate success and failure orders for compare-exchange. Treat consume as acquire. Preserve the documented legacy `__sync` contracts, including acquire test-and-set and release unlock. |

The saved campaign's RV64 admission gate accepted only two doubleword legacy RMWs and `__sync_synchronize` on A profiles. The CG implementations then expect specific leaf shapes. The saved compare-exchange conversion emitted `BOOL_COMPARE_AND_SWAP_I4` with a loaded expected value and omitted the failure writeback. Widening the admission gate would leave the observable C/C++ behavior incomplete even if assembly were produced. OpenCTI case `00069-amo-table-a-6-compare-exchange-1` shows `I4I4ILOAD` of the expected value, then `BOOL_COMPARE_AND_SWAP_I4` and `RETURN` with no intervening `ISTORE`. [RV64 admission](../osprey/be/be/driver.cxx#L2215) · [Frontend conversion](../osprey/clang2whirl/c2w_builtin.cxx#L1347)

## Design

**Shared semantics.** Reuse `OPR_INTRINSIC_CALL`, existing intrinsic IDs, typed `PARM` operands, and the existing return-PREG convention. Decode each admitted form by ID and operand count into its operation, width, alignment, result kind, and order operands. Keep the legacy operand forms readable. For modern compare-exchange, propose the existing value-returning CAS family with five operands `(address, expected_value, desired_value, success_order, failure_order)`. The frontend evaluates the source operands once and saves the expected address. It compares the observed CAS result with the saved expected value and stores the observed value to `*expected` only on failure, even when the Boolean result is unused. This first form uses strong CAS and still evaluates the source `weak` operand. Diagnose old six-operand Boolean CAS images on the new route and require source regeneration because the old image lacks the failure store. Enable the ordered form only on backends that check and consume it. [Existing intrinsic definitions](../osprey/common/com/intrn_entry.def#L1998)

Validate order by operation, including invalid failure orders and success/failure pairs. Keep constant orders through instruction selection. For a dynamic order, evaluate it once and dispatch to the operation-specific ordering sequences, following Clang. Use conservative compiler memory effects for the initial `-O0` path so an atomic cannot be removed, duplicated, or moved across other memory operations. Generic aggregate, misaligned, and wider-than-64-bit atomics take a capability diagnostic in this increment. [GCC `__atomic` contract](https://gcc.gnu.org/onlinedocs/gcc/_005f_005fatomic-Builtins.html) · [GCC legacy `__sync` contract](https://gcc.gnu.org/onlinedocs/gcc/_005f_005fsync-Builtins.html) · [LLVM atomic semantics](https://llvm.org/docs/Atomics.html)

**RV64 lowering.** For naturally aligned word and doubleword RMWs on A profiles, select AMOs where the operation and order have a direct mapping. Compute a new-value result from the AMO's old value and the original operand without a second load. Normalize `.w` results and CAS operands to the same 32-bit representation before comparison or ABI extension. Use an ordered, naturally aligned store for `ATOM_STORE_N_4`. Choose one documented RVWMO mapping for fences, AMOs, stores, and CAS together, including the CAS mismatch path, and check atomic ABI compatibility with LLVM objects. [RVWMO mappings](https://docs.riscv.org/reference/isa/v20260120/unpriv/mm-eplan.html#_code_porting_and_mapping_guidelines) · [RISC-V atomic ABI](https://github.com/riscv-non-isa/riscv-elf-psabi-doc/blob/master/riscv-elf.adoc#tag_riscv_atomic_abi-14-uleb128version)

Use constrained LR/SC for CAS, NAND, and masked byte or halfword updates on baseline A where supported. Prepare the aligned word address and mask before LR, preserve neighboring bytes, and extract the result at the source width. Require a valid aligned containing word in ordinary memory. Carry the sequence as a side-effecting CGIR pseudo with explicit inputs, result and scratch registers, then expand after allocation and any scheduling that could split it. Check the emitted loop against the ISA's 16-instruction and instruction-class constraints, including absence of spill or reload inside the reservation. [A extension and LR/SC progress](https://docs.riscv.org/reference/isa/v20240411/_attachments/riscv-unprivileged.pdf#page=91) · [LLVM late atomic expansion](https://releases.llvm.org/15.0.0/docs/Atomics.html)

**Reference design.** Use Clang 23.1.7 as the pinned source-to-LLVM-IR and
assembly reference. LLVM distinguishes effectful atomic loads, stores,
read-modify-write operations, compare-exchange and fences. Match the RISC-V
A6S mapping for each admitted order. Keep reservations constrained by
late expansion after register allocation. GCC fixtures provide regression
inputs. The implementation and link checks use native instructions and LLVM
tools. [LLVM atomic code generation](https://llvm.org/docs/Atomics.html) ·
[LLVM RISC-V atomic ABI](https://github.com/llvm/llvm-project/blob/main/llvm/docs/RISCVUsage.md#atomics-abis)

### Completed access increment

RV64GC/LP64D has straight-line `-O0` support for aligned byte, halfword,
word and doubleword loads and stores with constant legal orders. The existing C11 value and
GNU by-address forms share one access expansion. A discarded atomic load
still performs the memory access. Preserve the source access order and the
logical mapping of formal homes into the fixed frame. The smallest
unprivileged profile continues to diagnose mapped atomic operations.

| Access | A6S sequence |
| --- | --- |
| Relaxed load | `lb`/`lbu`, `lh`/`lhu`, `lw`, or `ld` |
| Consume or acquire load | Load followed by `fence r,rw` |
| Sequentially consistent load | `fence rw,rw`, load, `fence r,rw` |
| Relaxed store | `sb`, `sh`, `sw`, or `sd` |
| Release store | `fence rw,w` followed by the store |
| Sequentially consistent store | `fence rw,w`, store, `fence rw,rw` |
| Acquire, release, acquire-release, sequentially consistent thread fence | `fence r,rw`, `fence rw,w`, `fence.tso`, and `fence rw,rw`, respectively |
| Signal fence | Compiler-only barrier |

The by-address store reads its value before the leading fence. The
by-address load writes its output after the trailing fence. The OpenCTI
case compares these sequences with Clang at `-O0` and executes the linked
Open64 and Clang objects under QEMU. The single-hart harness covers value
representation and guard words. The instruction comparison verifies the
A6S ordering. [Ordered access check](../test/opencti/groups/Regression/RISCV64OrderedAtomics/Src/check.sh)

### Completed native RMW increment

The RV64 `-O0` leaf path now supports naturally aligned word and doubleword
exchange, add, subtract, AND, OR, and XOR with constant orders. It decodes
the old-value and new-value WHIRL forms through the same header used by
admission. Subtraction uses AMOADD with an operand negated at the access
width. A new-value operation computes its result from the returned old
value and the original operand. Discarded results still execute the AMO.

Clang selects plain, `.aq`, `.rl`, or `.aqrl` according to the source
ordering and uses `.aqrl` for sequentially consistent RMWs. OpenCTI checks
the assembled sequence and runs a shared-memory counter with a Clang
worker and the candidate worker. The separate reservation-loop path handles word and doubleword NAND. [Native RMW checks](../test/opencti/groups/Regression/RISCV64AtomicRMW/Src/check.sh)

### GNU by-address exchange

The four-operand exchange intrinsic reads the desired value from its
pointer before generating the same native AMO or masked reservation as
the scalar spelling. After the atomic update it stores the observed old
value through the source output pointer. Output/input aliasing preserves
the requested value and carries the previous value back to the caller.

OpenCTI verifies all four widths, LLVM instruction selection and order
suffixes, storage guards, and aliased desired/result addresses under QEMU.
[By-address exchange checks](../test/opencti/groups/Regression/RISCV64AddressExchange/Src/check.sh)

### Completed word and doubleword NAND increment

A NAND pseudo models the observed value and a separate early-clobber
scratch. Local allocation keeps both distinct from its value and address
inputs. After allocation the emitter produces one LR, two integer ALU
instructions, one SC and the status retry branch. The word and XLEN
forms match LLVM's order suffixes for each admitted constant order.
OpenCTI decodes the five instruction window and runs mixed-compiler
shared-memory updates under QEMU. [Reservation checks](../test/opencti/groups/Regression/RISCV64AtomicRMW/Src/verify-reservations.py)

### Completed byte and halfword read-modify-write increment

The existing integer RMW intrinsics now use LLVM's masked baseline
RV64GC lowering for aligned byte and halfword operands. Clear the low
two address bits to find the containing word and prepare a shifted
lane mask. Masked AND, OR and XOR use word AMOs with identity bits
outside the lane. Add, subtract, exchange and NAND carry one
early-clobber pseudo through allocation for late LR/SC expansion.
The update is merged with the old word under the lane mask before SC.
The return path extracts and extends the selected old or new lane
through the LP64 register without another memory access.

OpenCTI matches nine memory-instruction sequences with Clang, checks
the six encoded reservation windows, and verifies all byte lanes,
both halfword lanes, carry isolation, and full-register return bits
under QEMU. The ten upstream subword add fixtures pass a pointer where
a halfword is required. Clang diagnoses this source conversion and
Open64's compile screen stops at the invalid-width WHIRL operand.
[Masked atomic checks](../test/opencti/groups/Regression/RISCV64MaskedAtomicRMW/Src/check.sh)

### Completed word and doubleword compare-exchange increment

Ordered CAS reuses the existing five-operand value-returning WHIRL and
its conditional failure writeback. The scalar CFG emitter binds formals
and temporary PREGs to their fixed-frame homes and emits the compare and
failure-only store without an optimization pass. The RV64 pseudo has
early-clobber outputs for the observed value and reservation status.
The late four-instruction loop bypasses SC on mismatch and retries when
SC fails. The weak form may use this same strong sequence.

Use the LLVM RISC-V A6S mapping for the combined success and failure
order requirements, including release on success and acquire on failure.
OpenCTI verifies the encoded branches, register interactions, word and
XLEN values, and GNU by-address and discarded-result forms. Open64 and
Clang pass the same freestanding QEMU caller. Fourteen upstream
compare-exchange inputs pass the RV64GC compile screen, including cases
named Ztso screened for baseline RV64GC. The `pr114130.c` case was
closed by the scalar-local increment below. [Native CAS checks](../test/opencti/groups/Regression/RISCV64NativeCompareExchange/Src/check.sh) · [LLVM RISC-V atomics](https://github.com/llvm/llvm-project/blob/main/llvm/docs/RISCVUsage.md#atomics-abis)

### Scalar locals around compare-exchange

The RV64 O0 CAS CFG path now reserves existing automatic scalar
symbols in the normal frame allocator and preserves their stored
widths. A lowered conditional expression evaluates only the chosen
arm at runtime and joins at a common result register. This is semantic
lowering with the same mapped WHIRL and no cross-block optimization.

OpenCTI passes the original `pr114130.c` compile screen at RV64GC/LP64.
A separate LLVM/QEMU fixture verifies by-address values, failure
writeback to a scalar local, both conditional arms, and a null pointer
in the unselected arm. The replay of the 33 saved atomic admission
inputs has 16 compile passes and 17 remaining failures. The failures
include ten pointer-to-integer inputs that Clang also rejects, six
legacy or mixed-body atomic cases, and one interrupt-handler case
whose upstream skip rule mentions O0.
[OpenCTI local CAS checks](../test/opencti/groups/Regression/RISCV64NativeCompareExchange/Src/check.sh)

### Completed byte and halfword compare-exchange increment

The byte and halfword CAS forms use the existing five-operand WHIRL
and failure-only writeback. The LLVM-compatible word reservation
compares the masked old lane with the shifted expected lane. On a
match it merges the desired lane into the containing word and attempts
SC. On a mismatch it leaves the word alone. Both outcomes extract the
observed lane for the existing WHIRL result. Failed reservations retry
before the observed value can escape the loop.

OpenCTI checks the eight-instruction machine window, the same-address
LR/SC pair, order suffixes, and old-value writeback. QEMU covers all
four byte positions, both halfword positions, signed values, GNU
by-address operands, and a discarded result using the same oracle for
both compilers. The word and XLEN forms remain active controls.
[Masked compare-exchange checks](../test/opencti/groups/Regression/RISCV64NativeCompareExchange/Src/check.sh)

### Completed implicit C11 increment

On RV64, Clang-to-WHIRL preserves sequential consistency for implicit
integer atomic reads, assignments and the supported increment/decrement
and compound updates. The frontend uses the existing typed intrinsic IDs.
A used assignment expression yields the captured value sent to the store.
Integer compound operations that require compare-exchange remain diagnosed
until that lowering is available. The C11 forms share the native access
and RMW routes described above. The assignment value currently has a
mapped-WHIRL check. [Implicit atomic checks](../test/opencti/groups/Regression/RISCV64ImplicitAtomics/Src/check.sh)

### C11 atomic flag and lock-free queries

Clang's `<stdatomic.h>` implements flags as an atomic scalar member.
After shared lowering, a direct field reference carries a record
pointer and, where present, a constant byte displacement. The atomic
binder checks alignment of the effective address and uses the existing
masked exchange and byte-store paths. OpenCTI compares LLVM order
selection and verifies standalone flags, flags at a nonzero record
offset and untouched neighboring storage under QEMU.

Size-only `atomic_is_lock_free` queries for 1, 2, 4 and 8 bytes use the
same target result as Clang on RV64GC. The direct `-O0` query returns
true and needs no runtime helper. Dynamic sizes and other query
contracts remain outside this increment.
[OpenCTI stdatomic checks](../test/opencti/groups/Regression/RISCV64StdAtomics/Src/check.sh)

### Wide atomic diagnostic

The RV64 mapper checks source storage width before scalar WHIRL type
conversion. The previous mapclang output for an atomic unsigned i128
load emitted a single 64-bit `ld`, whereas LLVM retained a 128-bit
atomic load. C11, GNU by-value and by-address, and legacy wide
operands now report the same diagnostic and leave no mapped image.
Wide execution needs a 128-bit WHIRL value and ABI path plus an
LLVM-compatible atomic lowering or runtime.
[OpenCTI wide atomic checks](../test/opencti/groups/Regression/RISCV64WideAtomicDiagnostic/Src/check.sh)

## Implementation order and file ownership

The [shared-CG design](OPEN64-RISCV-SHARED-CG-DESIGN.md) replaces the
standalone RV64 generator. Historical RV64 assembly and QEMU results in this
plan describe that earlier generator. Requalify code generation through
shared CG as each atomic operation is migrated.

| Step | Files | Change and review gate |
| --- | --- | --- |
| 1. WHIRL contract | `osprey/clang2whirl/c2w_builtin.cxx`, `osprey/common/com/intrn_entry.def`, proposed `osprey/common/com/atomic_intrinsic.h` | Fix compare-exchange construction and document ordered and legacy operand forms. Share a small header-only decoder between admission and CG. Verify result handling, conditional writeback, and order operands with `ir_b2a -st -src` on RV64 and x86-64. Use the existing intrinsic numbering and mapped-image layout. |
| 2. Word operations and admission | `osprey/be/cg/whirl2ops.cxx`, `osprey/be/cg/cgexp.h`, `osprey/be/cg/RISCV/{expand,cgtarget}.cxx`, `osprey/be/cg/RISCV/cgtarget_arch.h` | Route admitted statements through TN/OP expansion and shared allocation, including address-taken formals, locals, globals, and used or discarded results. The existing `Exp_Intrinsic_Call` interface exposes just three operand TNs. Add a path for the decoded atomic request before that legacy dispatch and call it from shared WHIRL-to-OP expansion. Add word RMW and store first, then word and doubleword CAS. Keep the gate tied to operations, orders, and procedure shapes actually supported. |
| 3. ISA tables and subword | `osprey/common/targ_info/isa/RISCV64/{rv64_ops.h,isa_subset.cxx,isa_operands.cxx,isa_properties.cxx,isa_pack.cxx,isa_print.cxx}`, `osprey/be/cg/RISCV/expand.cxx` and the target simulated-OP hooks | Generate and check AMO, fence, LR/SC and pseudo descriptions. Add the late expansion and subword mask logic. Inspect TOP operand roles, access width, side effects, encodings, and final instruction sequences under register pressure. |
| 4. Coverage and ledger | `test/opencti/groups/Regression/Open64/RISCV64/{tmconfig,Src/,Masters/}`, `test/opencti/groups/Regression/riscv-gcc-regression/{regression.py,FIXED-FAILURES.md,fixed-cases.csv}` | Enroll source-to-WHIRL, assembly, QEMU, and rejection checks. Rerun all 33 at `-O0` and update the symptom, root cause, and verified fix with case IDs. Record projected compile passes separately from upstream Ztso, inline-policy and interrupt-ABI coverage. |

The SimpLight counterpart is `osprey/be/cg/SL/expand.cxx`, which classifies legacy widths and old/new results and provides the existing `Exp_Intrinsic_Call` boundary. `osprey/be/cg/x8664/expand.cxx` provides a second backend reference and a candidate for adopting the shared CAS contract through its existing `cmpxchg` expansion. Run a non-RV64 mapped-WHIRL contract check and an x86-64 legacy codegen control. RV64 AMO encodings, reservation handling, and masked subword expansion follow the RV64 ISA. [SimpLight expansion](../osprey/be/cg/SL/expand.cxx#L4576) · [x86-64 expansion](../osprey/be/cg/x8664/expand.cxx#L10588)

Keep the existing doubleword fetch-add, XOR and fence fixtures as controls. In QEMU, check wraparound, unused results, CAS success and failure writeback, sign-bit-set word operands, adjacent-byte preservation, contention, and release/acquire message passing. Verify rejection for an RMW on RV64IM and for unsupported alignment. Check ordering sequences against the ISA mapping as well as running QEMU. Retain the `.B`, source-interleaved `.T`, CG trace, assembly, disassembly, and execution logs. Keep the original `-mno-inline-atomics` helper-call expectation and interrupt prologue in the ledger as distinct follow-up requirements. Start higher-optimization validation after the `-O0` gate passes.
