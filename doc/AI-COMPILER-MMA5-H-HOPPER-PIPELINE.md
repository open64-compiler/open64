# MMA5-H: Bounded Hopper Pipeline And Joint Candidates

## Scope And Defaults

Start from merged MMA4-H PR198, updated `develop` at `ab3afb7d`. VHO owns an
explicit O3 active-PU API, not a new production option. The verified MMA3
F16/BF16 source and existing F32 behavior remain default SIMT. Target timing
remains **unknown**. Synthetic diagnostic ranking never authorizes executable
selection, including a non-overlapping cost envelope.

The implemented increment is a bounded two-slot **batch pipeline**: one
128-thread consumer warpgroup, exact `sm_90a`, 64x64x16 shared/shared atoms,
FP32 accumulator/output, M/N multiples of 64 and positive K divisible by 16.
MMA4 numerical-acceptance freedoms, source identity, alias/storage,
canonical-source verification and lower-level rejection rules remain gates.
There is no F32 narrowing, general frontend hookup or runtime dispatch.

Alternatives are original one-slot cooperative MMA4, two-slot cooperative
packing, and two-slot **one-dimensional bulk TMA** with explicit raw-to-packed
conversion. This is not a tensor-map/transpose recipe: no host tensor-map
descriptor or new kernel formal ABI is required. The old F32 tensor-map CUDA
template is not reused as a second executable source of truth.

This finite-group schedule does not overlap delivery with compute across
batches, promise latency hiding, or keep the fragment persistently in registers
across the K loop. Those remain future refinements, not inferred by `whirl2c`
or the model. Both delivery alternatives and actual two-group compute are
implemented; arbitrary-depth and producer/consumer specialization are not.

## Actual Storage And Protocol

| Choice | Shared storage | Compute and private storage |
| --- | --- | --- |
| MMA4 cooperative | 4096 bytes | One fully waited atom; 32 private F4 values per thread. |
| Two-slot cooperative | 8192 bytes | Two 2048-byte packed A slots and two B slots; up to two committed groups use the same accumulator registers inside one ASM carrier. |
| Two-slot bulk TMA | 16400 bytes | Above packed slots plus 8192 raw bytes and two eight-byte barriers. Per-slot raw A is 64x16 row-major; raw B is 16x64 row-major. |

Each batch covers up to two K steps:

1. Cooperative delivery writes packed slots using ordinary U2 loads/stores.
   TMA elects thread zero to initialize active barriers, proxy-publish their
   initialization, expect 4096 bytes per slot, and issue 64 aligned 32-byte A
   row copies plus 16 aligned 128-byte B copies. Both slots are issued before
   either is waited. The absent odd-tail slot is never copied or consumed.
2. The TMA issuer polls acquire phase-zero completion, invalidates each
   completed barrier, and joins the CTA before raw reads/repacking. A barrier
   is reinitialized only after its prior generation completed and was
   invalidated. **TMA readiness is not MMA completion.**
3. Every thread proxy-publishes packed writes and joins the CTA. The MMA4
   K-major packing, LBO=128, SBO=256 and no-swizzle fragment mapping are
   unchanged. Slot one starts 2048 bytes after slot zero in each allocation.
4. One volatile/memory-clobber ASM carrier loads the private fragment, performs
   the register fence, and issues MMA/commit for each active slot. The same
   32 F32 PTX accumulators carry both dependent updates. There are at most two
   committed compute groups. A uniform one-group branch handles odd tails.
5. Actual `wgmma.wait_group.sync.aligned 0` precedes every fragment store.
   A subsequent CTA reader join precedes packed-slot overwrite, next raw copy
   or accumulator reset. The epilogue preserves unique FP32 output ownership.

Wrong block dimensions, excess X/Y blocks, nonunit grid Z and unaligned inputs
uniformly perform no collective or output work. The caller chooses the retained
SIMT kernel **before launch** if target, policy, shape, storage, resource or
launch obligations do not hold. An invalid launch is not a successful result
or a hidden in-kernel fallback.

Bulk `.shared::cta.global` additionally requires PTX 8.6 and CUDA 12.8.
The retained CUDA 12.8.1 compiler checks both formats; generic `sm_90` is not
admitted as WGMMA support. Mechanism reference: NVIDIA [PTX 8.7 bulk-copy and
mbarrier rules](https://docs.nvidia.com/cuda/archive/12.8.1/parallel-thread-execution/index.html#data-movement-and-conversion-instructions-cp-async-bulk).

## WHIRL Continuity And Verification

Reuse MMA4's ASM constructor, exact-tree comparison, geometry, packing,
fragment mapping, source positions and scalar control-flow builders.
`dsl_wgmma_pipeline_opt.h` exposes runtime-only request/binding/result records.
No new opcode, intrinsic number, type kind, ELF section or binary image layout
is added. WHIRL owns every literal copy, barrier, compute and wait; the existing
CUDA printer only emits it.

Tree ownership, direct kids, effect completeness and structured BLOCK/DO/IF
rules remain intact. `WHIRL.pdf` is absent from this checkout; review uses the
[Open64 WHIRL specification](https://www.mcs.anl.gov/OpenAD/open64A.pdf) and
actual current constructors, never historical ABI sizes. Postchecks cover
exact instructions, all operands/effects, byte-scaled addresses, list links,
generation/acceptance and all guard/packing expressions. Shared WN children
reject. Verification creates no symbol records; an inspection comment is
identity evidence, not an executable action.

Materialization verifies borrowed SIMT before constructing detached work,
postchecks the complete new tree, then publishes once. Rejection leaves the
source and caller output unchanged. Launch/dispatch remains caller-owned;
there are no IPA facts or cross-PU mutations.

## Complete Conditional Model

Reuse MMA2's explicit ranged `DSL_COMPUTE_MODEL_RECORD`, checked arithmetic,
and `DSL_gemm_occupancy`, not peak-rate guesses or another occupancy service.
Four alternatives share one accepted typed source: actual MMA3 GRID SIMT,
one-slot MMA4, two-slot cooperative, and two-slot bulk TMA. Their launch grids
differ as their bodies require; compare complete same-result invocations,
not one SIMT CTA with one 64x64 MMA CTA.

Register reservation is caller-supplied per thread (at least 256 bytes),
including fragment, epilogue, addressing, descriptors and copy temporaries.
Tests use a conservative 384 bytes, not a measured allocation claim. Round RF
and SMEM using the existing ledger, configured residency caps and finite
compute-group capacity. TMEM is zero. Insufficient resources are ineligible;
absent resource description is unknown, not infinite capacity.

The conditional schedule serializes shared, compute, issue, synchronization,
latency and preparation services within each SM. Global traffic shares one
device bandwidth. No per-CTA bandwidth multiplication, latency hiding or
memory/compute overlap is assumed; result latency is charged per atom.
Conservative private-fragment traffic is charged to device/local service,
not shared: 32768 bytes per batch plus initialization/final reads. TMA includes
raw writes/reads, repacking, all 80 issues per atom and readiness joins.
Preparation duration includes descriptor/barrier lifecycle and non-bandwidth
address/packing overheads. SIMT includes per-output loads, both source
conversions and separately rounded FP32 work. Partial columns, residency
rounds, epilogue and launch are included.

Eight terms reconcile exactly: device traffic, shared, compute, issue, CTA
sync, exposed latency, preparation/epilogue, invocation launch. Corners follow
MMA2's reversed-rate convention. Missing any model input yields `known=0`;
zero arrays are unavailable storage, **not zero-cost estimates**. Malformed
ranges, overflow or bounded-analysis-budget failure preserves output. These
budgets bound analysis, not native supported problem size.

Nominal ranking is diagnostic. A bounded candidate's upper cost must be
strictly below every eligible alternative's lower cost. Candidate zero means
retain SIMT, also for missing/overlapping evidence. `emitted_family` is always
SIMT, even with separated synthetic bounds. Explicit materialization is an
independent caller request, not automatic model-based promotion.

## Validation And Remaining Gates

The review runner retains actual before/after `.B`, separate `ir_b2a -st -src`
`.T`, raw diffs, CUDA/PTX/cubin, compiler allocation reports, commands and five
phase logs. Host checks execute emitted guards, addressing, repacking and
epilogue against independent dense original buffers. Only audited assembly is
replaced by explicit test-only deferred-copy/completed-atom models; this is not
GPU or ISA arithmetic simulation. Python independently recomputes complete
cost/occupancy/ranking corners. Event removal tests distinguish raw readiness,
async readers, finite groups, result access and reuse.

The final producer staging run is retained at
`/private/tmp/open64-mma5-h-review-20261027/acceptance-verified/`; the durable
receipt below is the authoritative accepted copy. It covers 20
F16/BF16 and cooperative/TMA shape-delivery cases, 40 before/after native
CUDA kernels, 80 host geometry/protocol runs, 1100 preflight negatives, 2474
tree mutations, 210 independent emitted-source corruptions and 660 independent
model cost corners. The model stress also passes 216 scenarios and 1728 cost
corners. The source-interleaved TMA example
`delivery-2-format-5-one/hopper.after.T` contains the real bulk copies, the
CTA-scoped acquire wait, and the WGMMA carrier; its emitted PTX compiles with
CUDA 12.8.1 for `sm_90a`. An earlier rejected PTX spelling and assembler log
remain at `/private/tmp/open64-mma5-h-review-20261027/acceptance-final/` for
diagnostic history; the accepted receipt above is from the corrected rerun.

Native GPU arithmetic, runtime launch/resource behavior, calibration and
kernel/invocation timing remain **unverified/unknown**. No performance or
absence-of-local-memory claim follows. Existing full-builder/FHE gaps are not
repaired or waived. MMA4-B, generalized cross-batch overlap and MMA6 automatic
promotion remain separate work. Local commit only; no push or PR requested.

## Durable Acceptance Record

Implementation checkpoint `913eeb6222033437a70cf89bcf3b3bef5890d8e1` is based on
merged PR198, `ab3afb7d`. The primary immutable receipt is:

`/Users/shinmingliu/open64/artifacts/review/ai-optimization/mma5-h/hopper-pipeline/sha256-918b858dd003233d329f71c90bc3b6fe1444826414d06dfd4579eb77ba727419/`

It retains 3000 authenticated files: accepted pipeline artifacts, exact
committed source snapshots, producer/reader/emitter/backend binaries,
NVIDIA-checksummed CUDA 12.8.1 archives, commands, phase reports and logs.
Fresh compatibility runs cover fifteen F32, eighteen typed SIMT and ten MMA4
configurations. All 86 full `ir_b2a -st -src` dumps match the authenticated
MMA4 receipt; CUDA bodies match except translator dates, and F32
cost/selection/compute/shadow rows remain identical. Raw image byte differences
are retained without normalization or byte-equality claims. The typed suite
passes 88 execution runs; the original MMA4 suite passes forty host checks and
twenty CUDA compiles. Backend dependencies remain the same five libraries;
frontend-builder and JsonCpp symbols remain absent from shared consumers.

- [Acceptance summary](/Users/shinmingliu/open64/artifacts/review/ai-optimization/mma5-h/hopper-pipeline/sha256-918b858dd003233d329f71c90bc3b6fe1444826414d06dfd4579eb77ba727419/summary.log)
- [BF16 TMA odd-tail source-interleaved WHIRL](/Users/shinmingliu/open64/artifacts/review/ai-optimization/mma5-h/hopper-pipeline/sha256-918b858dd003233d329f71c90bc3b6fe1444826414d06dfd4579eb77ba727419/acceptance/pipeline/delivery-2-format-6-odd/hopper.after.T)
- [Default and MMA4 compatibility report](/Users/shinmingliu/open64/artifacts/review/ai-optimization/mma5-h/hopper-pipeline/sha256-918b858dd003233d329f71c90bc3b6fe1444826414d06dfd4579eb77ba727419/acceptance/compatibility/report.json)

The independently published replay receipt is:

`/Users/shinmingliu/open64/artifacts/review/ai-optimization/mma5-h/reopen/sha256-3fdf625491fd85825dd51628683cf94f100c104023eb584d860dcc3ea7e849db/`

It authenticates the primary files, reaudits all twenty pipeline cases and 660
model corners, reruns copied producers for F16 cooperative and BF16 TMA
odd-tail cases, and obtains four byte-identical full dumps through both current
and prior readers. Four CUDA kernels recompile and four host geometry/protocol
checks pass. Networking is disabled; the original build and working source
tree are not mounted. The retained C++ fixture snapshot must be mounted at
`/open64` to honor the DST source pathname. The replay command records that
alias. A prior incomplete invocation and its missing-source diagnostic remain
retained; no accepted dump omits source interleave. Final-path verification
authenticates 3066 primary/replay files and reopens four images identically.

[Independent replay verification](/Users/shinmingliu/open64/artifacts/review/ai-optimization/mma5-h/reopen/sha256-3fdf625491fd85825dd51628683cf94f100c104023eb584d860dcc3ea7e849db/verification.json)

The primary checkout's local `artifacts/review/INDEX.md` and `index.json` index
both accepted receipts and the retained earlier candidate. No generated
artifact is added to Git. GPU arithmetic, runtime resources, native timing,
automatic promotion and cross-batch overlap remain outside this acceptance.

## BF16 K64 Tensor-Map Prefetch Trial

`gemm_compute=hopper_wgmma_tma_prefetch` uses the 64×64 register recipe
for the standalone, dense 1024³ BF16 PU at `-O3` on `h20_96gb/sm_90a`.
Its control is the K64 cooperative panel. Read-only selection, the shared
footprint and the fixed lead of one panel are journaled before any device
PU, symbol or WN allocation. Admission needs the existing MMA ISA criteria,
CUDA 12.8 / PTX 8.6 or later, and queried shared limits that cover both live
slots and two ready barriers. The model inherits LNO's separation of
prefetch geometry, cost and application. The fixed schedule follows the
startup/steady-state/drain structure of
[Lam's software pipelining](https://suif.stanford.edu/papers/lam-sp.pdf).
It counts 15 overlap opportunities for 16 panels. Timing is a runtime result.

An issuer acquires both host-populated tensor maps, initializes both
barriers, and starts the first panel. In steady state it issues the next
panel into the alternate slot before the warpgroup waits for the current
generation. The four ordered WGMMA atoms consume the current panel and
complete at wait zero. The CTA join makes all readers complete before
slot reuse. Startup/transitions preserve two independent barrier parities.
The last iteration issues only the final MMA group; the issuer invalidates
both completed barriers after the join.

Each tensor map describes a dense row-major operand with a 64×64 BF16 box.
A uses coordinates `{k,m}` and B uses `{n,k}`. The TMA engine writes
128-byte-swizzled shared memory directly. Neither operand needs host-side
repacking. WGMMA reads A K-major and B N-major, using B's transpose
immediate. The four K16 instructions retain their order and the resulting
FP32 values are converted to BF16 by the existing epilogue. The two-panel
working set has 32,768 operand bytes plus 16 barrier bytes. The schedules
and effects are represented using existing WHIRL loops, local storage,
ASM operands, and memory-clobber flags. The CUDA emitter prints them.

The host appends two device pointers to its usual A, B, C launch arguments.
Each map must be aligned and immutable for the launch and encode the
corresponding buffer used for this invocation. The benchmark measures
the warm kernel with those maps resident and records initial map setup
separately. For one-shot use, charge map creation and upload. If selection
rejects the TMA request, examine the journal and launch the admitted
cooperative or typed body with its original three arguments.

Add `-Wb,-DSL:gemm_tma_advice=ON` to an `openpy` invocation to print
the selected BF16 TMA kernel's host launch contract in the compiler log.
The advice identifies the operand map arguments and lifetime, explains how
to amortize setup across launches, and calls out one-shot setup costs.
It applies to the 64×64 and wider TMA recipes after body verification.
The option defaults to `OFF` and controls diagnostic output only.

The mapped preimage contains the synchronous K64 body with unused map
formals. The after image contains actual TMA, parity readiness, WGMMA
completion and slot release.

The CUDA contract uses NVIDIA's
[asynchronous copy instructions and tensor-map visibility rules](https://docs.nvidia.com/cuda/archive/13.0.2/cuda-c-programming-guide/index.html#using-tensor-maps-in-global-memory)
and the [CUDA 13 PTX ISA](https://docs.nvidia.com/cuda/archive/13.0.3/parallel-thread-execution/index.html).

## H20 Output-Tile Sweep

The explicit `hopper_wgmma_tma_tile_128x64` and
`hopper_wgmma_tma_tile_128x128` requests inherit the K64 two-slot plan.
The active-PU journal enumerates 64×64, 128×64, and 128×128; checks the
canonical dense geometry, exact divisions, queried thread and shared-memory
limits, and the register-file capacity floor; records logical reads,
logical writes, bytes per CTA and CTA count; then finalizes the requested
candidate. Missing opt-in evidence retains the preceding 64×64 TMA plan.
This reuses the structure of LNO's distinct read/write footprint modeling.
In particular, `Compute_Footprint` separates reads from writes and
`Cache_Model` charges their costs before `SNL_INV_Transforms` applies the
strip sizes. Here the write footprint is the final BF16 C tensor and the
GPU costs include operand replication, tile ownership and available CTAs.

Each warpgroup owns a disjoint 64×64 region with the same K order and
epilogue as the 64×64 TMA plan. Warpgroup X selects the N subtile, and
warpgroup Y selects the M subtile. Two warpgroup rows reuse B and two
warpgroup columns reuse A. The issuer transfers each unique 64×64 operand
subtile once per panel, charging 16,384, 24,576, or 32,768 bytes to that
slot's completion barrier. All warpgroup readers complete before the CTA
join allows reuse. C remains a direct store per thread. No extra transposed
global operand or shared C staging is required.

| Output tile | CTAs | Threads per CTA | Logical A/B bytes | Logical C bytes | Shared bytes reserved per CTA |
| --- | ---: | ---: | ---: | ---: | ---: |
| 64×64 | 256 | 128 | 67,108,864 | 2,097,152 | 32,784 |
| 128×64 | 128 | 256 | 50,331,648 | 2,097,152 | 50,176 |
| 128×128 | 64 | 512 | 33,554,432 | 2,097,152 | 66,560 |

The wide candidates carry a PU-local, aligned and incomplete shared U2
array in existing WHIRL. Its shape denotes launch-sized storage, which
the CUDA printer emits as `extern __shared__`. The compiler bounds the
two nonoverlapping operand rings before building WHIRL. The host opts in
to 49,152 or 65,536 dynamic bytes and uses that count at launch; the model
reserves another 1024 bytes for alignment of the static barriers and
dynamic base. The verifier checks the selected footprint and the real
launch guards, subtiles, descriptors, wait protocol and output ownership.
The two wide variants undergo independent same-PU before/after checks,
using the original 64×64 TMA body as the preimage, paired native checks,
and a combined H20 timing run. The opt-in model makes no claim about HBM
traffic, register allocation, or measured occupancy.

## Packing Consecutive Output Values

The store plan takes the destination element width `E` and target store
width `S` in bits, plus each thread's ordered output coordinates.
The destination elements occupy whole bytes. Select a
format-specific conversion that preserves the result contract, and set
`G = S / E` when the target supports both widths, `S > E`, and `E`
divides `S`.
The profitability record counts replaced store operations and charges
conversion, packing, any shuffle or address work, the alignment guard,
and remainder handling. Finalize the plan before constructing a WN.

For each contiguous run of outputs owned by one thread:

1. Take complete groups of `G` values in increasing output-address
   order. Verify that every group is within the destination bounds,
   stays in the same row, and has independent write ownership.
2. Verify that the group's starting address is naturally aligned for
   `S` bits. Prove this from row stride, offsets and the pointer
   contract, or guard the packed branch at runtime.
3. Convert each value once using the existing rules for the output
   format. Interpret its converted representation as an unsigned
   `E`-bit payload. On the little-endian CUDA target, combine it as
   `word |= payload[i] << (i * E)` for `i = 0 .. G-1`. Use a native
   packed conversion when its individual result bits satisfy that
   contract, or repair the exceptional cases before the store.
4. Emit one `S`-bit store at the first output address. Use scalar
   stores for short tails, unaligned destinations, and interleaved
   runs the plan cannot prove safe. Each thread writes only its own outputs.

The lowering consumes contiguous, independently owned runs within a row.
`convert_bits` returns the destination representation as an unsigned
integer. The algorithm below uses little-endian order.

```text
for each owned run:
    i = 0
    while i < run.length:
        address = run.start + i * (E / 8)
        if run.length - i >= G and address is aligned to S / 8:
            word = 0 as unsigned S-bit integer
            for j from 0 through G - 1:
                bits = convert_bits(run.value[i + j])
                word |= (bits as unsigned S-bit integer) << (E * j)
            store_S_bits(address, word)
            i += G
        else:
            store_E_bits(address, convert_bits(run.value[i]))
            i += 1
```

For an unrolled epilogue, prove the group starts share the same alignment
condition and hoist that check above the stores. Emit scalar stores for
the whole run in the fallback branch if the remaining aligned run would
be too short to pack or if the extra branch would cost more than it saves.

At `S = 32`, BF16 uses two 16-bit payloads and an 8-bit format can use
four 8-bit payloads. The latter needs its own conversion and layout
proof, including any scaling or saturation required by its format.
The output format defines the conversion semantics.

`gemm_compute=hopper_wgmma_tma_packed_store` exercises the BF16 case
for the 64×64, K64 two-slot plan. Each adjacent register pair has an even
column within its row. A four-byte C alignment check admits the packed
epilogue. The PTX uses `cvt.rn.bf16x2.f32` and a guarded NaN repair to
preserve the original quieted sign and payload. The same two maps and
launch geometry apply. The unaligned branch uses the scalar BF16
epilogue. The scheduled K loop is identical in both branches; the
packed operation is standard effectful WHIRL assembly with one address
and two scalar F4 inputs. The CUDA emitter validates and prints those
input constraints. The K64 TMA body with scalar stores is the preimage.

In H20 Slurm job 62, both destination alignments passed the BF16
correctness suite. The kernel contains 16 packed store instructions
and the fallback contains 32 scalar store instructions per thread.
Same-job CUDA Graph medians for the 1024³ GEMM were 24.849 µs for scalar
stores, 22.524 µs for packed stores, and 21.224 µs for pinned DeepGEMM.
Each event enclosed 32 launches. The timing is the per-launch median
of 100 such samples.

## Dedicated TMA Producer

The explicit `hopper_wgmma_tma_producer_2`, `_3` and `_4` trials keep
one 128-thread math warpgroup, the 64×64 output tile, the scalar BF16
epilogue, and the K64 tile. One lane of an additional 32-thread warp
issues TMA transfers. VHO journals eligibility and cost using the
queried CTA and shared-memory limits before binding any panel or barrier.
The reservation includes 16 KiB per live A/B pair. The two-slot kernel
uses static panels. The three- and four-slot kernels require 48 and
64 KiB of dynamic shared memory, respectively, plus static barriers and
alignment padding. The caller launches 160 threads and sets the dynamic
shared-memory attribute when required. The two input maps are unchanged.

At panel `p`, the slot is `p % slots` and its generation is
`(p / slots) % 2`. The producer skips the release wait on the first use.
Before a wrapped reuse, it acquires the previous generation's release
barrier. It then issues A and B into the slot and arms the ready barrier
for the full transfer. The math warpgroup acquires readiness for the
current generation and executes four WGMMA atoms followed by wait zero.
One lane per math warp then arrives on the release barrier. All four
arrivals are required before the producer writes to that slot again.
The CTA joins at startup and before barrier invalidation at drain.
VHO encodes and verifies each operation and branch in the selected WHIRL.
The cooperative two-slot schedule in the same PU is the inspection preimage.

The same-job 1024³ CUDA Graph medians on H20 are shown below.

| Slurm job | Dedicated slots | Cooperative (µs) | Dedicated (µs) | DeepGEMM (µs) |
| --- | ---: | ---: | ---: | ---: |
| 63 | 2 | 24.829 | 24.712 | 21.236 |
| 64 | 3 | 24.845 | 24.966 | 21.180 |
| 65 | 4 | 24.836 | 26.724 | 21.223 |

All three candidates passed both destination alignments and the paired
BF16 oracle. Two and three slots measured within 0.5% of their respective
cooperative controls. Four slots added 7.6% latency.

### Combining the producer with packed BF16 stores

For the 1024³ BF16 trial, add `gemm_pack_output_stores=on` to the backend
`-DSL:` group alongside `gemm_compute=hopper_wgmma_tma_producer_2`,
`_3` or `_4`. At `-O3`, VHO decides the operand schedule first. It then
prices 16 aligned 32-bit stores against 32 scalar BF16 stores per math
thread and records its decision before creating the device body. Packing
requires an admitted 64×64 register/TMA plan. Both schedules use the same
output coordinates, rounding and four-byte alignment check. Only the
128 math threads write C. The existing 160-thread launch, tensor maps
and shared-memory requirements for each dedicated schedule still apply.

The same-PU checkpoint starts with cooperative two-slot TMA and packed
stores. Its postimage adds the producer and per-slot ready/free barriers.
Reopening both images shows which schedule changed while keeping the
epilogue visible on both sides. The benchmark runs the archived packed
cooperative kernel, the selected combined kernel and pinned DeepGEMM
against identical logical inputs in each Slurm allocation.

| Slurm job | Dedicated slots | Packed cooperative (µs) | Packed dedicated (µs) | DeepGEMM (µs) |
| --- | ---: | ---: | ---: | ---: |
| 67 | 2 | 22.505 | 22.439 | 21.214 |
| 68 | 3 | 22.506 | 22.556 | 21.220 |
| 69 | 4 | 22.570 | 24.204 | 21.271 |

Each value is a median of 100 order-rotated CUDA Graph samples, with 32
warm launches per sample and input preparation excluded. All three
combined kernels matched the exact BF16 oracle for 1,048,576 outputs
and passed the alignment, rounding, finite-error and exceptional-value
checks. The two-slot kernel cut median GPU time by 0.29% in job 67.
Four slots added 7.24% in job 69.

The roofline uses a separate warm Nsight Compute launch for each point.
For two slots, useful throughput was 85.7 TFLOP/s with the dedicated
producer, 87.3 with cooperative delivery, and 94.8 with DeepGEMM.
At L2, the dedicated kernel performed an estimated 39.7 useful FLOP/byte
versus 105.8 for DeepGEMM. The L2 byte estimate uses 32 bytes per active
crossbar cycle. HBM intensity uses measured DRAM read and write bytes.

Job 70 repeated all five kernels in a single allocation. The host timer
covered one warmed single-kernel CUDA Graph replay through stream
synchronization. The GPU event timer used 32-launch graphs as above.
Each median uses 100 measurements per kernel, with rotating lane order.

| Kernel | GPU time per launch (µs) | Synchronized host wall time (µs) |
| --- | ---: | ---: |
| Packed cooperative, two slots | 22.680 | 30.850 |
| Packed dedicated, two slots | 22.646 | 31.397 |
| Packed dedicated, three slots | 22.741 | 31.191 |
| Packed dedicated, four slots | 24.327 | 32.083 |
| DeepGEMM | 21.368 | 29.128 |

Two dedicated slots saved 0.15% of GPU time and added 1.77% to the
synchronized wall time in this repeat. Packed cooperative delivery
remains the preferred Open64 recipe for this shape. The dedicated
producer option remains available for experiments.

## Native 64×128 WGMMA Atom

`gemm_compute=hopper_wgmma_tma_atom_64x128` selects the exact SM90a
BF16 `m64n128k16` capability in an opt-in `-O3` trial. The target
inventory describes the instruction size, 128 participating threads,
and the 64 FP32 accumulators per thread. VHO prices the CTA count, operand
footprint and accumulator floor against the queried H20 capacity. It
records and finalizes the tile and atom choice before materialization.

One math warpgroup owns the full 64×128 output tile. Each of the two
K64 slots contains a 64×64 A strip and two adjacent 64×64 B strips.
The existing 64×64 input maps deliver the three strips. The B descriptor's
8 KiB leading offset spans to the second strip. VHO carries operand
addresses, four ordered native atoms, tied result registers and one
completed wait per K64 panel in standard WHIRL operations. The fragment
mapping extends the existing 8-column bands through column 127.
The CUDA emitter prints the verified recipe. The caller launches a
grid of 8×16 CTAs for this shape, with 128 threads and 48 KiB of opted-in
dynamic shared memory per CTA, plus the kernel's static barrier storage.
The scalar epilogue and cooperative two-slot protocol are used to
measure the atom and tile together against the 64×64 preimage.

H20 Slurm job 66 passed the BF16 oracle and both alignment checks.
Same-job Graph medians were 24.832 µs for 64×64, 25.015 µs for
native 64×128, and 21.240 µs for pinned DeepGEMM. Nsight reported 96
registers per thread for 64×128 and 64 for 64×64. L2 crossbar active
cycles fell from 1.66 million to 1.20 million. The wider tile was
0.7% slower on this shape.
