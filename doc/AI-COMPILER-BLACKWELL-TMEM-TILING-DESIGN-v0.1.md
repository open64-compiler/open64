# Blackwell TMEM in multi-step tiling

Version v0.1 | December 7, 2026 | Design adopted for planning; implementation open

This extends [AIO-9/P7](AI-COMPILER-OPTIMIZATION-AIO9-HIERARCHICAL-TILING.md),
[common execution planning](AI-COMPILER-COMMON-EXECUTION-PLANNING.md) and the
[MMA/SIMT design](AI-COMPILER-MMA-COMPUTE-REALIZATION-DESIGN-v0.1.md). The
[BT0-BT6 queue](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#blackwell-tmem-tiling-queue-bt)
refines MMA4-B/MMA5-B and later composition; it does not complete those gates.
No compiler code, option, WHIRL representation or target capability changes here.

## 1. Target gate, scope and current boundary

Use the existing exact `gpu_arch` selector. Initial implementation targets
`-Wb,-DSL:gpu_arch=sm_100a`, dense F16/BF16 contractions, explicit FP32
accumulation and `cta_group::1`. This spelling selects a planning description
today, not executable TMEM support. `sm_100` is not permission to emit `sm_100a`
instructions. SM120, Hopper/H20 and CPU targets must not inherit this recipe.
A Blackwell marketing name or shared synthetic capacity does not establish
instruction, resource, numerical or driver admission. Later exact suffixes,
CTA pairs, clusters, persistent schedules and low-bit scales need separate gates.

The initial lowering milestone is standalone GEMM. Subsequent operator reuse is
a separately admitted **single fused kernel and CTA** in one canonical region
of the active PU. It cannot retain TMEM values across separate kernel launches,
PU boundaries or an unproved cross-CTA handoff. Multi-operator fusion requires
effect/alias/use and numerical proofs before a plan becomes selectable.

Minimum optimization level is `-O3`; source characterization uses PREOPT's
canonical contracts and existing owning-phase analyses. VHO owns explicit
high-level contraction candidates; LNO owns canonical-loop discovery/dependence
and loop transformations. No new cross-PU traversal or enlargement of REGION
scope is permitted. `-O0` through `-O2`, source precision, default SIMT,
Hopper explicit requests and current unsupported-target diagnostics stay intact
in this documentation-only milestone. Future lowering must preserve rejection
for every target/recipe outside its newly reviewed support set.
No `gemm_compute=...` TMEM spelling is registered or promised by this design.
Review any future explicit request under the existing phase option convention;
a target option alone never enables automatic promotion.

## 2. Reference mechanisms and design interpretation

TMEM is a distinct Tensor Core resource, not ordinary `__shared__` storage or
the TMA transfer engine. The pinned SM100 contract has a 128-lane by 512-column
address view with 32-bit cells; access layouts and supported operand paths
remain instruction-specific. Matrix results/accumulators use TMEM; A can use
TMEM or SMEM, while B uses SMEM. Scalar computation requires a supported
TMEM/register transfer path. [N1, N2]

PTX 9.0 allocations cover all lanes, use power-of-two column counts from 32 to 512,
and require explicit teardown. Successive allocation requests cannot increase;
relinquishing the allocation permit forbids later allocation. This motivates
one initially allocated arena in our first recipe. [N1]

Open64-specific choices below are proposals: complete-plan joins, arena packing,
inter-operator contracts, conservative synchronization, cost accounting and
validation sequence. NVIDIA documentation does not provide our cost model or
prove an Open64 implementation. Pin actual ISA/toolkit/source bytes during BT0.

## 3. One plan through P0-P9

Keep Work Partition, Resource Lifetime and Execution Events as views of the
same candidate. Reuse existing representation/evolution, numerical, compute,
resource, fetch/pipeline and plan records; add reviewed analysis fields only
where required. A TMEM address is a physical carrier, not tensor type identity.

| Owning step | Required TMEM refinement |
| --- | --- |
| P0/P1 | Identify producer result, all consumers/aliases, value and access lifetimes, observable materializations and source conversions. Unknown effects or consumers prevent retention. |
| P2 | Propose a fused region only with an independent semantic/numerical proof; retain the unfused same-contract region as comparison/fallback. Standalone MMA admission does not authorize fusion. |
| P3/P6 | Bind producer/result and consumer operand representations, packing, layout, dtype, ownership and allowed transfer/conversion edges. |
| P7.0-P7.3 | Retain the source-compatible baseline; propagate output/contribution/reduction tiles through every producer-consumer edge, including complete consumer reduction coverage. |
| P7.4-P7.5 | Jointly assign SMEM operand stages and TMEM accumulator/intermediate reservations, including RF bridges, barrier state, capacity and progress. |
| P7.6-P7.11 | Bind thread/warp access maps and instruction/CTA shapes to TMEM lanes/columns. Keep ordinary register reuse distinct; never relabel an RF estimate as TMEM allocation. |
| P8 | Build the generation-aware arena/interference ledger and typed readiness/completion/release graph together. Consider retained values and physical overlays as different alternatives. |
| P9 | Compare complete fused and unfused plans at one boundary with conversions, transfers, waits, allocation, occupancy and fallback. Materialize only a fully supported selected plan and postverify actual WHIRL. |

Every choice retains exact source, target/tool/profile, numerical-policy,
representation, ownership, alias, event, arena and candidate revision bindings.
A change to any binding invalidates dependent eligibility/cost/selection caches;
recapture before selected application and reject stale joins before mutation.
Reuse shared request budgets and deterministic tie/rejection behavior. No native
WN/ST/TY allocation or compiler subprocess belongs in speculative estimation.

## 4. Reuse between operators

Separate two mechanisms:

- **Retain a value:** a following operator reads the same produced tile while
  its access lifetime is still live. Credit only the global/SMEM transfers
  actually removed; do not count a logical tensor view as a new allocation.
- **Reuse storage:** a different value occupies an overlapping lane/column
  range after all conflicting accesses to the old generation complete. Logical
  death or an absent graph edge alone is not permission to overwrite it.

A reuse edge binds the producer value/root/generation, consumer operation and
operand position, tensor range, shape/stride/layout/packing, source/result/compute
precision, required conversions, CTA/warp ownership, ready/read-complete events,
physical range, alias/fan-out uses and fallback. It is a reviewed lowering
contract, not a marker authorizing any following operator to read TMEM.

| Consumer path | Admission obligation |
| --- | --- |
| Continue accumulating in D | Same admitted accumulator representation/recurrence; preserve required initialization, reduction order and source-visible boundaries. A different mathematical operator is not automatically continuation. |
| Another MMA uses TMEM A | Prove the exact input format, packing, major mode, tile/dependence coverage and target A layout; validate A/D overlap restrictions. The producer's accumulator layout alone is insufficient. |
| Consumer needs MMA B | Plan a legal register/SMEM bridge or retain the unfused route. No direct TMEM-B path is assumed. Charge all bridge work and readiness. |
| Bias, activation or other scalar work | Prove its own operation semantics; load to registers, wait, compute, and store to TMEM or SMEM as the following consumer requires. No scalar arithmetic is claimed to execute directly in TMEM. |
| Multiple consumers or escaping tensor | Keep the value until every reader/required output is complete. Preserve externally observable stores or reject the fused candidate; do not silently delete an output or extra use. |

For `X = cast_BF16(GEMM(...)); Y = GEMM(X, W)`, the retained X must have the
same rounded BF16 values even though the first accumulator is FP32. Directly
feeding its unrounded FP32 values to the second contraction changes the program.
An authorized register conversion/packing path may keep X on chip; it must
still implement the cast. Similarly a fused activation between two GEMMs keeps
its own rounding, NaN, signed-zero and operation-order contract.

Start with exact static compatible tiles and one producer/consumer edge.
Consumer reduction coverage must be satisfiable within the admitted CTA;
missing tiles or cross-CTA reduction needs reject this first recipe. Fan-out,
loop-carried generations and more operators expand only after their ownership
and completion proofs exist. Source semantic conversions and final outputs
remain even when an intermediate global allocation can be eliminated.

## 5. Precision and fallback contracts

Preserve source precision by default. Bind storage format, realized operands,
product/accumulation, intermediate rounding, outer reduction state and final
conversion separately at every operator boundary. FP32 accumulation is an
explicit requested contract; instruction-internal precision/ordering evidence
must still be checked, and unknown evidence is not a strict-FP proof.

Architecture capability grants neither F32-to-TF32 narrowing nor permission to
narrow a source to F16/BF16/FP8/FP4, regroup reductions, contract operations, omit a cast
or reassociate across operators. Existing accepted experimental MMA order is
separate from the strict SIMT reference; numerical acceptance is independently
frozen before native execution. No generic allclose tolerance is introduced.

Retain a verified nonfused plan for the **whole region** with the same input,
output, conversion and effect contracts. An unsupported bridge/layout, unknown
alias, allocation/resource failure, incomplete ordering or missing lowerer
rejects that candidate. Unknown cost retains the compatible incumbent; report
shadow alternatives without selecting them. Runtime guards run before launch
and any visible mutation; do not promise recovery by rerunning fallback after
a partial asynchronous GPU failure. Host and device consume one selected plan.

## 6. Allocation and physical accounting

BT1's first recipe reserves one bounded TMEM arena before issuing work, packs
statically known views inside it, and deallocates on every admitted exit. Do
not add another blocking allocation while holding resources on which its
completion depends. Unsupported early exits are rejected until their complete
cleanup can be represented and verified. Allocation permit release is a
separate lifetime action, never an inferred side effect of deallocation.

The ledger names arena owner/CTA group, allocation columns, each view's lane
and column ranges, packed element representation, offsets/alignment, live
generations, producer/consumer access events, anti-dependencies and teardown.
Reject wraparound, out-of-range addressing, incompatible overlapping views and
layout collisions even if aggregate bytes fit. Target rules own physical
mapping; a generic allocator may not invent a row/column packing convention.

For an admitted one-arena placement, let `end_column` be the greatest exclusive
column endpoint of any assigned physical view. Reserve at least 32 columns,
rounded to a legal power of two, and reject a requirement above the pinned
limit. This formula applies only after the lane/column layouts are proven.
Reservation lasts from allocation to deallocation, not merely while values live.

Illustrative ledger, not a universal TMEM layout: a validated 128x64 F32 view
occupying all 128 lanes and 64 columns needs 32 KiB of cells. Two such views live
at once in disjoint column ranges need 128 columns/64 KiB; their legal sequential
overlay may need only 64 columns/32 KiB. A consumer result that overlaps its still
live input cannot use that saving without an explicit instruction alias proof.
Logical byte size alone never establishes either allocation or reuse legality.

Combine rounded TMEM reservation with complete RF (including epilogue and
conversion temporaries), native static/dynamic SMEM, descriptors, barriers,
threads/warps and outstanding operations. TMEM is not free extra SMEM. Do not
infer resident CTAs by dividing a per-CTA address range by arena size; the
resolved target must provide a valid shared-capacity/reservation/placement model.
Resource facts and measured allocation have separate provenance. Unknown
mandatory capacity rejects selection; unknown timing remains explicitly unknown.

## 7. Synchronization and progress

P8 records a typed partial order, not estimated timestamps:

```text
arena allocation and address publication
  -> input visibility/operand ready
  -> producer issue -> producer result complete and visible
  -> consumer issue -> all consumer accesses complete
  -> conflicting overwrite / next generation
  -> final readers and required output complete
  -> arena deallocation and permit teardown
```

These are conceptual events, not literal PTX. TMEM load/store waits, MMA/copy
commit-to-mbarrier completion, inter-thread fences and SMEM proxy ordering are
different mechanisms; choose the pinned instruction's exact recipe. A CTA
barrier or TMA-ready event cannot replace async MMA completion. Same-thread
instruction order alone does not prove arbitrary producer/consumer ordering.
PTX documents specific pipeline exceptions; exploit them only with their exact
operands, issuer, shape and group predicates proven. [N1]

The first recipe uses one elected MMA issuer and waits conservatively for
producer completion before a different operator reads its result. A commit
covers only its issuer's eligible operations; it cannot complete another
issuer's work. Any later multi-issuer recipe needs a per-issuer completion join.
Track issuer election separately from collective
allocation/access participants and their ownership maps. Join every possible
reader before overwrite/deallocation; use full operation completion when an
earlier read-done event lacks target evidence. Register reads require their own
load completion; writes back require store completion before the next use.

Barrier address, phase/parity, arrival/wait counts, participant scope and reuse
are part of the same generation ledger. Reject missing/double arrivals, stale
phase observations, divergent collectives, premature invalidation/teardown,
inconsistent CTA groups, cyclic waits and resource-acquisition deadlock. P8 may
propose an added ordering edge as another candidate, charging lost overlap and
synchronization; it may not silently serialize a previously costed plan.

## 8. Selected WHIRL, owners and cost

Hardware descriptions, supported operand/layout/access and allocation facts
belong in `osprey/common/targ_info/access/dsl_compute_profile.{h,cxx}` and related
target-owned descriptions. `be/vho/dsl_compute_realization.*`,
`dsl_tile_candidate*`, `dsl_fetch_pipeline*` and movement/resource/cost owners
supply the active-PU analyses and candidate integration; LNO retains canonical
loop transformations. Reuse the general P8 access-lifetime/R3 contracts rather
than creating a parallel TMEM optimizer. Only policy-free identities/records
belong in common/com; nonpersistent decisions stay with phase owners.

Before executable work, review each allocation/address publication, transfer,
MMA, fence/wait/barrier, conversion and teardown carrier against WHIRL.pdf,
existing volatile/memory-clobber ASM/operation protocols and downstream readers.
Selected WHIRL must express the entire admitted sequence and resource/launch
metadata; verifiers check operand identities, effects, ordering, scope and
teardown. No opcode/section/type encoding or persistent layout is allocated by
this design. Any missing carrier needs its own compatibility review and tests.
`whirl2c -cuda` validates and prints decisions; it must not discover fusion,
choose arena sizes, move casts or repair synchronization. Failed application
must preserve source/tables/context and atomically reject publication.

P9 compares the complete fused region against the same-contract unfused region:
removed materializations/launches, actual operand/TMEM/register/SMEM traffic,
all scalar conversions/activation/repacking, fences/waits/alloc/free, live-range
pressure, residency/full-tail waves, spills and extra setup/guards. Share
service budgets; do not add overlap twice or multiply throughput by occupancy.
Do not convert reference cycles into ns. Missing allocation/service evidence
leaves the appropriate result unavailable and prevents automatic promotion.

Reports extend existing `semantic.log`, `tile.log`, `residency.log`,
`fetch-pipeline.log` and `physical-plan.log`: name producer/consumer and operand,
precision/conversion boundary, retained/overlaid ranges/generations, requested
versus reserved columns, completion proof, actual selected actions, total cost,
fallback and unknowns. Generated optimized source must explain actual operator
reuse, physical allocations, casts, stage/warp ownership and waits by default.
An explanatory comment cannot substitute for a selected executable operation.

## 9. Validation and staged delivery

All BT0-BT6 implementation gates remain open. BT0 pins target facts and concrete
carrier review; BT1 closes standalone allocation/MMA/epilogue/teardown under
MMA4-B. BT2 joins layout/lifetimes/events and conditional costs under MMA5-B/R3.
BT3 admits one inter-operator edge and conversion bridge; BT4 adds independently
verified fused materialization; BT5 establishes native correctness/resources/
sanitizers/timing; BT6 separately reviews calibration and automatic promotion.
Use the [main implementation queue](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#blackwell-tmem-tiling-queue-bt)
for dependencies, owners and acceptance. Do not relabel MMA4-B standalone
acceptance as multi-operator support or close a hardware gate from assembly.

Required future evidence:

| Layer | Positive and deliberate negative gates |
| --- | --- |
| Independent host/reference tests | Literal lane/column/packing oracle; arena boundaries/quanta/overflow; disjoint versus overlapping generation lifetimes; numerical casts, cancellation, NaN/signed-zero/subnormal policies; fused versus unfused reference with source-visible rounding. |
| Completion/progress tests | Literal event oracle and mutation rejection for missing producer/load/store completion, wrong issuer/group/access map, stale parity, early overwrite/free, permit misuse, outstanding readers and cyclic resource waits. Synthetic timing is not the ordering proof. |
| Compiler scope/selection | O0-O2 no-op and O3 declared scope; source/profile/options change invalidation; multiple-PU isolation; exact sm_100a versus sm_100/SM120/Hopper rejection; unknown rates/resources and no-lowerer candidates never win; guard/refusal leaves source and publication unchanged. |
| IR/assembler boundary | Before/after B and independent `ir_b2a -st -src` T plus raw diff/source; old/current reader compatibility and no unintended schema changes; actual allocation/TCGEN05/transfer/wait/teardown CUDA/PTX/SASS/resource/launch audit. Mutate instructions, descriptors, precision, live ranges and complete same-contract fallbacks. |
| Actual SM100 target | Independent output/guard validation for both fused/unfused binaries, actual allocation/function/launch/resource observations, repeated generations and every admitted edge/conversion; relevant real race/memory/init/sync checks with required instrumentation. Unsupported tools yield incomplete evidence. |
| Performance/receiver | Correctness and mandatory diagnostics first; paired rotated unprofiled complete-region event and synchronized wall timing, setup separately, fixed policy and raw uncertainty/coverage. Independent receiver authenticates packet/target/outputs/samples and rejects substitutions/omissions. No historical H20 denominator. |

Use the reusable [host/target protocol](HOST-TARGET-COMPILER-DEVELOPMENT-PROTOCOL.md).
The target is an admitted SM100 allocation with recorded exact ISA/toolchain/
driver/device/partition, not H20 or an emulator. No Blackwell hardware is claimed
available by this plan. Retain every attempt in new no-replace receipts under
`artifacts/review/ai-optimization/blackwell-tmem/`; preserve older H20/HBT receipts.
Compiler-only, mocked-protocol, native-compile and GPU evidence keep distinct
statuses. Neither this design nor a faster forced kernel enables automatic use.

## 10. References and provenance

Reviewed December 7, 2026. Hardware mechanisms are reference-derived; the
planning/lifetime contracts and BT sequence above are Open64 proposals.

- [N1] [NVIDIA PTX ISA 9.0, archived CUDA 13.0](https://docs.nvidia.com/cuda/archive/13.0.0/parallel-thread-execution/index.html): section 9.7.16, Tensor Memory, allocation/management, access, memory consistency and tcgen05 operations. Pin actual document/tool bytes and supported variants at BT0; do not infer later family support from mutable documentation.
- [N2] [NVIDIA CUTLASS 4.5.2 tcgen05 programming guide](https://docs.nvidia.com/cutlass/4.5.2/media/docs/pythonDSL/mma_docs/tcgen05_programming.html): SMEM/TMEM/register dataflow and implementation examples; library support is neither Open64 lowering nor numerical/performance qualification.
- [Existing exact target controls](AI-COMPILER-HARDWARE-DESCRIPTION-TARGET-SELECTION.md): current sm_100/sm_100a descriptions are planning-only; estimated rates are not measured hardware. [MMA target inventory](AI-COMPILER-MMA1-TARGET-INVENTORY.md) remains the bounded registry baseline until a reviewed revision.
