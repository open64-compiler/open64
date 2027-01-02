# AI Compiler Optimization Implementation Plan

## DSL REGION retirement

Implement [design v0.17](AI_compiler_optimization_design_v0.17.md) with the
[FHE owner](FHE-CONSOLIDATED-IMPLEMENTATION-PLAN.md#dsl-region-retirement).
These are open gates, not completed changes. Retire the normal DSL REGION
registry rather than expand it. REGION teardown (MP-MEM C1) remains open
for live and legacy paths until DRR7. This does not change the H20 queue.

- [ ] **DRR0 - Freeze the comparison.** Pin producers, options, target,
  payloads, diagnostics and accepted legacy images for all six forms, inline
  and callable CNNs, nested prefill/decode, mixed native REGIONs and FHE
  checkpoints. Map each old check to an independent proof, a legacy-only
  check or an explicit blocker. Review the transformer contract registry and
  diagnostic IDs, not only the predicates currently dispatched by name.
  [DRR0 inventory](AI-COMPILER-DSL-REGION-DRR0-BASELINE-v0.1.md) and
  [immutable pins](AI-COMPILER-DSL-REGION-DRR0-REFERENCES-v0.1.json):
  five forms recovered, six proof inventories, 129 FHE argument joins and
  nine result flows. The
  [v0.2 capture and decision review](AI-COMPILER-DSL-REGION-DRR0-CAPTURE-v0.2.md)
  adds the missing Bottleneck, fresh authenticated producers for all six
  forms and a callable CNN, and ABI-bounded repeatability checks. Historical
  invocations remain unknown; those images remain input-only references.
  The [v0.3 contract review](AI-COMPILER-DSL-REGION-CONTRACT-REVIEW-v0.3.md)
  recommends versioned native entry PRAGMA/XPRAGMA declarations, existing
  call/result plumbing and explicit cache state-to-value/access grants.
  It separates functional append from later in-place optimization and
  identifies missing current-K/V/result bindings in the legacy v2 carrier.
  The owner approved P1/P2/S1/S2 and authorized DRR1-A. Its
  [typed declaration substrate](AI-COMPILER-DSL-REGION-DRR1-A.md) fixes the
  version-one pragma schema and matching-reader boundary without changing
  mapped layouts or legacy producers. The
  [compatibility cleanup](AI-COMPILER-DSL-REGION-COMPAT-CLEANUP-v0.1.md)
  resolves the fixture LOC/target diagnostics and retains a paired mixed
  native/managed mapped input/output. EH/MP coverage remains in DRR7.
  No producer switch approved.
- [ ] **DRR1 - Prove interfaces before deleting declarations.** On the same
  PU compare legacy interfaces with independently derived inputs, results,
  real escapes and effects; never seed the new analysis with the old rows.
  Verify detached/invalid symbols, ambiguous definitions, alias and no-alias
  failures, call/return/hidden-result bindings and rollback. Introduce plain
  source-positioned comments through the native builder; test statement
  splicing and comment independence before switching producers.
  Following owner approval of v0.3, implement four gates in order:
  **DRR1-A**, typed declarations with version/owner checks, mapped/ASCII
  inspection and clone/remap tests (implemented and validated locally; see
  the linked evidence and inherited test limitations); **DRR1-B**, independent
  executable interface derivation and same-PU legacy comparison
  ([implemented locally](AI-COMPILER-DSL-REGION-DRR1-B.md): 11 frozen boundary
  matches, one prefill publication mismatch, three unsupported decode state
  proofs; callable caller remains unsupported); **DRR1-C**, mandatory
  admission before optional PREOPT, post-change revalidation and consumption
  checks ([enforcement implemented locally](AI-COMPILER-DSL-REGION-DRR1-C.md):
  75 native checks, seven mapped images, 24 level/option driver refusals and
  eight unchanged legacy driver pairs). Complete strict topology/numerical/
  alias/state proof and directive removal remain unsupported;
  **DRR1-D**, state-to-tensor/grantee preflight
  ([implemented locally](AI-COMPILER-DSL-REGION-DRR1-D.md): 486 native checks,
  21 mapped images and 24 additional mandatory driver refusals; read-only
  identity/access only). Legacy v2 append/result gaps, multi-layer stage proof
  and writable alias/freshness remain explicitly unsupported. No producer switch follows from these substrate checks.
- [ ] **DRR2 - CNN production.** Migrate `cnn.basic_block.v1` and
  `cnn.bottleneck.v1` in the multi-PU and FX paths. Compare identity and
  projection shortcuts, a second consumer, renamed modules and a nonmatching
  legal CNN. Preserve callable identity and metadata, not an artificial
  procedure. Gate the FHE producer switch on DRR3 parity.
  [Staged DRR2 progress](AI-COMPILER-DSL-REGION-DRR2.md): native descriptive-note
  API, FX migration and existing callable construction implemented; legacy
  remains default. [PU metadata ownership](AI-COMPILER-DSL-METADATA-PU-OWNERSHIP.md)
  fixes equal-index collisions without changing mapped layouts. Complete
  metadata/ABI parity covers 30 captures and normal/absent/misleading notes.
  Actual driver forwarding is checked through emitted PU/REGION/call facts.
  [DRR3 callable lowering](AI-COMPILER-DSL-REGION-DRR3-CALLABLE.md) implements
  PU-local formal/call-result/hidden-output handle flow through the existing
  runtime projection service. Shared PREOPT callsite transport and reference
  alias fixes preserve mapped boundaries through post-LNO at O0–O3.
  [Full-WOPT identity preservation](AI-COMPILER-DSL-REGION-DRR3-WOPT.md)
  retains projected slots through register/PRE and value-number FRE admission;
  source-to-full-WOPT native/legacy O0–O3 validation is recorded separately.
  Joint FHE qualification and producer-default switching remain open.
- [ ] **DRR3 - FHE acceptance.** Run the linked FHE checks from capture to
  terminal output. Prove conversion, formal retirement, specialization,
  CKKS expansion, single/group lowering and publication with no DSL wrapper.
  Keep legacy handling for existing inputs. Obtain both owners' review
  before replacing production REGION-count assertions with semantic checks.
  [Joint FHE validation](AI-COMPILER-DRR3-FHE-JOINT-VALIDATION.md) records
  authenticated parameter replay, paired legacy/native conversion, independent
  physical call witnesses for the 49 surviving source inputs and nine results,
  and the completed fresh expansion/publication compiler/host acceptance lane
  (147 operations, all 294 failure positions, exact legacy .B/.T parity,
  sixteen normal driver vectors and independent durable final-path replay).
  Producer defaults
  and both-owner review remain separate gates.
  [Generic callable optimizer-image re-entry](AI-COMPILER-DSL-REGION-DRR3-REENTRY.md)
  is repaired locally: source/projected result admission, terminal VHO routing
  and packed initializer printing preserve the existing mapped format. The
  frozen/fresh O0–O3 matrix passes 32 optimizer re-entry cases with compiled
  C/header parity, prior-reader agreement and exact fresh source-pipeline dumps.
  [Builder sealing expectations](AI-COMPILER-BUILDER-SEALING-EXPECTATIONS.md)
  repairs the separate fixture-only failure: canonical construction admits
  without sealing, while mutable legacy fixtures retain rejection-before-sealing
  coverage. The full builder suite and focused lanes now pass; producer defaults
  and both-owner review stay open.
- [ ] **DRR4 - Prefill.** Migrate `transformer.decoder_layer.v1` and
  `transformer.prefill.v1` together. Verify the strict source profile and
  wiring without nested handles, including one/multiple layers, first-use
  inputs, final result and negative cases in the design table. Exercise
  optional early PREOPT and reverify stable bindings after re-emission.
- [ ] **DRR5 - Decode.** Prove typed state ownership and authorized accesses
  before migrating `transformer.decoder_layer.v2` and `transformer.decode.v1`.
  Test swapped K/V, cross-layer modification, missing/duplicate effects,
  bad position, wrong order and legitimate independent caches. A missing
  ownership proof blocks removal, not verification. Re-run prefill unchanged.
  Require complete current-K/V, old-cache and position operands, explicit
  updated-cache result/publication bindings, and the source's functional
  append contract. Old inputs remain unchanged; in-place realization needs
  separate ownership/alias/liveness proof. Preserve v2 interpretation and
  qualify any additive operation version before decode migration.
- [ ] **DRR6 - Remove normal-path dependencies.** After the last producer,
  retire unused Python/mock/native bridge and builder REGION creation APIs,
  normal registry allocation, symbol redirection/pruning, cloning callbacks
  and VHO wrapper splicing for these six forms. Audit build lists, ownership
  inventories, contract flags, printers, fixtures and report parsers. Keep
  functionality still needed for other or legacy inputs behind their owner.
  Report deleted, migrated and retained code separately.
- [ ] **DRR7 - Legacy and C1 closure.** Exercise old/new mapped input,
  mixed EH/MP/unmanaged pragma neighbors, legacy declaration-only escapes,
  malformed rows, failed load, clone refusal, independent PU retirement,
  repeated builder/reader use and output through `Write_Global_Info`. Cover
  ordinary and deferred resident lifetimes. Verify no normal DSL registry
  allocation, no dangling handles and no lost directory entries. Check
  `ir_a2b`/`ir_b2a` compatibility in applicable modes and previous-reader
  terminal acceptance; do not require old readers to accept private new IR.

**Evidence for each switch.** Compare ordinary comments, all descriptive
notes stripped, and renamed/misleading/unpaired notes. Keep semantic markers
and structured bindings fixed. Require identical admission/refusal, numeric
results under the same contract, executable order, optimization choices and
runtime effects. Inspect source notes separately. A zero wrapper count or
an absent table is not a semantic oracle.

Run focused native and frontend tests, `openpy -O0` and applicable optimized
paths. For backend changes build/link `be.so`, `lno.so`, `wopt.so`, `ipl.so`
and affected tools; verify plugin calls and backend symbol isolation. Retain
source, before/after `.B`, separately reopened `ir_b2a -st -src` dumps, raw
diffs, payload identities, diagnostics and phase traces per the
[artifact policy](REVIEW-ARTIFACT-RETENTION-POLICY.md). Reports must summarize
owner, source location, derived bindings, mismatches, refusal/rollback,
actual transformations and remaining legacy consumers. Explain expected
comment, wrapper and offset changes rather than hiding them in a normalized diff.

## MP01 shared native WHIRL comparison

The user authorized this bounded source-sharing/robustness extraction separately
from the H20 retargeting queue. See the [MP01 design, source baseline and
verification report](AI-COMPILER-LNO-VHO-MP01-IMPLEMENTATION-v0.1.md).

- [x] MP01-A - Centralize native structural comparison in
  `be/com/wn_compare.{h,cxx}`. LNO reduction-address matching, VHO selected
  accumulation-body verification and KEY guarded lowering use the same core,
  with explicit expression versus complete BLOCK-tree traversal contracts.
  Phase-specific admission, numerical authority and mutation stay with callers.
- [x] MP01-B - Verify real LNO/VHO entries through delegating GNU link wrappers
  while retaining old bodies as agreement oracles, before retirement. After
  retirement, 18 direct/native cases pass, the read-only mapped-WHIRL diff is
  empty, and both producer dumps match the retained pre-retirement outputs.
- [x] MP01-C - Retire the pinned 10 VHO comparison lines and unused include,
  10 LNO helper lines/private declaration and 9 KEY helper lines. Added shared
  guards/tests are counted separately; this is not net code shrinkage.
- [x] MP01-D - Build/link be.so, wopt.so, ipl.so and lno.so. A backend
  PREOPT/LNO smoke test loads all four; its mapped output independently reopens.
  Existing accumulation producer controls and seven report tests pass.

Existing compact traces/reports retain caller/site, shared-service entry counts,
admission/refusal, source lines, actual transformation versus read-only checks,
raw mapped differences and artifact identities. Every derived phase log retains
its first-line `# What it summarizes:` convention. Qualification gaps remain
explicit: b2w/Darwin/other-target builds, the KEY rewrite runtime lane, compiler
throughput/peak-memory measurement, full IPA and GPU verification. No new
production trace schema, numerical permission, native layout or backend library
is introduced. This does not close any H20 G0-G6 gate or remove its BF16 bypass.

### DSL memory-pool conformance effort

Follow `AGENTS.md` Coding Guidelines 16-17. MP01 exposed a fixture API error:
WN maps require an initialized real pool, not `Malloc_Mem_Pool`. Correcting it
does not establish the same bug in production VHO or complete a compiler leak
audit. Preserve optimization and numerical behavior in this separate effort.

Ownership and lifetime correctness are allocator-independent. A pool is a
reclamation mechanism, not proof that WN/map/PU borrows remain valid, that
nontrivial objects were destructed, or that a transaction rolled back. Correct
bounded heap scratch is not automatically a leak or a required pool migration.

- [ ] MP-MEM1 - Inventory DSL allocation ownership by abstraction and call path:
  VHO analyses/plans/transactions, shared `be/com` services, WN maps, expected
  trees, binding metadata and caches. Record owning/borrowed pools, lifetimes,
  sentinels, escaping references, destructor requirements and every cleanup
  exit. Distinguish bounded RAII scratch from pool-required APIs and persistent
  state; review shared and differing attributes before choosing a repair.
- [ ] MP-MEM2 - Review and approve focused migrations to existing pool-aware
  APIs or scoped owners. Initialize/push/pop/delete only in the owner; borrowers
  preserve the caller's protocol. Reject stale cross-PU/transaction references.
  Do not introduce a new allocation framework or whole-directory rewrite without
  a reviewed gap in existing Open64 mechanisms.
- [ ] MP-MEM3 - Implement approved migrations with success/refusal/rollback,
  repeated-call and PU-turnover tests. Preserve mapped WHIRL, source identities
  and numerical decisions; use available sanitizer/leak or pool diagnostics.
  A fixture-only ASAN run with leak checking disabled is not leak certification.

MP-MEM1 progress: [bounded audit v0.1](AI-COMPILER-DSL-MEMORY-OWNERSHIP-AUDIT-v0.1.md)
and [source/ownership index](AI-COMPILER-DSL-MEMORY-OWNERSHIP-AUDIT-v0.1.json).
The audit remains a frozen pre-correction baseline. The user subsequently
authorized C2/C4 implementation specifically: see the [native PU storage
design and verification](AI-COMPILER-DSL-PU-STORAGE-DESIGN-v0.1.md). This does
not authorize or close the remaining C1/C3/C5 migrations.

| Slice | Status and review boundary | What reports must summarize |
| --- | --- | --- |
| MP-MEM1-A | Bounded source audit complete: 14 ownership families; four source-backed ownership/lifecycle gaps, one conditional map-pool risk and one conformance improvement. Core GEMM normal/refusal cleanup and representative positive controls reviewed | Source baseline/ranges, owners and borrowers, escape/release edges, shared/differing attributes, static versus dynamic evidence and open coverage. |
| MP-MEM1-B | Open: remaining operator/request/JIT and caller coverage, global identity/cache epochs, program callbacks, fatal/exception/reentrancy policy and non-LEGO clone consumers | Unreviewed families and exact missing boundary evidence, not a repository-wide leak-free assertion. |
| MP-MEM2 review | C2/C4 approved and implemented as the bounded slice below. C1 ordinary-backend REGION teardown, C3 program handoff retirement and C5 analysis-owner/pool pilot remain open | Architectural dispositions D1-D5, reused APIs, allowed failure model, focused correction scope, contrasting cases and approval before coding. |
| MP-MEM3-C2/C4 | Native builder-program and explicit caller-owned clone metadata pools implemented; focused verification complete. This does not close MP-MEM3 globally | Repeated calls, inactive/foreign/duplicate ownership refusal, writer-independent cleanup, mapped before/after parity, scoped allocation/free accounting, component links/load evidence and baseline-red tests. |

Bounded C2/C4 execution checklist:

- [x] Use one shared policy-free `PU_INFO_STORAGE` in common/com, with real
  initialize/push/pop/delete and native scope/map destruction. Reuse
  `Delete_Scope` through an explicit-scope overload rather than copying it.
- [x] `DSL_Builder_Create_Minimal_PU` uses builder-program metadata and WN
  frames, retired by replacement/abort only after registries and REGION borrows.
  Global ST/TY/string ownership and public builder/Python interfaces stay intact.
- [x] `DSL_PU_Transaction_Clone_Active` and `Apply_Resident` require caller-owned
  clone metadata storage; retain source/WN frames through output. Update all
  in-tree callers, including the resident driver checkpoint. Do not turn
  terminal commit failure into retryable rollback.
- [x] Retain original SCOPE/map identities outside writer-mutated PU_Info
  bookkeeping. Exercise helper return, actual parent-process output, clone
  unlink/retirement, owner reuse and repeated builder replacement/abort.
- [x] Preserve compact `storage.t`, summary logs, independently reopened
  before/after images and raw diffs; repeat with Open64 pool diagnostics.
  Preserve primitive/composed/mapped clone and focused builder regressions.
- [x] Build/link all four components (`be.so`, `wopt.so`, `ipl.so`, `lno.so`),
  check symbols/dependencies, and retain a real backend PREOPT/LNO load smoke.
  Unbuilt targets/hosts, full IPA, bridge/service stress, fatal/exception
  recovery and whole-compiler leak certification remain unqualified.

Preserve the distinction between ordinary-PU, resident-program/checkpoint and
process identity lifetimes. Review allocator conformance after establishing the
owner; neither moving everything into a pool nor adding deletes at each failure
return is an acceptable substitute for those boundaries.

Existing receipts and `optimization-summary.log` must summarize ownership and
protocol changes, tested scope, repeated-run counts, failure/rollback coverage,
diagnostic configuration, open lifetime risks and evidence paths. Completion
requires an audited ownership ledger and verified affected real call paths,
not merely replacing the spelling of `malloc`.

## Three-layer retargeting and H20 general-framework correction

Adopt [optimization design v0.16](AI_compiler_optimization_design_v0.16.md)
and the [detailed lowering/interface plan](AI-COMPILER-H20-GENERAL-TILING-LOWERING-PLAN-v0.1.md).
Separate architecture description tables, the common optimization algorithm,
and architecture-specific API implementations in target subdirectories. The
common algorithm calls a small virtual target interface; a target cannot
override common selection, resource allocation or pipeline scheduling.

Use separate configured NVIDIA and TPU compiler builds, not a runtime vendor
switch. Reuse `configure.ac`, `BUILD_TARGET`/`BUILD_TARGET_DIR`, existing target-
info generators and backend source/phase installation selection. Keep added
descriptions beside `targ_info/isa`, `abi` and `proc` target tables; common
`access` APIs remain the queries. The current make setup recognizes legacy
NVISA; accelerator configure registration and TPU support are still to be
implemented. Virtual APIs are contracts within the configured target build.

Use `osprey/be/vho/NVISA/` for VHO-owned specialized APIs and genuinely shared
NVIDIA helpers. Place Hopper and Blackwell behavior in sibling `HOPPER/` and
`BLACKWELL/` subdirectories; neither specialization derives from the other.
H20 capacities/resources/budgets remain device/profile data using Hopper
behavior, not an H20 optimizer/subclass/directory. TPU is a separate configured
`be/vho/TPU/` target. Do not create a parallel `be/vho/NVIDIA/` tree. Actual
native instruction expansion remains in CG and CUDA emission in `whirl2c`.

BF16 remains a common semantic datatype. NVIDIA BF16 arithmetic requirements
are a versioned, operator-scoped default resolved through target APIs, with
BF16 inputs/output and FP32 accumulation. Preserve explicit stricter and old
source contracts. H20 uses Hopper behavior plus its resolved profile under
`sm_90a`; it does not receive an optimizer subclass. TPU is an independent
future peer, with no required CUDA warp/CTA, SMEM/RF hierarchy, TMA/WGMMA or
GPU-context type in the common interface. TPU implementation is not claimed.

The intended normal O3 path must reproduce the selected reference CUDA without
special BF16/compute, tile, TMA, producer or packed-store options. Pilot SIMT
and large packed cooperative TMA/WGMMA are the best documented Open64 references
under the proposed synchronized warm-invocation objective; G0 freezes exact
products and evidence. The reference must not supply a workload-keyed winner.

This is a documentation-only adoption before coding. The architecture convention
and implementation direction are established; detailed APIs/model prerequisites
and reference manifests still need the review gates below. No gate is closed
by this PR. Current compiler defaults, formats, code and hardware qualification
remain unchanged. Historical sections below preserve their original evidence
and completion scope; their permanent bypass/forced-only architecture is not
the forward implementation strategy.

### H20 correction queue G0-G6

| Gate / status | Action and ownership | Acceptance evidence | What the tools must summarize |
| --- | --- | --- | --- |
| G0 - open | Approve composed architecture-table fields, target-neutral interface/directory boundary, numerical policy compatibility, objective and pinned pilot/large reference manifests | Exact sources/profile/toolchain/selected products, documented archive gaps and shared/differing-attribute review; no new GPU claim | Existing artifact/manifest reports: reference identity, timing boundary, provenance, missing evidence and planned versus implemented capability. |
| G1 - open | Extend common typed characterization/precision and interface/factory; wire configured tables and VHO `NVISA/HOPPER` / `NVISA/BLACKWELL` sibling implementations, H20 profile data and independent TPU target selection | Typed/default/stricter/old-image/O-level cases; sibling inheritance, module ownership and H20 data-only checks; source/header/phase/link isolation, wrong-family rejection, existing RISC-V/x86 controls and synthetic non-NVIDIA tests | P0 `semantic.log`: dtype/arithmetic/default policy and source lines. P1 `locality.log`: access/alias/reuse evidence. Existing target/build reports: configured family, VHO implementation and H20 profile identity, exact table/header/phase paths and refusals; a mock never establishes TPU support. |
| G2 - open | Adapt source-derived BF16 catalog members as ordinary common tile/fetch/compute/epilogue alternatives; one request-wide budget/cache owner | Complete detached SIMT/MMA candidates with no forced ladder, native allocations, shape-to-winner rule or invented timing | P6 `residency.log` and P7 `tile.log`: candidate lineage, datatype/representation/fragment differences, resource requirements, support and rejection reasons. |
| G3 - open | Integrate common lifetime/event constraints and existing selected SIMT/WGMMA/TMA lowerers/verifiers under owning-phase transactions | Fixed-plan reference CUDA/host parity, independent address/numerical/protocol negatives, mapped before/after evidence and rollback; no automatic-selection claim yet | P8 `fetch-pipeline.log`: allocation, generation, copy visibility, MMA completion and release proof. Existing transformation report: actual selected WHIRL actions and source lines. |
| G4 - open | Compose typed target service components, common work/resource/coverage and schedule-aware costs through one complete-plan selector | Common phase entry selects both references under O3/H20/sm_90a without recipe controls; justified analytical estimates are distinct from measured timing; unknowns and disagreement remain visible | P9 `physical-plan.log` and `tile.log`: every comparable complete cost, units/uncertainty, SIMT versus MMA, objective, explicit selected/fallback reason and unmodeled terms. |
| G5 - open | Rejoin normal driver/phase routing, consume the selected common plan, then execute the [mandatory BF16 bypass retirement checklist](#g5-mandatory-bf16-bypass-retirement-checklist) after normal-path parity | Every checklist item closed with evidence: actual ordinary-command CUDA parity, same host contract, correct phase/scope trace, no production bypass callers, focused build/link/regression evidence; retained archives untouched | `optimization-summary.log` plus phase reports: common path reached, applied versus skipped phases, selected plan, actual transformations and bypass retirement. Report retired-option diagnostics and checklist dispositions explicitly. |
| G6 - open | Reconcile accepted design/default/option documents and qualify changed native/GPU products as applicable through existing tools | Explicit offline/native/GPU dispositions, complete receipts and later paired H20 qualification; no historical result relabeled or fabricated calibration | P11 `feedback.log`: predicted versus observed evidence, profile applicability, calibration gaps and hardware status. `optimization-summary.log`: every G0-G6 and affected phase status. |

P7.0-P7.11 remain jointly refined views through P8/P9, not irreversible local
choices. Architecture tables describe facts; target methods refine constraints
or realize a fixed plan; common services own total profitability and selection.
Retain higher-level placement/partition context even for an identity partition;
this correction implements neither distributed execution nor a TPU backend.

Every listed phase log begins with `# What it summarizes:` and is derived from
the existing option-controlled compact `.t` trace. Preserve raw traces, plan/PU/
region/source/profile identities, independent `ir_b2a -st -src` before/after
images and full diffs under the existing artifact policy. No new H20 trace
authority, new backend library, persisted vtable or binary-layout change is
authorized. No compiler build is needed to validate this documentation PR.

### G5 mandatory BF16 bypass retirement checklist

Status: **open; no item below is completed by this documentation change**.
This is required G5 work, not optional cleanup deferred to G6. Complete G0-G4
and accept ordinary-driver parity before deleting the production bypass;
repeat the affected checks after deletion. The
[detailed retirement contract](AI-COMPILER-H20-GENERAL-TILING-LOWERING-PLAN-v0.1.md#103-delete-decisions-preserve-legitimate-mechanisms)
defines the same boundary: delete independent optimization decisions, not BF16
support or legitimate target realization mechanisms.

#### Entry and deletion inventory

- [ ] G5-E1: Pin the accepted G0 reference manifests and G1-G4 evidence, including
  the pilot SIMT and large packed cooperative TMA/WGMMA products, numerical
  contracts, resolved H20 profile and complete common-plan selections. Prove
  ordinary-driver parity before deleting the old path; fixed-plan injection or
  forced-recipe output is not sufficient.
- [ ] G5-E2: Record a bounded deletion/migration inventory of bypass symbols,
  callers, option branches, build registrations and tests. Classify each as
  delete, migrate to a named common/target owner, or retain with a justified
  reusable contract. Trace reverse dependencies before removing shared APIs;
  a BF16 filename or symbol prefix alone is not evidence of an obsolete path.

#### Code and controls to remove

- [ ] G5-D1: In `osprey/be/be/driver.cxx`, delete the BF16-only routing predicate
  `BE_has_bf16_matmul()` and `bf16_cuda` branch once their bypass consumers are
  removed. Delete the associated phase-disable block, including its changes to
  `Run_*`, `VHO_DSL_Enable_WOPT` and `Emit_Global_Data`. Restore normal
  driver-owned phase/scope processing; migrate still-required semantic or
  target diagnostics to their proper owner rather than discarding checks.
- [ ] G5-D2: Delete `Process_DSL_BF16_Gemm` and its checkpoint dispatch branch,
  including bypass-only PU-context/pool setup and forced-request orchestration.
  The driver retains ordinary PU lifetime management; common owning phases
  create the selected WHIRL and existing emitters consume it.
- [ ] G5-D3: Delete obsolete BF16 recipe-option ladders and independent
  selection/fallback decisions, including the bypass's `gemm_compute` string
  ladder and superseded request-driven selection in `dsl_bf16_plan_opt.*`.
  Move reusable source-derived catalog entries into common candidate discovery;
  do not replace the ladder with shape-to-winner rules or a hidden target hook.
- [ ] G5-D4: Remove dead BF16-only plan wrappers, including
  `DSL_BF16_FIXED_PLAN` / `DSL_BF16_FIXED_RECIPE` where common selected records
  now replace them. Migrate legitimate callers and remove bypass-only helpers,
  includes, source/build registrations and tests only after the inventory
  proves them unused. No duplicate authoritative selected-plan representation
  may remain solely to preserve the bypass.
- [ ] G5-D5: Remove obsolete BF16-only recipe option branches/values or issue
  explicit retirement diagnostics. Update their help, option documents and
  affected tests. Preserve controls with legitimate other consumers; do not
  delete a shared option wholesale or silently accept an ignored recipe.
- [ ] G5-D6: Retain numerical conversions, descriptor/fragment construction,
  TMA/WGMMA materializers, verifiers and architecture facts under their reviewed
  common or target owners. They must accept the common selected plan, with no
  independent profitability decision. Preserve BF16 inputs/output, FP32
  accumulation, versioned NVIDIA default binding, explicit stricter contracts
  and old-image semantics. Do not delete frozen reference or review archives.

#### Exit criteria and required reports

- [ ] G5-X1: After deletion, ordinary `openpy -O3` with the resolved H20 profile,
  `gpu_arch=sm_90a` and normal CUDA output reproduces each frozen reference
  `.cu` byte-for-byte under the approved parity rules, with matching host
  allocation/movement/launch obligations. No special compute, tile, TMA,
  producer, packed-store or experimental-acceptance recipe option is required.
- [ ] G5-X2: Independently reopen before/after `.B` images using
  `ir_b2a -st -src`; retain `.T`, raw WHIRL/CUDA diffs and selected-plan reports.
  Prove the complete selected semantics live in WHIRL, not emitter inference,
  and retain numerical, address, storage/event and rollback verification.
- [ ] G5-X3: Retain a source/caller/build audit proving the named production
  bypass is gone and no renamed equivalent remains reachable. Normal driver
  traces must show the proper phase order, optimization-level and PU ownership,
  with no dtype-triggered phase suppression or checkpoint shortcut.
- [ ] G5-X4: Pass impact-selected native, driver, option-diagnostic, build/link
  and regression checks for the changed consumers. Include ordinary BF16 and
  FP32 paths, lower optimization levels, explicit stricter/old-image contracts,
  rejected target/resource cases and retained legal fallback behavior. Record
  exact commands, outcomes and any blockers; do not substitute a source audit
  for execution of the affected tests.
- [ ] G5-X5: Existing `.t`-derived `tile.log`, applicable phase reports and
  `optimization-summary.log` summarize the common path, candidate costs and
  selection reason, actual WHIRL actions, deleted/migrated/retained inventory,
  retired-option diagnostics and every G5 checklist disposition with evidence
  paths. Keep each log's `# What it summarizes:` first line and preserve raw
  traces, source lines, identities, receipts and immutable reference artifacts.
- [ ] G5-X6: Close G5 only when every item above has evidence; any unresolved
  bypass caller, parity difference or required regression leaves G5 open.
  Report offline/native evidence separately from GPU correctness, timing and
  calibration. G6 hardware qualification remains a separate gate, not a reason
  to defer proven compiler-side bypass retirement or claim unmeasured results.

## Blackwell TMEM tiling design, 2026-12-07

Adopt the [Blackwell TMEM multi-step design](AI-COMPILER-BLACKWELL-TMEM-TILING-DESIGN-v0.1.md)
under the existing exact `gpu_arch` selector, initially `sm_100a` with
`cta_group::1`. Extend P7/P8/P9 jointly with TMEM result/operand representations,
source-visible conversion boundaries, lane/column arena reservations and typed
readiness/completion/reuse. Inter-operator retention is a separately proved fused
single-CTA/kernel contract, not persistence between launches or permission to
skip BF16/F16 rounding. The [BT0-BT6 queue](#blackwell-tmem-tiling-queue-bt)
refines MMA4-B/MMA5-B and later composition/native qualification without
renumbering them. Planning descriptions remain non-executable; all BT coding
and hardware gates are open. This documentation adds no code, option, schema,
precision permission, automatic promotion or change to H20/Hopper/SIMT defaults.

## H20 BF16 tiling integration, 2026-12-05

Adopt the [target-aware precision and offline regression design](AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md)
and [HBT0-HBT5 implementation queue](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md).
Preserve explicit source precision and current execution/defaults. sm_90/sm_90a
select capabilities, not arithmetic permission. HBT0 pins either authenticated
original PR #282 evidence or the expressly authorized new offline lineage,
freezes coverage/tools/comparison and compiler-cost limits,
and proves baseline repeatability before planner changes. HBT1/HBT2 join typed
contracts and existing forced recipes to P7/P8/P9 with unchanged device and
host/launch behavior. HBT3 adds bounded shadow costs; HBT4 closes offline parity.
HBT5 requires hardware and separately reviewed MMA6 automatic selection.

HBT0 preparation is now recorded in the [baseline recovery report](AI-COMPILER-HBT0-BASELINE-RECOVERY.md).
The separately authorized [December 6 local baseline](AI-COMPILER-HBT0-LOCAL-BASELINE.md)
reproduces 33 cases across two rebuilt compilers with newly pinned CUDA tools.
The [subsequent HBT0 offline closure](AI-COMPILER-HBT0-OFFLINE-CLOSURE.md)
completes the admitted-recipe, boundary, external caller-contract and compiler-
cost gates for the reconstructed lineage. Historical GPU authentication/timing
remain unverified. The [HBT1 implementation](AI-COMPILER-HBT1-TARGET-AWARE-PRECISION.md)
adds resolved source precision and detached complete BF16 joins, with unchanged
SIMT defaults and exact protected execution. HBT2 forced-request routing is next;
production search/selection and automatic promotion remain unchanged.

HBT0 offline acceptance is complete in its declared local checkpoint/caller
contract scope; HBT1 is complete in its detached contract/join scope.
HBT2-HBT5 remain open.
The historical BF16 tuning archive still needs recovery/authentication as a
separate evidence axis. Missing required local coverage/tools or changed
execution blocks offline closure. Earlier completed tuning trials
and historical tables retain their original scope. This queue does not mark
MMA6, precision-format lowering or broader H7 hardware acceptance complete.

## H7 GPU qualification integration, 2026-11-13

[H7 specification](AI-COMPILER-H7-H20-QUALIFICATION-v1.0.md) and [H20 plan v1.8](AI-COMPILER-H20-MEMORY-HIERARCHY-IMPLEMENTATION-PLAN-v1.8.md) define frozen selected-artifact qualification, observed H20 identity/resources, independent correctness/four-sanitizer gates, separate wall/event timing and optional profiling, integrated collection/shared return review and existing GS1/GS2 ownership. Old suites/scripts remain byte-identical. This extends software infrastructure only; actual device results, synthetic-profile calibration, matched native baselines and broader TMA providers remain visible gates. Search/WHIRL/COMMENT/fallback contracts remain; AOT serving selection and OpenCTI stay deferred.


## H6 explicit-contract memory-hierarchy delivery, 2026-11-12

[H6 specification](AI-COMPILER-H6-NORM-REDUCTION-v1.0.md),
[H20 plan v1.7](AI-COMPILER-H20-MEMORY-HIERARCHY-IMPLEMENTATION-PLAN-v1.7.md)
and [design v0.14](AI_compiler_optimization_design_v0.14.md) add finite H2/H3/H20
selection for retained/narrow-CTA LayerNorm and contiguous shared-panel ordered
Reduction. Native construction and correctness run only for fixed revalidated
winners. The LayerNorm production option defaults off; Reduction's new launch
requires explicit caller enforcement, with broader discovery/new serving adapter
still gated. Original WHIRL/tensor-trait, COMMENT, numerical and fallback
contracts remain. Hardware H0/H7, AOT selection and OpenCTI stay open/deferred.
All historical implementation/evidence sections below retain their scope.


2026-11-12 architecture clarification:
[native opcode and tensor-trait contract](AI-COMPILER-WHIRL-OPCODE-AND-TENSOR-TRAIT-CONTRACT-v1.0.md)
defines representation and phase-owned legality/scheduling services for new
work and the interpretation of earlier plans. The
[documentation audit](AI-COMPILER-WHIRL-ARCHITECTURE-AUDIT-v1.0.md) records exact
coverage and corrections without changing historical milestone acceptance.

## H20 next design phase, 2026-11-12

H1 selection refinement: [optimization design v0.10](AI_compiler_optimization_design_v0.10.md),
[resource/memory design v0.3](AI-COMPILER-HARDWARE-RESOURCE-AND-MEMORY-PLANNING-DESIGN-v0.3.md)
and [plan v1.1](AI-COMPILER-H20-MEMORY-HIERARCHY-IMPLEMENTATION-PLAN-v1.1.md)
supersede the earlier H1 proposal below. Require exact gpu_device selection for
h20_96gb/h20_141gb, immutable context propagation to owning-phase consumers,
H20/H200 mismatch rejection and explicit architecture-only reporting. The
H1a option/identity admission is implemented as described in
[GPU device selection v1.0](AI-COMPILER-H1A-GPU-DEVICE-SELECTION-v1.0.md);
H1b-H1d resource/profile bindings and qualification remain open.
Preserve estimation-only exploration, selected application and compatible
fallback. H20 141 GB selection tests do not establish device qualification.

The user has confirmed H20 96 GB servers. Start the proposed
[H20 memory-hierarchy implementation queue](AI-COMPILER-H20-MEMORY-HIERARCHY-IMPLEMENTATION-PLAN-v1.0.md)
under [optimization design v0.9](AI_compiler_optimization_design_v0.9.md) and
[resource/memory design v0.2](AI-COMPILER-HARDWARE-RESOURCE-AND-MEMORY-PLANNING-DESIGN-v0.2.md).
H0 discovers/qualifies hardware; H1-H3 supply versioned profiles, owned facts
and complete detached costing; H4R/H4N, H5 and H6 deliver Reduction/LayerNorm,
GEMM and MLA; H7 qualifies the four-suite release; H8 is optional cluster reuse.
These are planned milestones. Existing historical completion/evidence below
retains its original scope. This design does not mark PERF0-PERF6 implemented
or reopen deferred AOT selection policy, PREOPT COMMENT repair or OpenCTI.


# KV reuse-group implementation increment

November 12 2026 | KVR0 through KVR5 open; documentation-only adoption

Implement [KV reuse-group design](AI-COMPILER-KV-REUSE-GROUP-DESIGN-v0.1.md)
within the existing R6 Attention research queue and Work Partition, Resource
Lifetime and Execution Events framework. A KV reuse group shares one resident
KV tile among compatible query-position/head consumers in an admitted scope.
Compression alone reduces bytes; the schedule creates temporal reuse. This
queue extends R6 and reuses existing numerical, compute, resource and trace
contracts without completing or renumbering their gates. No compiler option,
native FP8 implementation, Attention lowering, persisted IR schema or H20
performance result is added.

## Bounded scope and dependencies

Start with one active-PU, fixed-shape, contiguous, immutable KV head/range and
a small explicit same-request GQA consumer group in one CTA. Use an admitted
wider-operand/FP32-state Attention reference before introducing FP8. Preserve
per-query masks, source head mapping, output ownership and numerical acceptance.
Group-size-one is the retained source-compatible comparison/fallback. Current
GEMM MMA services are reusable components, not a complete Attention kernel.
Streaming Softmax and sequence-split merges require their own accepted
arithmetic contracts and executable realizations before selection.

KVR0 -> KVR1 -> KVR2 establish characterization, resources and events. KVR3
may use synthetic inputs for offline model validation, but cannot select an
unlowerable plan or claim device timing. KVR4 proceeds only after the applicable
Attention arithmetic, High WHIRL materialization, Mid/Low realization and
compute/movement gates pass. FP8 KVR1/KVR4 paths additionally require admitted
encoding/scales, numerical acceptance and an executable native FP8 recipe;
precision-dependent selection requires complete typed costs and lowering.
KVR5 native certification requires hardware and exact numerical/target evidence
for FP8. These are explicit prerequisites, not claims that FP8 is implemented.
Compiler-side work and manual source review need not wait for a GPU. Cluster
sharing, cross-request prefixes and cross-launch persistence are outside the
first slice; no ordinary cross-CTA SMEM sharing is assumed.

## Action and acceptance gates

| Gate | Concrete implementation and owner | Required tests and retained evidence | What the tools must summarize |
| --- | --- | --- | --- |
| KVR0: semantic reuse discovery | Owning domain/canonical-analysis phase derives KV allocation/view/head/epoch identity, consumer domains, masks, scale identity and per-consumer state from verified semantics and existing access/alias/DU services. Carry policy-free identities through current common records, not a second executable graph. | Positive same-KV GQA and bounded prefill groups; ordinary single-query no-extra-reuse; reject unrelated requests, unequal KV heads/scale identities/KV positions, stale pages, unknown aliases and changed numerical contracts. Preserve strict source order and outputs; do not infer sharing from token equality or frontend names alone. | P0 `semantic.log`: admitted head mapping, consumer/source lines, numerical permissions and refusals. P1 `locality.log`: common KV ranges, separate K/V useful reuse, distinct request identities and cache uncertainty. |
| KVR1: precision-aware group and storage candidates | P6/P7 enumerate bounded group sizes, token tiles, representations/layouts and stage counts. Reuse CommonTilePlanIR, representation lineage and resource services. Include FP8-resident, expanded and bounded-conversion paths only when admitted; calculate peak live ranges, aligned arena extent, rounded SMEM/RF reservation and spills independently. | Literal 128-token, Dk=Dv=128 payload oracle: one/two slots are 64/128 KiB wider or 32/64 KiB FP8 before extras. Add scales, raw-plus-expanded coexistence, alignment holes, conversion scratch and barriers. Check bank/sector maps, overflow, tails, actual allocation limits and unchanged FP32 state; reject absent FP8 authorization. | P6 `residency.log`: all buffers, encodings, overlap/peak versus reservation, scale/conversion bytes and provenance. P7 `tile.log`: group size, distinct consumers, token tile, issued-sector/reuse estimates, RF/SMEM bounds, candidate exclusions and source lines. |
| KVR2: final-consumer events and scheduling | P8 binds each slot generation to payload/scale transfers, optional conversion/publication, QK/PV reads, final-reader joins and release. Bound prefetch and barrier counts; source pages/scales remain valid until copy reads complete. Separate earlier range release requires a target-supported access-completion proof. | Independent event/progress oracle; synchronous one-slot first, then two-slot. Fault-inject early overwrite, TMA-ready treated as MMA-done, missing reader/visibility, divergent arrivals, alias readers, stale generation, source eviction and barrier reuse. Cover zero/one/odd/fewer-than-slots tiles, masks and page tails. | P8 `fetch-pipeline.log`: acquire/issue/ready/convert/QK/PV/join/release per range and generation, all consumer counts, waits, source lifetime, actual overlap and rejection reasons. Distinguish data reuse from physical-slot recycling. |
| KVR3: complete reuse/parallelism profitability | P9 uses the existing complete-plan/uncertainty services to compare group-size-one/small groups, larger groups and separately legal sequence splits across representation/tile/movement choices. Evaluate complete invocation makespan with shared bandwidth and capacity; no unconditional reuse or overlap bonus. | Literal resource/event oracle and deterministic synthetic cases where larger reuse wins, RF/SMEM pressure reverses it, grid underfill favors split, and conversion/merge cost reverses that choice. Include cache-unknown bounds, traffic reconciliation, changed target snapshots, unavailable rates, ties and no-double-counted overlap/Roofline benefit. Select only complete lowerable numerical alternatives; uncertain/incomplete evidence retains the valid baseline. | P9 `physical-plan.log`: every complete cost, conversion/promotion/merge/launch overhead, traffic tier, resident CTAs/waves, exposed wait, bounds/provenance and explicit winner/fallback reason. `tile.log` distinguishes diagnostic ranking from executable selection. |
| KVR4: selected WHIRL and runtime guards | High WHIRL materializes the selected group loops, masks, independent state, staging/conversion and event protocol; Mid/Low realize that plan. Reuse driver-owned PU/ABI and runtime guard bridges. CUDA is emitted only from selected WHIRL; runtime enforces head/page/scale epoch and launch/resource obligations before execution. | Before/after mapped `.B`, independent `ir_b2a -st -src` `.T`, full diff and WHIRL-derived `.cu` retained for manual review; PTX/assembly checks when supported. Numerical source/reference comparisons, representation mutations, rollback, option-off/trace-off parity and runtime guard failure use a legal fallback or explicit diagnostic. Host protocol tests do not certify GPU arithmetic. | Existing transformation report plus `physical-plan.log` records actual allocation, group loops, independent state, movement and join/release actions. P10 `runtime-variant.log` records guard predicates, resource requirements, fallback and unsupported paths. Never report selection alone as a completed rewrite. |
| KVR5: certification and feedback | Exact target/device/partition/toolkit certification and existing FEEDBACK provenance; compare accepted full invocations with a same-result baseline. H20 device resources are separate from Hopper ISA support. Native work waits for hardware; existing PERF framework/dashboard remains deferred. | Native numerical/tail/mask/scale tests, actual register/local/SMEM use, kernel identity, paired latency samples and observed traffic where available. Report prediction error, rank agreement and selection regret; do not substitute H100 timing, synthetic cycles or host checks for H20 evidence. | P11 `feedback.log`: offline versus assembler versus native evidence, applicability, observed/predicted quantities and unresolved facts. `optimization-summary.log` shows every P0-P11 status and gate; no native result is inferred from compilation. |

Report basenames above follow the existing [phase artifact convention](AI_compiler_optimization_design_v0.3.md#97-matmul-trace-report-and-durable-artifact-convention).
Each starts with `# What it summarizes:`; raw option-controlled `.t` remains
the authoritative optimization trace. Extend compact positional schemas only
through explicit versioning and matching parser/auditor tests. Preserve
candidate/plan, PU/region, source-line and target/model identities through
selection, profitability, actual transformation and report replay.

Keep raw trace, full `optimization.log`, compact `optimization-summary.log`,
phase logs, selected/baseline plans, commands/options and mapped/source evidence
under the designated immutable AI review-artifact hierarchy with checksums.
Skipped, disabled, rejected, unknown and not-implemented phases remain visible;
no new mandatory log family, JSONL format or generic allocator is introduced.
Do not regenerate Word/PDF exports or alter old acceptance receipts as part of
this Markdown-only amendment.

# Precision policy implementation increment

November 6 2026 | PREC0 through PREC4 open; documentation-only policy adoption

Implement the [v0.5 precision policy](AI_compiler_optimization_design_v0.5.md#precision-policy-amendment)
and [numerical accumulation amendment](AI-COMPILER-NUMERICAL-ACCUMULATION-DESIGN-v0.1.md#precision-policy-amendment):
**FP8 operands where authorized; FP16 or FP32 reduction/accumulation, with FP32
as the default.** Preserve explicit source arithmetic, current FP32-only
contracts and all accepted evidence. FP8 is not a reduction-state choice.
Initial long-reduction, normalization-statistics and Softmax-denominator
realizations retain FP32; FP16 needs an independently admitted typed recipe.

| Gate | Work and dependencies | Acceptance, reports and current status |
| --- | --- | --- |
| PREC0: contract and capability audit | Reuse existing numerical, representation, compute and accumulation records. Distinguish operand, product, internal partial, outer-reduction and output types; define FP32 default and explicit FP16 admission without changing prior IDs/layouts. Record per-instruction legality and permissions. Coordinates with H0/H1 and existing MMA/accumulation gates. | Open. Default FP32, explicit FP16, preserved FP64 source, forbidden silent narrowing and missing numerical/ISA evidence tests. Review any schema/version change before implementation. `semantic.log` identifies source versus selected formats, numerical permission and unresolved facts. |
| PREC1: typed reduction realization | Add the first bounded, numerically admitted FP16 reduction using existing canonical-loop/DU/access services and WHIRL materialization. Keep the current FP32 realization unchanged. Legal fallback must satisfy the bound contract; a different accumulator width is not automatically bitwise equivalent. Depends on PREC0 and the corresponding reduction lowering gate. | Open. Independent FP16/FP32 arithmetic references, long/tail/cancellation/dynamic-range/NaN/Inf/subnormal cases, order and conversion checks; preserve v1/v2 FP32 and partition-axis tests. `alternatives.log`/`tile.log` explain eligible state types and refusals. No implicit FP16 normalization/statistics enablement. |
| PREC2: authorized FP8 operands | Complete the existing native FP8 work with explicit formats, scaling, conversion/dequantization and scale lifetime. Reuse Hopper promotion and separate Blackwell target recipes. Bind FP16 or FP32 reduction only where the exact instruction and numerical contract admit it; default FP32. Depends on PREC0 and reviewed typed fallback/numerical support. | Open. Separate operand-quantization from accumulation-error checks; reject absent permission, incompatible scales, stale bindings and unsupported target/type tuples. `semantic.log` and `fetch-pipeline.log` report payload/scale formats, conversions, movement and readiness. FP8 support is not claimed from a dtype enum. |
| PREC3: complete-plan costs and lowering | Compare accepted precision/compute/tile/movement tuples through the existing profitability gate. Include conversion, scale traffic, partial promotion, merges, output casts, actual RF/SMEM allocation and occupancy. Numerical legality precedes cost. Materialize the winner in High WHIRL under the H4-H7 boundaries. | Open. Do not assume FP16 halves physical register allocation or FP8 always wins. Retain valid source-compatible fallback; emitters cannot select precision. `physical-plan.log` reports full costs, selected operand/reduction types, reason and actual WHIRL actions; retain before/after mapped `.B/.T` and diff, option-off and trace-off parity. |
| PREC4: certification and controlled enablement | Certify each exact target/type/scale/promotion recipe; keep FP32 as default. Offline contract/oracle/mapped/emission tests may precede hardware access; deployed numerical and performance claims require native evidence. Coordinates with existing MMA/reduction certification, not a new benchmark system. | Open; native GPU gate pending hardware. `feedback.log` separates offline references, ISA evidence and native results, numerical error components, fallback and certification gaps. No automatic default change after a faster result and no resumption of the deferred PERF framework/dashboard. |

Implement independently reviewed slices; this policy does not authorize
cross-PU discovery, a new runtime dependency, altered binary WHIRL, a new
compiler option spelling or silent source conversion. New trace fields require
an explicit schema/header revision with source line last; do not change old
positional columns in place. This increment implements no compiler feature.

# Physical nonideality and FEEDBACK implementation increment

Revision 0.1 | November 4 2026 | PF0 through PF7 implementation gates open

Implement Appendix PN in AI_compiler_optimization_design_v0.5.md. Preserve the v0.4 WHIRL level architecture, H0-H8 gates, all historical queues/evidence, Open64 FEEDBACK count semantics, numerical legality and binary compatibility. The source inventory below identifies reuse anchors; this documentation increment implements no profile schema, collector, option, cost model or runtime path. Existing PERF framework/dashboard implementation stays deferred.

## Scope and dependency order

PF0 source/contract audit -> PF1 feedback identity/schema -> PF2 deterministic synthetic admission/model tests -> PF3 optional device calibration -> PF4 Open64 FEEDBACK import/propagation -> PF5 shadow complete-plan costing -> PF6 bounded selection/materialization -> PF7 native certification and runtime feedback. PF2 may use literal synthetic profiles before hardware access. PF4 can validate legacy and synthetic imports before PF3; production physical predictions require applicable calibration. No missing lane is silently considered complete.

| Gate | Implementation work and owner | Acceptance and current status |
| --- | --- | --- |
| PF0 source and contract audit | Audit FEEDBACK/FB_FREQ/FB_Info/FB_CFG, WN instrumentation/annotation, LNO interchange/tiling updates, reader/writer formats and driver phase lifetime. Record exact consumers, compatibility and option controls. | Initial read-only anchors documented in PN6; implementation audit open. Approve empirical-record ownership and per-kind transformation rules before coding. |
| PF1 identity schema and admission | Extend Open64 FEEDBACK with a versioned, context-tagged observation contract and stable region/plan/variant/code joins. Prefer a compatible companion profile until native-format review proves otherwise. Common records remain policy-free. | Open. Unit/origin/unknown validation; malformed/truncated/conflicting records; exact code/numerical/target/device/partition/context rejection; deterministic atomic publication; unchanged legacy FB_FREQ behavior. |
| PF2 synthetic capacity and wave model | In the owning planning scope, model launch divisibility, cluster counts, positive capacity, occupancy bounds versus calibrated estimates, and bulk-wave applicability. No GPU required. | Open. Literal oracle for 240/256 CTA examples, zero work, tails, one/multiple CTA residency, 124 union versus 120 per-run, unknown capacity and persistent/irregular refusal. Synthetic evidence cannot certify a device. |
| PF3 device and operating calibration | Separate target/runtime adapter queries UUID/partition/resources/function attributes and cluster occupancy. Optional controlled probes derive effective-capacity intervals; batch telemetry samples clocks/power/temperature and concurrency. | Open and optional until hardware work is resumed. Supported/unsupported API paths, probe perturbation, timing-window provenance, per-run versus union and global-time validity; unprofiled correctness/timing separate from counters. No clocks/power settings changed without separate experiment authorization. |
| PF4 feedback import and transformation continuity | Integrate empirical profiles through existing Open64 FEEDBACK ingestion and driver-established PU scope. Preserve WN_Annotate/Instrument and existing transformation update services; add profile-kind invalidation/remapping. | Open. Real FEEDBACK count/consistency and LNO update tests; legacy reader compatibility; mapped-reopen stable joins; cloned/tiled/fused/staged and failed-transaction cases; no pointer persistence or cross-PU traversal. |
| PF5 shadow physical profitability | Consume immutable architecture/device/calibration snapshots in existing complete-plan costs. Evaluate cluster/tile/movement alternatives and uncertainty, including calibrated clock response where available. No production choice change. | Open. Baseline WHIRL and decisions unchanged; no-profile deterministic result; separate observation/query/prediction units; no double-counted wave/power/Roofline benefit; all rejection and confidence reasons visible. |
| PF6 bounded selection and materialization | Enable reviewed -O3 planning controls and complete-plan comparison only after independent numerical/capability legality. Apply chosen High WHIRL loops/staging/prefetch; driver registers device PUs; Mid/Low/CG realize the selected plan. | Open. Before/after mapped .B/.T/diff; strict source arithmetic, tails, barriers, context guards, option-off and trace-off invariants; High exit passes; resource mismatch triggers a bounded replan from High or certified fallback, not silent backend rescheduling. |
| PF7 native certification and runtime feedback | Certify exact generated variants and profile applicability on available devices, with controlled default-DVFS and separately authorized fixed-condition lanes; runtime chooses only compatible certified variants. | Open. Native numerical correctness and paired raw latency samples; profiler effects separate; held-out shapes/device contexts and prediction errors; actual failure/drain tests; immutable receipts. Hardware absence is reported, not replaced by host/synthetic performance claims. |

## Concrete Open64 source work map

Use osprey/be/com/fb_whirl.h/.cxx for the existing FEEDBACK query/annotation/verification and transformation boundary. Use osprey/common/com/fb_freq.h and fb_info.h/.cxx to preserve current frequency types/records. Use osprey/be/com/fb_cfg.h/.cxx for existing frequency consistency and add distinct empirical-provenance validation. Review osprey/be/com/wn_instrument.h/.cxx and common/com/instr_reader.h plus common/instrument/instr_reader.cxx for profile production/import. Reuse LNO_FB_Inv_Interchange and LNO_FB_MP_Tile in osprey/be/lno/snl_trans.cxx for their existing count-update contracts. The corresponding physical metrics need separate preservation/invalidation decisions.

In osprey/be/be/driver.cxx, program setup establishes target/device/profile snapshots and profile-reader ownership. Preprocess_PU binds applicable evidence under the active PU after source/domain admission. Backend_Processing/LNO_Processing consume canonical loops and current region facts. Perform_Preopt_Optimization and WOPT keep their established canonicalization/CFG roles. Do_WOPT_and_CG_with_Regions and CG obtain actual resource/code information and report mismatches to a driver-owned bounded replan service. Existing instrumentation/annotation before VHO/LNO/WOPT/CG and FEEDBACK verification remain intact; AI-P11 is the report/update point, not the only phase allowed to read prior feedback.

No source location in this map is a commitment to store optimization policy in common/com or place device collectors in be.so. Runtime/provider telemetry adapters stay outside backend shared-library linkage unless separately reviewed. Any approved dependency change requires affected-product rebuilds, link closure and forbidden-frontend-symbol audits. New DSL APIs/functions must follow the repository's naming and function-contract requirements. A schema or mapped-image change requires the full compatibility/printer/reader/writer gate; none is authorized merely by this plan.

## Proposed service contracts

Define typed contracts for admitting a profile snapshot, querying region/variant observations, checking applicability, notifying a transformation and invalidating dependent predictions. Reuse current FEEDBACK and plan records rather than creating a parallel profile controller. Every query returns origin, unit, confidence, source/context identity and an explicit unavailable/stale status. A query cannot mutate another PU or select an optimization.

Profile import preflights the full schema and all identity joins before publication. No partial valid snapshot appears after failure. Stable external keys must rebind after mapped-image reopen without WN pointers or raw process-local indices. Frequency-count propagation follows current FEEDBACK semantics; observations of kernel latency, traffic, frequency and power remain attached to the measured code/context. Predictions for new code have a distinct origin and model snapshot.

Schedule application consumes the complete selected plan, architecture/device/profile/model IDs and IR generation; preflights lowerability, performs an atomic High WHIRL rewrite, returns correspondence for replacement loops/accesses/buffers and declares preserved/invalidated feedback. Destination-level legality is checked independently of profitability. No MLIR operation traits/interfaces or new scheduling language is required.

## Data collection deliverables

PF1/PF3 must implement the P0 logical groups in PN4: device/partition identity; code/workload/numerical binding; launch/cluster dimensions; kernel resource facts; API capacity bound; calibrated effective capacity with method; unprofiled timing samples; derived wave/tail model; and operating conditions. Optional P1 adds supported memory, utilization and power/energy diagnostics. The collector capability table names exact supported metrics, toolkit/device scope, permission requirements, collection overhead and missing data behavior before any metric is consumed.

Device physical calibration and kernel execution feedback are separate profile views, with shared identity/provenance. Capacity is a function of device/partition, cluster configuration and kernel resource class. Power/frequency response also depends on workload and operating conditions. Do not merge observations solely because they share sm_90a or a product name. No field with an unknown value defaults to zero; no unsupported profiler metric is silently synthesized.

## Focused validation matrix

| Contract | Required cases |
| --- | --- |
| Identity and schema | Wrong units/version/code digest/shape/numerical/SM suffix/toolkit/partition/power context; unknown versus zero; conflict/duplicate policy; bounded record sizes; atomic failed import |
| Capacity and waves | Correct CTA/cluster divisibility; padded launched work; zero/nonpositive/overflow bounds; 1 versus multiple CTAs per SM; per-run/union/concurrent distinctions; analytical versus measured origin |
| Feedback continuity | Existing real frequency scaling/interchange/tiling; invalid empirical reuse after changed tile/layout/staging/ISA/partition; immutable raw observation retained after model update; mapped-reopen joins |
| Cost and selection | Shadow leaves executable WHIRL unchanged; profile missing/stale retains certified baseline; clock response absent stays unknown; complete cost and uncertainty; bounded replan count and determinism |
| Lowering and scope | High DO_LOOP/OPR_ARRAY staging/prefetch before Mid lowering; fixed driver order and optimization-level controls; active-PU-only mutations; post-lowering code/resource mismatch cannot silently change schedule |
| Native evidence | Correctness before timing; paired comparable variants; fixed-condition versus default-DVFS provenance; counter/replay versus unprofiled timing; coarse energy attribution and concurrency limitations; held-out validation |

Report region/plan/variant, architecture/device/profile/model snapshot IDs, feedback origin/applicability, capacity bound/estimate, launched work, predicted waves, actual observations and reasons for rejection/fallback. Extend existing versioned phase traces and tile/fetch-pipeline/physical-plan/feedback logs through a reviewed schema increment. Do not silently change positional columns or present analytical scores as measured cycles.

## Completion and retained evidence

Keep H0-H8 and all existing AIO/MMA/reduction/normalization records unchanged in meaning. PF gates close only after implementation, focused positive/negative and rollback tests, compatibility checks and the required independent WHIRL evidence pass. Native timing and GPU correctness are distinct receipts. Preserve accepted producer artifacts under the primary artifacts/review root; do not clean old receipts to make room for new profiles.

This documentation update runs text preservation, version/link checks, no-tab/diff hygiene and DOCX rendering. It does not run calibration, change hardware settings, implement the deferred PERF framework, modify compiler source, reserve an option spelling, or claim a new measured optimization.


# Retained v0 4 implementation queues and evidence

# WHIRL architecture implementation increment

Revision 1.0 | November 3 2026 | All H0 through H8 gates open

Implement the normative architecture in AI_compiler_optimization_design_v0.4.md, section WHIRL optimization and GPU lowering architecture. The existing AI-P0 through AI-P11 report order, complete-plan cost selection, source numerical contracts, common execution-planning records and historical evidence remain binding. The H gates add implementation dependencies; they do not renumber AIO/MMA/LN/R milestones or claim new compiler support. The deferred PERF framework remains deferred.

## Current next actions

1. H0: audit the actual driver in osprey/be/be/driver.cxx and action masks in wn_lower.cxx. Record the boundary between Preprocess_PU/VHO, PREOPT and LNO_Processing, Do_WOPT_and_CG_with_Regions, LOWER_TO_CG and NVISA CG. Inventory currently implemented High WHIRL device materializers, program-owned PU registration and detached sidecar routes before changing them. Retain current options and evidence verbatim in the progress ledger.
2. H1: define H-A common-algorithm admission and H-L DO_LOOP/OPR_ARRAY admission; choose one fixed-shape F32 matmul and a strict ascending reduction. Establish descriptor/effect/numerical binding, canonical PREOPT form, target-independent index semantics and provider/baseline fallback. Reuse the current adapter when its exact contract matches; do not create a parallel emitter or duplicate common records.
3. H2: reuse LNO access/dependence/reuse and PREOPT alias/DU services in the active PU. Add bounded unimodular schedule candidates with an independent legality check and costed unchanged baseline. Unknown aliases or effects remain barriers unless a valid guard/fallback is generated.
4. H4 then H5: produce actual selected High WHIRL multi-level tile loops and synchronous SMEM/prefetch DO_LOOP first. Add multi-slot and asynchronous variants only after readiness, visibility, final-reader release, generation reuse and uniform barrier proofs. AI-P7/P8 candidates remain provisional until AI-P9 complete-plan selection. Revalidate selection after materialization.
5. H6: integrate generated PUs under driver ownership and add High exit/Mid memory-operation checkpoints. Audit and split lowering actions where necessary so ARRAY and loop structure survive until all High obligations pass. Preserve FHE and language-only paths, RID/map/pool lifetimes and the existing full-option propagation model.
6. H7: implement Low GPU mapping and PTX lowering using the same selected WHIRL kernel. Begin with a minimal entry and supported load/store/synchronization subset. Exact target instructions, address spaces, warp/lane/fragment contracts, toolkit requirements and host ABI require explicit verifiers. External CUDA emission remains a separate consumer and parity lane.

Optional H3 may run after H2 in parallel with later design work: build a check-only polyhedral extraction and round-trip lane before enabling schedule search. A solver is optional and must receive dependency/licensing approval before backend linkage. H3 failure, timeout or absence cannot block the LNO baseline or grant permission to weaken legality.

## Proposed implementation ownership

| Component | Concrete work | Excluded responsibility |
| --- | --- | --- |
| be/be driver | Phase graph, options/level gates, PU registration, analysis lifetimes and checkpoints | No search policy hidden in emission or program traversal from PU-local helpers |
| be/vho | Domain gatekeeping, common algorithm expansion, requests for driver-owned device materialization | No unregistered PU creation or premature pointer-only expansion of eligible loops |
| be/opt PREOPT and WOPT | Canonical form, DU/alias/CFG/SSA and contract-preserving scalar optimization | No repeated inference of domain meaning from erased source structure |
| be/lno | Access/dependence/reuse, unimodular and optional polyhedral adapter, tile/staging/prefetch-loop transformation | No unreviewed solver dependency or numerical reassociation |
| common/com | Reuse/extend policy-free schedule/plan/lineage records, structural verification and transactions | No harvesting, profitability policy or scope expansion |
| Mid lowerer | Selected structured memory-operation expansion and preservation of event/effect semantics | No new schedule, tile, buffering or algorithm selection |
| Low target and CG/NVISA | GPU mapping, target instruction realization and PTX emission | No templated reconstruction of missing kernel behavior |

A source split is proposed ownership, not authorization to move an API solely by filename. Reuse existing Open64 services and record any incompatible case before adding infrastructure. No physical WHIRL encoding, ELF layout or binary section change is implied by this increment.

## Driver phase sequence to implement

Program setup and input admission -> active-PU domain gatekeeper -> common algorithm expansion -> language VHO to High -> PREOPT High canonicalization -> LNO dependence/reuse -> Wolf/LNO and optional polyhedral schedule candidates -> P7 hierarchical tiles plus P8 storage/movement alternatives -> P9 complete-plan selection -> High DO_LOOP/ARRAY materialization including staging/prefetch -> analysis rebuild -> High exit verifier/checkpoint -> Mid structured memory-operation lowering/checkpoint -> supported WOPT -> Low GPU mapping/checkpoint -> existing Very Low/CG actions as needed -> NVISA/PTX -> external assembly or JIT -> launch package.

This is a dependency sequence, not a new promise that one existing WN_Lower mask implements each arrow. H0 must map actual action masks and every intervening pass, including MP lowering and source-emission checkpoints. If a pass destroys ARRAY/control structure or ordered memory semantics early, move or narrow its action after the owning exit gate. Use existing driver context services; functions receive only the established PU/REGION. IPA refinements occur under -ipa before the corresponding PU compilation, using explicit summaries and context.

At -O0, verify and perform straightforward semantic expansion only. At -O1, honor block scope; at -O2, honor PU scope and reviewed semantic algorithms; at -O3, enable canonical-loop scheduling, tiling, hierarchy and parallelization. Each new pass needs an independent reviewed control, minimum level, maximum scope, canonical-form requirement, preservation/invalidation declaration, trace identity and failure disposition. Check-only must not alter executable WHIRL; trace-off must not alter selection. No option spelling is reserved by this document.

## Acceptance matrix

| Gate | Required positive cases | Required negative and recovery cases | Retained proof |
| --- | --- | --- | --- |
| H0 | Source-anchored action graph and existing path inventory | Lower-level/foreign options, language-only and FHE routes | Reviewed phase table, source revision and option inventory |
| H1 | Matmul and ordered reduction; canonical-equivalent inputs converge | Bad rank/stride/extent, zero-trip/overflow, unsupported common op | Reopened H-L .B/.T; source and numerical binding |
| H2 | Legal interchange and skew with exact domain enumeration | Illegal transformed distance (1,-1), alias/effect unknown, search budget | Dependence oracle, unchanged baseline, deterministic candidate/selection trace |
| H3 optional | Rectangular/nonrectangular SCoPs, statement schedules, no-transform round trip | Nonaffine, statement tie with dependence, timeout and unavailable solver | Extracted relation audit, independent legality, fallback identity |
| H4 | At least two legal hierarchical tile alternatives and unchanged baseline | Partial tiles, K-order violation, capacity/overflow failures | Actual High DO_LOOP rewrite, before/after .B/.T and full diff |
| H5 | S=1 then S=2; prologue/steady/drain, zero/one/few tiles | Early overwrite, missing wait/visibility, divergent barrier, stale generation | High loop/event census, fault injection and exit verification |
| H6 | Driver-owned generated entry, multiple independent PUs, Mid memory expansion | Bad launch ABI, cross-PU access, partial construction/publication | High/Mid checkpoints, rollback proof, source/plan/PU join |
| H7 | Minimal PTX then supported mapped kernel; toolchain assembly | Unsupported SM/PTX/suffix, instruction, space, fragment or convergence | Low .B/.T, PTX, assembler diagnostics; GPU correctness only when executed |
| H8 | Same numerical contract across baseline, generated and comparison lanes | Wrong target/input/profile reuse and measurement contamination | Pinned receipts, native raw samples when available; compiler/host evidence labeled separately |

Mutation tests must change loop bounds, access maps, storage layout, numerical binding and target snapshot after selection. Require stale-proof rejection and reanalysis. Test both supported incremental analysis updates and full rebuild; never reuse a destroyed LNO graph after its owning pool ends. No-op and failed paths retain empty diffs and no valid-looking partially published image.

Mandatory High exit checks are defined in the design: domain completion; canonical loop/index form; numerical/effect/dependence legality; actual tile/staging/prefetch loops; memory event and generation safety; resource/ownership envelopes; complete selected/baseline plan; driver-owned PU/ABI; independent mapped reopen. Mid and Low verifiers must attest each carried obligation was preserved or discharged. Checkpoints and reports identify level, PU/region, plan, mutation generation, obligation status and actual emitted action.

## Reporting and evidence

Keep existing semantic/locality/tile/fetch-pipeline/physical-plan logs and phase statuses. Add level-boundary and schedule-method detail through a reviewed trace-schema increment rather than silently changing the positional schema. Separate plan_selected, high_loops_materialized, high_exit_verified, mid_memory_lowered, low_gpu_mapped, ptx_emitted, assembled and native_executed. Earlier status does not imply later status.

For future mutating milestones retain input and before/after binary images, matching independently reopened ir_b2a -st -src traces, source at the recorded DST path, full diff, selected and baseline plans, numerical results, command/options and target identities. Publish accepted receipts atomically to the primary artifacts/review hierarchy and preserve prior receipts. Reuse expensive producer evidence only when its authenticated inputs match. Build/link changes require affected-product and symbol checks, including absence of frontend-only DSL_Builder_* and Json:: leakage into be.so/lw_inline.

This documentation increment runs only document hygiene, consistency/provenance checks and DOCX rendering. It changes no compiler implementation, public API, command-line option, binary format or accepted numerical recipe and supplies no new GPU result.

## Risk controls and completion rule

Primary risks are premature lowering, stale analyses, strict-FP changes, unsound affine extraction, incomplete staging lifetimes, illegal GPU participation, search/dependency growth and confusion between sidecar generation and integrated PTX. The corresponding controls are explicit level gates, generation-keyed proof dependencies, source arithmetic binding, conservative extraction, readiness/release proofs, target convergence verification, bounded optional search and distinct checkpoint statuses.

Complete each H gate only when its implementation and mandatory focused tests, malformed inputs, rollback, mapped reopen, option/level boundaries and retained evidence pass. Native correctness and performance remain separate gates. Update AI-COMPILER-OPTIMIZATION-PROGRESS.md with exact scope and receipts when future code lands; the architecture adoption entry alone marks every H gate open.


# Preserved implementation queues and evidence

## Status

Execution plan for `AI_compiler_optimization_design_v0.4.md`. The completed
AIO-0 through AIO-13 queue below records the analysis and planning rollout;
the Current Matmul Execution Queue defines the next action-gated work.
The running [AI optimization progress ledger](AI-COMPILER-OPTIMIZATION-PROGRESS.md)
summarizes phase maturity, option status, and accepted execution evidence.

2026-10-29 normalization discovery follow-on: bounded explicit-contract LN4
completion does not implement discovery from ordinary scalar/loop WHIRL.
[R1-ND1 through R1-ND4](#native-whirl-discovery-queue-r1-nd) now define that
required work. **R1-ND1's first bounded native partition-axis slice is now
implemented**; see [Native partition-axis discovery](AI-COMPILER-NATIVE-PARTITION-AXIS-v0.1.md).
It reuses LNO reduction/access services and PREOPT DU/alias facts on ordinary
scalar C WHIRL, independently of reduction lowering and GPU availability.
Broader ND1 facts and connected LayerNorm/RMSNorm recognition remain open.

2026-10-29 performance infrastructure proposal: the separate living
[Performance measurement and regression plan v0.1](AI-COMPILER-PERFORMANCE-MEASUREMENT-PLAN-v0.1.md)
defines the PERF0-PERF6 delivery queue for numerical admission, frozen baselines,
offline packaging, paired native timing, roofline/selector-quality reporting,
and a quick-glance regression dashboard. **2026-10-30 user direction defers all
performance-framework implementation, including offline PERF0/PERF1 and the
skill/dashboard, until later.** Resume only on user direction; current work is
native partition-axis discovery. Native performance evidence still requires a
GPU. The performance harness remains opt-in and the framework is design-only.

The architecture document is authoritative for the `AI-P0` through `AI-P11`
phase order, the TensorEvolutionGraph-centered design, common-versus-domain
ownership, and plan-level profitability. This document turns that design into
staged Open64 work with explicit ownership, compiler scope, review gates,
artifacts, and pull-request boundaries.

`OPEN64-AI-COMPILATION-AND-RUNTIME-ARCHITECTURE.md` is authoritative for the
larger source-to-device lifecycle. This implementation plan stops at certified
global plans, local kernel plans, package requirements, runtime variants, and
telemetry contracts. Target device compilation, AOT/late/hybrid publication,
module loading, serving integration, and provider execution consume these
outputs through the umbrella architecture and their target-specific plans.

The first implementation was deliberately narrow: one PU, one fixed-shape
`common.matmul`, check-only analysis, and no binary WHIRL layout change. Later
milestones expand the same services to CNN, Transformer, distributed
placement, target tiling, asynchronous movement, runtime variants, and
telemetry.

The next case keeps standalone matmul and multi-level tiling in scope, but
excludes fusion. Existing AIO-9 tile and AIO-10 pipeline records are
check-only; the first generated tile must produce a verified executable
rewrite and measured baseline-versus-tiled result before it is reported as
an implemented optimization.

2026-10-26 design-review increment: add a bounded, shadow-only bubble-model
experiment inside remaining FP32 order 2. The objective is minimum GEMM
completion latency with auditable operand readiness and resource waits, not
maximum tile size or occupancy. See the
[algorithm proposal](AI-COMPILER-OPTIMIZATION-BUBBLE-MODEL.md)
and the Bubble Model Experiment queue below. The subsequent replay slice
implements synthetic timing and diagnostic ranking only; production VHO
options/selection and native performance evidence remain open.

## Adoption Decision

2026-10-27 addition: adopt
[Common execution planning](AI-COMPILER-COMMON-EXECUTION-PLANNING.md) without
changing P0-P11 order or current compiler controls. Upstream characterization
and verified algebraic alternatives feed joint Work Partition, Resource
Lifetime and Execution Events views of one complete candidate. P8 gains a
planned access-lifetime/physical-storage-assignment contract; generic
allocation and event lowering are not implemented by this documentation change.

### MMA Compute Realization Queue

2026-10-27 **MMA0 approved for MMA1**, governed by
[MMA compute realization and SIMT fallback v0.1](AI-COMPILER-MMA-COMPUTE-REALIZATION-DESIGN-v0.1.md).
This queue extends P6/P7/P8/P9 with a compute dimension; it does not claim that
current scalar F32 D/S1/T2 already uses Tensor Cores or that captured Python
matmuls are native MMA. Keep bounded GEMM work separate from general R1-R7
ingestion/reformulation work. No new options or target emissions in this
documentation milestone; numerical FP8/FP4 coding stays deferred.

| Gate | Implementation boundary and prerequisites | Required tests, artifacts and tool summary | Status |
| --- | --- | --- | --- |
| MMA0: design approval | Review exact target/type scope, same-contract SIMT fallback, record ownership, numerical permission, completion/lifetime and uncertainty policy. First recipes: dense F16/BF16 operands with FP32 accumulation; no automatic narrowing of current F32 inputs. | Review the detail pseudocode/equations and pending questions below. | User approved bounded MMA1; later numerical, profitability and lowering gates remain open. |
| MMA1: contracts/target inventory | Policy-free compute-realization analysis view using existing tile/representation/numerical/resource records and explicit unresolved compute-event requirements; exact SM/PTX/toolkit recipes and required WHIRL carriers. | Structural, invalidation, malformed, exact-suffix and unsupported-variant tests; separate AI_COMPUTE 1 inspection. No image writer or production selector is added. | Implemented; [pinned inventory and acceptance scope](AI-COMPILER-MMA1-TARGET-INVENTORY.md). Four planning-only recipes; same-contract SIMT remains required, unimplemented. |
| MMA2: analytical shadow model | Compatible complete tuples, useful/executed work, RF/SMEM/TMEM reservations, compute issue/dependence/completion plus movement, epilogue and invocation costs. Independent-CTA scope only. | Literal schedule oracle, shared-resource/queue limits, one/two/many steps, tail/underfill, overflow, unknown data and numerical rejection. `tile.log`/`physical-plan.log` show all candidates and nominal versus bounded ranking; shadow emits identical SIMT WHIRL. | Implemented locally: bounded conditional SS schedule, 496 synthetic schedules / 1488 oracle corners, explicit unknown target timing, unchanged SIMT execution. See [MMA2 scope/evidence](AI-COMPILER-MMA2-SHADOW-MODEL.md); no native timing or typed fallback claim. |
| MMA3: typed baseline | Add F16/BF16 source and explicit FP32-accumulation fixtures, ingestion/numerical contracts and a lowerable same-contract SIMT fallback. Reuse current scalar machinery only where semantics match. | Exact-divisible, adversarial numerical and rejection cases; mapped `.B/.T`, scalar WHIRL-derived `.cu`, source/result-format and precision-preservation checks. Reports identify fallback dtype and any conversions. | Native active-PU typed source/lowering API implemented and validated: 18 cases, 88 execution runs, exhaustive F16/BF16 widening and explicit separately rounded FP32 arithmetic. See [MMA3 scope/evidence](AI-COMPILER-MMA3-TYPED-SIMT-BASELINE.md). General FX ingestion and automatic F32-planner typed dispatch remain disabled; native MMA/timing unverified. |
| MMA4-H: Hopper first lowering | After MMA1/MMA3, `sm_90a`, one consumer warpgroup/CTA, dense F16/BF16, FP32 register accumulator, descriptor-valid synchronous SMEM delivery, fully waited WGMMA. No TMA requirement or assumed overlap. | Actual WHIRL MMA/fence/commit/wait and fragment mapping; uniform participation, alignment/layout/shape/precision negatives, independent reader-completion checks, mapped reopen and manual `.cu`/PTX compile review when toolchain available. `COMPUTE_ACTION` must describe actual operations, not scalar stand-ins. | Implemented as an explicit O3 active-PU API; default remains SIMT. Ten typed cases produce real ASM-carried WGMMA and compile 20 before/after kernels to native CUDA PTX/cubin. Conservative private F32 fragment is materialized between fully waited atoms; no pipelining or automatic promotion. See [MMA4-H scope/evidence](AI-COMPILER-MMA4-H-HOPPER-LOWERING.md). GPU arithmetic/timing remain unknown. |
| MMA5-H: Hopper pipeline/joint selection | After MMA2/MMA4-H, add compatible two-slot TMA and non-TMA choices, finite outstanding compute groups, async-read lifetime joins, launch guards and SIMT fallback. | Prove TMA-ready is not MMA-done; no premature slot overwrite or accumulator read/reset. Recompute complete resource/cost/selection independently; `fetch-pipeline.log` explains waits, reuse and exposure. Default stays SIMT during development. | Implemented and validated: 20 delivery/type/shape cases, 40 before/after CUDA cubins, 80 host protocol runs, 1100 preflight negatives, 2474 tree mutations, 210 source mutations and 660 independent model corners. Four complete conditional candidates reuse existing model/occupancy services; default remains SIMT and native timing unknown. Cross-batch overlap and automatic promotion are not implied. See [MMA5-H scope/evidence](AI-COMPILER-MMA5-H-HOPPER-PIPELINE.md). |
| MMA4-B: SM100 first lowering | Separate branch after shared contracts and typed fallback; `sm_100a`, `cta_group::1`, dense F16/BF16, FP32 TMEM accumulation. Explicit TMEM allocation/completion/read/deallocation/permit protocol. Do not adapt Hopper RF accounting by renaming it. BT0/BT1 specify the first one-arena lifetime and selected-WHIRL proof; operator fusion remains a later gate. | Native carrier/verifier/emitter tests, TMEM layout/quanta/limits, allocation/progress negatives, missing completion/teardown rejection, mapped reopen and manual CUDA/PTX review. `residency.log` includes TMEM and epilogue RF; no SM120 support inferred. | Not started; current Blackwell emission remains rejected. |
| MMA5-B: SM100 pipeline/joint selection | After MMA2/MMA4-B, integrate supported operand pipelines and TMEM result/epilogue service with shared-engine costs. Single-CTA recipe only. BT2 adds the bounded TMEM arena/generation/event join; BT3/BT4 separately gate reuse across operators. | Independent complete-plan costs, RF/SMEM/TMEM contention and safe reuse, cost reconciliation, underfill, numerical/guard failure and SIMT fallback. | Not started. |
| MMA6: guarded promotion and review closure | After implemented recipes and same-boundary model audit, review proposed `gemm_compute=simt|shadow|auto`, default `simt`. Existing joint/-O3/device-output controls remain gates; arithmetic permission is separate. | Automatic promotion only under reviewed complete uncertainty/benefit rule; missing/overlapping bounds preserve SIMT. Trace controls, invalid options, default/legacy parity, multiple-PU isolation, exact targets, real WHIRL action audit and historical parser compatibility. | Not started; option is not registered. |
| MMA7: native certification/calibration | Exact target/toolkit and source/numerical acceptance, after compiler-side review. Calibrate rates from measured instructions and full kernels, not advertised peak ratios. | PTX/SASS identity, allocation/spills and occupancy, numerical error by contract, paired same-target baseline kernel/invocation timings, raw samples and immutable receipts. Reports separate predicted ranking from observed results. | Blocked on GPU availability only for this native gate, not design/compiler review. |
| MMA8: later profiles | Explicitly authorized TF32, FP8 promotion, Blackwell FP4 packing/scales, SM120, sparse, split-K, clusters/CTA pairs, persistent/warp-specialized schedules and composed Attention/MoE. | Independent numerical, resource, ownership/progress and profitability recipes; all extra movement/scale/routing/launch costs. Retain original-source fallback. | Deferred; no implied support from MMA4/5. |

Hopper and SM100 implementation branches share generic contracts but need not
wait on one another after their prerequisites. A warp `mma.sync` intermediate
may be added as a reviewed bounded recipe; it is another Tensor Core path,
not the mandatory SIMT fallback. Tiny/tail shapes may legitimately remain
SIMT. No fusion is required for this standalone GEMM queue.

Approval scope and review decisions retained for later gates:

1. Approve initial F16/BF16 plus FP32 accumulation and exact-divisible recipes;
   current F32 programs stay unchanged under default preserve semantics.
2. Review concrete WHIRL carriers and target completion/fragment verifiers;
   preserve mapped-image compatibility and single executable source of truth.
3. Approve profile units/ranges and minimum-benefit policy. Unknown timing
   supports structural/shadow exploration, not automatic native selection.
4. Confirm manual `.cu` review and assembler-only checks as compiler milestones;
   reserve native accuracy/performance claims for MMA7.

All new records use compact option-controlled WOPT `.t` conventions, source
line last, and a separately reviewed schema/model revision. Every phase log
begins `# What it summarizes:`. `semantic.log` covers numerical eligibility;
`tile.log` complete compute/tile alternatives and padding; `residency.log`
RF/SMEM/TMEM and limiters; `fetch-pipeline.log` issue/completion/reuse;
`physical-plan.log` full costs, selection/fallback and actual WHIRL actions.
`optimization-summary.log` states selected compute/movement/precision/target,
old/shadow/emitted winner, reason and remaining gates; `optimization.log`
retains the phase collection. No analysis-only record closes a lowering gate.

### Blackwell TMEM Tiling Queue (BT)

December 7, 2026: design/planning adopted; **every implementation gate below is
open**. This queue will implement the [TMEM contract](AI-COMPILER-BLACKWELL-TMEM-TILING-DESIGN-v0.1.md)
within existing P0-P11 and MMA/R3 services. GPU execution scope starts at one CTA;
compiler analysis stays inside the driver-established active PU/canonical region.
Minimum optimization level is O3; O0-O2 retain their established behavior.

| Gate | Dependencies and owning work | Required acceptance and retained evidence | Status |
| --- | --- | --- | --- |
| BT0: exact target and contract audit | Read the pinned PTX/CUTLASS mechanisms; inspect existing `common/targ_info/access/dsl_compute_profile.*`, target controls, numerical contracts and WHIRL carriers. Define real native single-operator/pair fixtures before allocating new representations. | Exact sm_100a/tool/variant/access/allocation/proxy/participation table; source precision/intermediate casts and all consumers; candidate invalidation keys; source/whole-region fallback; required carrier/reader/verifier/host obligations. No generic Blackwell or SM120 inheritance. | Open; documentation is not implementation. |
| BT1: standalone TMEM lowering | After BT0 and same-contract typed fallback; implement MMA4-B in VHO/selected lowering, target/verifier and emitter owners. One bounded TMEM arena, dense F16/BF16 with explicit FP32 accumulation, cta_group::1, real epilogue and teardown. | Independent layout/numerical/column-boundary tests; allocation/progress/permit and missing-wait/free negatives; original source/table/context isolation on failure; mapped B/T and old/current readers; actual TCGEN05 CUDA/PTX/native resource review. Assembler success is not GPU correctness. | Open; standalone only. |
| BT2: P7/P8 lifetime, pipeline and cost join | After BT1 and MMA2; refine MMA5-B with a bounded use of general P8/R3 access-lifetime/interference services. Join SMEM stages, TMEM views/generations, complete RF, barrier state and exact actor/event scopes. | Literal arena/event/cost oracles; independent all-reader reuse and progress proof; valid disjoint/overlay alternatives; quanta/overflow/alias/stale-join rejection; full traffic/conversion/wait/allocation/residency costs and unknown-rate handling. Does not complete the general R3 allocator. | Open; ranking shadow-only. |
| BT3: one operator-reuse contract | After BT2 and phase-owned fusion/effect/alias/numerical proof for a real canonical producer-consumer source. Bind producer result to consumer A/D or a required RF/SMEM bridge; preserve every cast/materialization and escaping use. | Compatible and incompatible tiles/major modes/packing/precision, full consumer reduction coverage, fan-out/multiple-use refusals, required BF16/F16 rounding, direct-TMEM-B rejection, and same-contract unfused reference. No WN mutation during planning; default execution unchanged. | Open; no fusion implied by MMA4-B/5-B. |
| BT4: selected fused WHIRL | After BT3 and complete lowerable region/guard/fallback. Owning VHO or canonical-loop LNO phase applies only the reviewed winner; emitter prints its selected allocations, accesses, conversion and completion operations. | Independent before/after B/T/source/full diff; explicit omitted global intermediate and preserved rounding/outputs; actual arena/wait/bridge/teardown action audit; mutation and atomic-publication/rollback tests; generated source explains real storage and operator ownership. Native compile and current/old reader compatibility. | Open; requires working carrier/verifier/materializer. |
| BT5: native SM100 qualification | After applicable BT1/BT4 compiler proof and separately available target; reuse the host/target package/lease/receiver services with an admitted Blackwell adapter, not an H20 result or mock. | Independent actual fused/unfused outputs and guards; native function/allocation/resource/launch/descriptor observations; repeated generations and relevant instrumented memory/race/init/sync checks; paired rotated unprofiled whole-region timing and separate setup under a frozen uncertainty/regression policy; raw evidence and independent return validation. | Open; target availability and applicability unverified. |
| BT6: calibration and promotion review | After applicable BT5 evidence, same-contract fallback and MMA6/7 control/calibration review. Freeze evaluation workload and held-out admissible edges before candidate measurement. | Physical profile/rank/regret and bounded-benefit evidence; missing/overlapping costs preserve incumbent; source precision and experimental permissions remain separate; default SIMT/Hopper/H20 behavior unchanged unless a new control is explicitly reviewed. | Open; no automatic TMEM selection enabled. |

Reuse existing phase-owned `dsl_compute_realization`, `dsl_tile_candidate`,
`dsl_fetch_pipeline`, movement/resource/cost and LNO dependence services.
Immutable hardware facts remain under `common/targ_info`; nonpersistent analysis
and transformation policy do not move to common/com. Required persistent target
meaning is reviewed before implementation under WHIRL compatibility rules;
`whirl2c` cannot infer missing fusion, allocation or synchronization decisions.
All source, effect/alias/layout, numerical, option and target/profile revisions
invalidate dependent plans and require selected-application freshness checks.

Keep source precision and required intermediate rounding at every edge. Charge
removed global materializations only when actual selected WHIRL eliminates them;
include TMEM/register/SMEM bridges, conversion/epilogue RF, barriers/teardown,
physical reservations and occupancy effects in complete-region comparisons.
Predicted times never prove safe reuse; unavailable target service remains
unknown. Initial column packing does not prove hardware resident-CTA capacity.

Every gate uses existing compact phase reports and retained commands/source,
raw before/after B/T/diffs, CUDA/PTX/SASS/resources, numerical/protocol failures
and immutable receipts. Follow the reusable
[host/target development protocol](HOST-TARGET-COMPILER-DEVELOPMENT-PROTOCOL.md).
Host/reference, assembler-only and actual target correctness/timing are separate
statuses. HBT0-HBT4 execution-preservation receipts and HBT5/H20 work are unchanged;
they do not qualify SM100 TMEM or a multi-operator kernel.

### Building Block Research Queue

This queue is separate from bounded GEMM production work and native GPU
certification. Follow the
[worked milestone and reproduction](research_library/building_block_planning/README.md).

| Gate | Deliverable and evidence | Status |
| --- | --- | --- |
| R0 | GEMM, reduction, stable Softmax and mean/variance normalization: two specified legal-under-contract realizations each, ownership/state characterization, storage/events and full declared-model costs. | Research demo passed: 21 tests, 32 synthetic candidate comparisons, 16 decisions, nine host numerical checks. No new production lowering. |
| R1 | Representative frontend capture/operator census and canonical WHIRL characterization using existing services. | Six-fixture capture and source-derived row characterization/numerical witnesses implemented. Bounded native FP32 row-sum, stable-Softmax and centered population affine normalization contracts, exact Python ingestion and actual PREOPT characterization implemented; general forms remain open. See the native reduction/Softmax and [normalization contract](AI-COMPILER-NATIVE-NORMALIZATION-CONTRACT-v0.1.md). |
| R2 | Shared state/equivalence/numerical contracts and bounded algorithm-alternative generation. | Partial for reduction: ordered native v2, direct/staged recipes, direct scalar/storage/event binding, host-mock direct runtime guards and synchronous staged visibility/reuse/tail binding implemented. Existing Python/v1 sums stay unbound. Complete profitability, selected WHIRL lowering, production adapters and GPU certification remain open. See the R2 execution queue below. |
| R3 | General P8 access-lifetime, range-alias, storage-interference/packing and symbolic event/progress proof. | Open; fixed F32 slot protocol remains the implemented baseline. |
| R4 | Real target costs, complete-plan choice, selected WHIRL transformation, before/after mapped reopen and emitted CUDA. | Open for general cases; preserve existing GEMM controls/fallbacks. |
| R5 | Native numerical/resource/performance verification and calibration. | Open; GPU not allocated. |
| R6 | Attention as compositional normalization/weighted-state reformulation, online vs partition/merge alternatives. | Open research extension. |
| R7 | MoE as dynamic domains/routing ownership; packed/grouped vs block-sparse alternatives with all routing/combine costs. | Open research extension. |

Every gate must retain semantic and numerical conditions, complete cost
components/units/provenance, rejection/fallback and actual maturity.

### Native WHIRL Discovery Queue (R1-ND)

Decision, 2026-10-29: independent native scalar/loop discovery is an explicit
implementation debt, **not implemented** by existing R1 frontend matching,
PREOPT verification of DSL contracts, or LN1-LN4 explicit-reference completion.
Implement this queue without waiting for a GPU or changing concurrent reduction
lowering. Reuse reviewed recurrence/def-use/domain/access services; it does not
depend on completion of the other chat's reduction cost or lowering code.
See [common architecture](AI-COMPILER-COMMON-EXECUTION-PLANNING.md#3-two-layers-and-one-authority)
and the [bounded algorithm and admission rules](AI-COMPILER-LAYERNORM-OPTIMIZATION-DESIGN-v0.1.md#31-native-discovery-and-feature-domain-inference).

The compiler derives instance and feature domains from program dependencies,
not PyTorch names, `normalized_shape`, hidden/channel labels, parameter names
or preattached normalization tags. Explicit native contracts remain supported;
their verification and native discovery must have distinguishable evidence.
Use positive static rectangular FP32 scalar/loop fixtures first. Do not broaden
binary WHIRL, source v1/v2 semantics, arithmetic permissions or default dispatch.

| Slice, in execution order | Actionable implementation and required tool summary | Acceptance / status |
| --- | --- | --- |
| R1-ND1: native facts and canonical forms | Inventory PREOPT/WOPT/LNO recurrence, def-use, loop/access and dependence reuse points; implement a read-only active-PU query for initialization/update/finalization, instance/contribution domains, coverage, scalar arithmetic and access/effect evidence. Define reviewed canonical counted-loop inputs and invalidation after mutation. `semantic.log` reports evidence origin, domains/cardinalities, source IDs, known/unknown facts and refusal. | First bounded slice implemented, 2026-10-30: `-O3 -DSL:partition_axis=on` (default OFF), LNO-owned sum/squared-sum I/K query and optional transient visitor; actual PREOPT DU, private reduction manager, LNO access vectors and alias proof. Ordinary C fixtures cover row/transposed axes, equal extents, renamed symbols, local temporary and explicit domain/access/alias/recurrence refusals; mapped reopen and unchanged-WHIRL/trace/level controls are required. See the dedicated design/review runner. Full LayerNorm/RMSNorm recognition, generalized domains and planner handoff remain open. |
| R1-ND2: centered LayerNorm discovery | Combine native recurrence/access facts to prove same-domain mean, centering, centered-squares mean, epsilon/inverse-scale path and affine output broadcasts. Derive R/N and logical I/K independently of loop/symbol names; publish source-compatible characterization only, preserving exact scalar operations and unresolved environment facts. `semantic.log` explains every matched edge, numerical restriction and near-match refusal. | Open; depends on ND1. Positive canonical static FP32 X[R,N]/gamma[N]/beta[N] scalar-loop cases, N=1/odd widths and reviewed materialized temporaries; negatives for mismatched domains/input versions, N-1 denominator, E[X*X]-mean*mean, wrong epsilon placement, intervening alias writes, unsupported effects or escaping statistics. No implicit LN-REF-1 conversion. |
| R1-ND3: RMSNorm discovery | Reuse the same fact query to prove squared-input mean and scaling of original X without centering. Keep recipe identity and numerical obligations distinct from centered LayerNorm; review an adapter to existing RMS contracts rather than adding an opcode from a name. `semantic.log` reports squared-input domain, finalization/affine maps and unsupported bindings. | Open; depends on ND1, scheduled after ND2. Untagged scalar-loop RMS fixtures and LN-versus-RMS discrimination, wrong-count/square-source/broadcast negatives, source numerical witnesses and mapped/PREOPT/trace parity. Discovery does not claim executable RMSNorm support. |
| R1-ND4: partition and planner handoff | Feed proved native characterization into legal ownership/storage/movement candidate construction; reuse reviewed common records and the existing complete-cost gate. Bind exact source arithmetic before any LN1-LN4 use; unsupported recipes retain original WHIRL. `tile.log` reports ownership candidates and ordered-statistics restrictions; `physical-plan.log` reports lowerability, full costs, winner/fallback and actual actions. | Open; depends on ND2/ND3 and separately reviewed source-compatible adapters. At least one exact-compatible centered source reaches C0/C1/C2 comparison and selected high-level WHIRL/CUDA; unbound and unsupported RMS bindings explicitly refuse lowering. Retain before/after mapped images/diffs, numerical oracle, trace-off identical decisions and existing explicit-contract/v1/v2 regressions. No GPU/performance claim. |

Shared completion criteria:

1. Recompute equivalent native query results after independent mapped-image
   reopening and actual PREOPT in the driver-established PU scope; do not
   introduce a persisted discovery format. No helper silently expands to
   another PU; cross-PU work requires IPA. Common/com stays policy-free.
2. Frontend names/tags are absent in discovery fixtures. Rename function and
   variable identifiers without changing derived domains/recipe (source IDs
   may differ). A largest/trailing extent or matching affine length alone must
   never establish the feature domain. Include non-normalization near matches.
3. Preserve actual arithmetic/order/conversion and observable uses. A source
   numerical witness checks the discovered recipe but cannot grant parallel
   trees, Welford, approximate rsqrt, FMA or implicit native-v2 admission.
4. Read-only stages retain original and post-query `.B`, independently reopened
   `ir_b2a -st -src` `.T` files and an empty semantic diff; ND4 retains real
   before/after transformation images and raw diff. Do not count recognition,
   contract verification or trace emission as a transformation.
5. Reuse option-controlled WOPT `.t`, existing AI trace mask and source-line-last
   conventions; review/version any new positional rows and strict auditor.
   Every phase log begins `# What it summarizes:`. `optimization.log` collects
   successful phase detail; `optimization-summary.log` distinguishes discovery,
   numerical binding, selection, actual transformation, refused/disabled stages
   and still-open GPU verification. Unsupported sources keep their original
   program or receive an explicit existing-path diagnostic, never invented code.
6. Preserve source, commands/options/target, `.t`, phase logs, oracle results,
   `.B/.T`/diff, emitted `.cu` where applicable, hashes and receipts under the
   established AI research artifact hierarchy; never replace durable receipts.

General multi-axis/strided/dynamic/indirect discovery, arbitrary scheduling,
interprocedural recognition and a universal normalization matcher are follow-on
work, not implied by this bounded queue. Only ND1 is the next coding slice;
ND2-ND4 completion requires their stated evidence and reviewed interfaces.

### LayerNorm Design And Concurrent Reduction Coding

2026-10-28: the user authorized **Code AI optimizations** to implement bounded
ordered-reduction R2-d/R2-e (complete direct/staged costs, cost-gated selection,
selected executable WHIRL and `whirl2c -cuda`, trace/artifact verification).
The coding chat must verify PR #201's integration base and work in an isolated
branch/worktree. This is an assignment, not a completed implementation gate.
Python/v1 sums stay unbound; no GPU or measured-performance claim is implied.

This design chat owns
[LayerNorm optimization detail v0.1](AI-COMPILER-LAYERNORM-OPTIMIZATION-DESIGN-v0.1.md)
and the cross-building-block design. Review LayerNorm now rather than waiting
for native reduction certification. Reuse common policy-free infrastructure
now and equivalent reduction services after reviewed interfaces exist; do not
clone a general scheduler or mutate arithmetic policy. LN2's ordered-mean and
X/d-generation constraints live in the owning WOPT phase, independently of
concurrent reduction coding.

| Gate | Deliverable and required summary | Status |
| --- | --- | --- |
| LN0 | Review centered recipe, C0/C1/C2 direct/retention candidates, explicitly unauthorized C3 Welford, aliases/events and complete costs. | Bounded centered-reference design carried through LN1-LN4. Welford/reassociation remain separately authorized LN5 work. |
| LN1 | Define both means, scaling, rsqrt and environment; specify native v2/admission and implement target binding while preserving v1. `semantic.log` separates reference identity from original-source unknowns. | Native v2/producer/PREOPT, LN1-c target binding/carriers, LN1-d oracle and bounded LN1-e integrated source/target/numerical evidence implemented. Selected reference execution is covered by LN4; GPU conformance remains LN6. |
| LN2 | Construct conditional legal storage/event plans from bound source. `alternatives.log`, `residency.log` and `fetch-pipeline.log` expose ranges/leases, capacity, banks/tails and generation/reuse constraints. | Native planning plus LN2-d runtime guard export/host bridge implemented. LN4 binds selected WHIRL/internal events and offline resources to runtime enforcement; deployed providers and native conformance remain deployment/LN6 obligations. |
| LN3 | Complete comparable costs with target provenance/uncertainty and independent oracle. `physical-plan.log` explains selected/fallback reason without invented overlap or guaranteed cache hits; `bubble.log` gives critical-path exposure; `roofline.log` gives candidate-specific all-miss service bounds. | Bounded native complete-cost/selection service implemented and retained-path replay accepted independently of reduction coding. Common AIO-1/AIO-2 records and optional hardware extension, explicit unknowns and analysis-only interval gate; no executable transformation or native calibration claim. |
| LN4 | Selected high-level WHIRL and CUDA emission, guards and mapped before/after evidence. Reports name actual storage/loop/access/sync actions, not verification events. | Compiler-side bounded checkpoint complete: selected device and optional host WHIRL, driver/typed-JIT requests, relocatable compiled-entry/host-source package, optional runtime SDK and checked consumer handoff. Independent of reduction; v1 preserved. Application-supplied deployment services, general openpy linking/compiler-session management and calibrated/native GPU certification are not claimed by this bounded gate. |
| LN5 | Separately authorized parallel statistics/Welford, RF retention and async/TMA refinements with numerical legality, lowerability and complete costs. | Deferred, not implied by LN0-LN4. |
| LN6 | Native numerical/instruction/resource/paired-performance verification and calibration. | GPU gate open; not a blocker to design/compiler work. |

All logs retain their `# What it summarizes:` first line; compact versioned
`.t` records preserve source-line-last, phase coverage and trace-off parity.
The summary distinguishes design, conditional binding, analytical choice,
actual WHIRL rewrite, assembler checks and GPU certification. LN4 adds explicit
request/output checkpoint options and a review-request JSON schema, not a new
binary WHIRL layout or default dispatch policy. Attention and MoE semantic
design may proceed here independently of the reduction implementation.

LN1 arithmetic decision, 2026-10-28:
[Centered LayerNorm reference arithmetic v0.1](AI-COMPILER-LAYERNORM-REFERENCE-ARITHMETIC-v0.1.md)
defines LN-REF-1 as positive-zero ascending binary32 folds followed by one
division per mean, exact count conversion for `1 <= N <= 2^24`, then
`t=add32(v,epsilon)`, `h=sqrt32(t)`, `q=div32(+1,h)` with both rounding points.
Every scalar operation is RNE/gradual, no traps or observable flags, exact
non-NaN bits/signed zeros and NaN-class-only equivalence. X/gamma/beta admit
all FP32 values; epsilon stays exact positive finite, including subnormals.
Current v1 and Python capture remain unchanged/unbound. The arithmetic design
itself registered nothing; LN1-b now adds explicit native v2 and its additive
trace, without an option, target capability or executable transformation.

| LN1 slice | Deliverable / required evidence | Status |
| --- | --- | --- |
| LN1-a: reference definition | Ordered mu/variance, separately rounded square/add, exact count/final divisions, sqrt-then-divide and affine/environment/exception rules. | Defined in the reference specification; not native implementation. |
| LN1-b: native admission | Exact `common.mean_variance_norm.v2`, fifteen-field LN-REF-1 schema, producer declaration versus native structural admission, canonical assignment and PREOPT identity; current v1 exact schema/source matching unchanged. | Implemented and compiler-validated; see bounded slices and retained evidence below. |
| LN1-c: target arithmetic | Reuse rounded add/mul and audit/extend exact sub/div/sqrt carriers plus host-built CUDA emission, non-FTZ/no-contraction controls and unsupported-path refusal. WHIRL owns all semantics. | Compiler-side implemented: exact common Hopper/Blackwell lookup, source-snapshot and unsafe-environment gates, five explicit standard-ASM carriers, postchecking, WHIRL-derived CUDA and offline PTX/cubin review. No full LayerNorm lowering, independent oracle or GPU proof. See target detail. |
| LN1-d: independent oracle | Independent exact integer/rational add/sub/mul/div and midpoint-squared sqrt; full ordered row states, count/zero/underflow/tie/overflow and illegal-recipe witnesses, plus MPFR intervals. | Implemented and host-validated: 12,666 scalar cases, 28 rows, 13,474 state comparisons, six count descriptors and ten refusals; no compiled LayerNorm or GPU claim. |
| LN1-e: integrated evidence | Explicit-bound native fixtures, actual PREOPT, mapped reopen, strict trace-on/off audit and exact source/target/input/numerical provenance; refuse unbound v1 without mutation. | Bounded evidence implemented: 28 cases/four architectures, 36 v2 contracts/four v1 refusals, 112 target queries, 144 full-tensor invocations/464 rows/375,360 state comparisons. Not executable LayerNorm or GPU proof. |

`semantic.log` must distinguish v1 unresolved facts from LN-REF-1 admission,
count bits, both mean identities/order/finalization, epsilon and t/h/q sequence.
`target-binding.log` records carrier/toolchain/environment evidence and refusal.
`numerical.log` gives exact intermediate bits/NaN class and independent oracle
provenance. `physical-plan.log` costs two mean divisions plus sqrt and reciprocal
division, not one approximate-rsqrt operation. The summary states reference/native
structural/conditional target binding and independent oracle implemented,
bounded integrated evidence implemented and rewrite none. Numerical reports
exist for standalone LN1-d and source-bound LN1-e witnesses; physical-plan
reports remain future obligations.
Semantic/target-gate/coverage logs and native trace rows retain their own scope.

LN1 native-contract decision, 2026-10-28:
[Native LN-REF-1 contract/admission v0.1](AI-COMPILER-LAYERNORM-NATIVE-REFERENCE-CONTRACT-v0.1.md)
specifies v2 under existing logical ID 39 and the same typed ternary carrier.
The exact schema binds both means, count conversion, scalar environment and
sqrt/div semantics; v1 keeps its eight fields and unresolved facts. Explicit
native source declarations are the first producer lane. The current Python
matcher remains v1; model names, options, metadata and samples cannot promote
it. A verified imported v2 image supplies native meaning without an invented
trusted-producer label; provenance receipts separately support source claims.
The original design-only increment registered nothing; LN1-b now implements
the bounded native contract and preservation slices below.

| LN1-b slice | Required implementation / evidence | Status |
| --- | --- | --- |
| LN1-b-design | V2 identity, fifteen-field schema, exact-version and source/structural admission, preflight, canonicalization, image/trace and failure rules. | Specified and implemented in the bounded slices below. |
| LN1-b-native | Append exact-version descriptor and structural checks; reuse explicit-result builder with real v2 validation, gatekeeper and version-specific read-only derivation. Reject public version overflow before UINT16 narrowing. | Implemented; policy-free count bits/footprint predicates, exact C/Python version guards, no reduction cost/selector/lowering dependency. |
| LN1-b-producer | Explicit native LN-REF-1 fixture, runtime formals/result/return and real source position; no automatic Python/v1 conversion. | Implemented as `dsl_normalization_ref_test`; eight variants including mixed/shared-affine/subnormal/count boundary. |
| LN1-b-preservation | V1/v2 semantic identity, actual PREOPT and trace-on/off, mapped reopen/source inspection, mixed-schema/unknown-version/old-image and rollback negatives. Add version dispatch to current v1-only normalization walkers. | Compiler-validated with real PREOPT and separate reader; additive strict auditor/phase logs, v1 replay, no executable rewrite. |

LN1-b implementation evidence: `run_normalization_ref_review.py --suite`
retains eight native variants (ten v2 contracts and one coexisting v1), six
controls per variant, exact count bits, source snapshots, mapped `.B`/`.T`, raw
`.t`, commands/product hashes and strict audited logs. The C++ negative producer
checks every field mutation/omission/duplicate, mixed schemas, malformed/static
domain, footprint overflow, foreign operands, read-only facts and failed
preflight preservation. V2 attribute permutations hash identically; versions
and changed epsilon remain distinct. Three explicit native API tests cover
schema separation and public version narrowing at Python and C boundaries.
Four native v1 variants, six Python v1 cases/sixteen rejections and historical
v1 reopen protect compatibility. The progress ledger points to durable receipts.

Next: LN4 selected executable WHIRL after bounded LN3 analytical comparison, LN2-d and the
independent LN1-d oracle. LN1-c supplies conditional target binding and primitive carriers,
not execution of LN-REF-1. Keep LN2/LN3
cost/selection and LN4 executable WHIRL separate from PREOPT characterization.

LN1-c implementation, 2026-10-28:
[Target arithmetic/environment detail](AI-COMPILER-LAYERNORM-TARGET-ARITHMETIC-v0.1.md)
defines the driver-owned request, read-only active-PU source snapshot check,
exact four-target/toolkit/PTX envelopes, all unsafe/unknown FP-option refusals,
and unchanged v1 semantics. `opt_dsl_normalization_target` uses no reduction
planning/runtime API. Its standard `ASM_STMT`/ordered `ASM_INPUT` primitives
reuse the current CUDA emitter, not target-gated legacy intrinsic ordinals.
The initial pointer-scalar route deliberately uses a memory clobber and must
charge loads/stores/effects in any later complete profitability model.

Review passed: 39 actual queries per target, strict/source/version/refusal
audits joined to PREOPT, trace-off parity, before/after scalar mapped images
and diffs, generated `.cu`, explicit rn/no-FTZ PTX and offline cubin assembly.
The summaries distinguish conditional ISA/carrier binding from actual compiler
acceptance, oracle results and GPU proof. No automatic LayerNorm selection,
new option, v1 promotion or production register-output route is introduced.

LN1-d implementation, 2026-10-28:
[Independent arithmetic oracle detail](AI-COMPILER-LAYERNORM-ARITHMETIC-ORACLE-v0.1.md)
defines exact binary32 quantization and midpoint-squared sqrt, an independently
implemented MPFR directed-interval checker, and controlled native C0/C1/C2
witnesses. Tests compare every ordered state, permit only NaN-class equivalence,
reject malformed traces and preserve v1. No reduction code/service is imported.
Four-target native fixture/PREOPT replay and sixteen full mapped-image dumps
are verified separately; these images are not executed as normalization kernels.

`numerical.log` must summarize exact policy, primitive/row/state/count census,
illegal-recipe disagreements and rejection/provenance evidence. The summary
must state `COST none`, `DECISION none`, `TRANSFORM none`, GPU unverified and
LN1-e open. Native semantic/target logs retain their own source and maturity.
Validation: 14 new oracle/schema tests, 58 existing trace tests, full optimized
and UBSan host reviews. Next integrate explicit source/target/numerical binding
without upgrading v1, then proceed to complete storage/events/costs/lowering.

LN1-e implementation, 2026-10-28:
[Integrated binding detail](AI-COMPILER-LAYERNORM-INTEGRATED-BINDING-v0.1.md)
joins actual native source/target queries and PREOPT facts to exact full-tensor
input payloads and independent numerical states. Seven source variants cross
all four targets; shape/epsilon/alias coverage is checked from actual WHIRL
facts, never inferred from names. Every v2 has baseline/stale-source/FTZ gates;
every v1 has a refusal and no numerical witness. Shared affine value IDs bind
one payload. The auditor verifies exact requests, checker identity, retained
product hashes and complete case/state census; canonical request order survives
JSON reload. No Python source matcher, option, production IR or reduction code changes.

`binding.log` summarizes each row's native identity/target and source line last;
`numerical.log` summarizes same-contract invocations/states/policy and witness
provenance. `optimization.log` collects successful semantic, target and joined
numerical reports; the summary states bounded LN1-e complete, v1 preserved,
cost/decision/transformation none, and storage/events/profitability/lowering/GPU
open. Retain raw native/numerical `.t`, paired `.B`/`.T`, commands and receipts.
Validation: 13 new join tests plus 72 prior oracle/trace tests; full UBSan replay,
56 paired source dumps, four unchanged legacy target fixtures and four v1 dumps.
Bounded native LN2 storage/event plans are now implemented independently of
concurrent reduction work; actual executable LayerNorm remains LN4.

LN2 planning implementation, 2026-10-28:
[Storage/event detail](AI-COMPILER-LAYERNORM-STORAGE-EVENTS-v0.1.md) defines the
WOPT-owned read-only request/binding contract for C0 direct, C1 retained d and
C2 X-to-d row reuse. It reuses source/target APIs and common memory/bank/resource
tables, not reduction planning/runtime code. Version 1 and stale/unsafe source
requests refuse before storage permissions. Exact physical layout, canonical
context/ranges, live lease requirements, read-only aliasing versus disjoint
output, one ordered owner per row, valid-element predicates and all-lane barrier
participation are explicit. Both means keep their native LN-REF-1 arithmetic.

| LN2 slice | Implementation / required tool summary | Status |
| --- | --- | --- |
| LN2-a ranges/ownership | Rebind whole active PU/target, exact contiguous FP32 ranges and leases, canonical allocation metadata/alias rules, unique row/element ownership and pre-access tails. `alternatives.log` gives each gate/refusal and remaining obligations. | Native API and read-only/trace parity tests implemented. No actual runtime lease enforcement. |
| LN2-b row arena/resources | C0 zero SMEM; C1/C2 one padded row plus distinct mu/q slots, checked reservation rounding/current profile budget, scalar contiguous bank mapping. `residency.log` gives every range, requested/reserved bytes, budget/granularity and bank facts. | Implemented with common descriptors. RF allocation/spills, occupancy, GMEM sectors and larger opt-in budgets remain unbound. |
| LN2-c events/generations | Acyclic reachability, mean-reader completion before C2 overwrite, d/q visibility and all readers complete before reuse. `fetch-pipeline.log` gives every successor mask, barrier/participant requirement and refusal. | Native conditional protocol implemented; all original checkpoints remain unchanged. Actual emitted/runtime events are not proven. |
| LN2-d runtime bridge | Fresh source/target/plan rebinding and pointer-free guard export; canonical root/device/context/entry/limit validation, atomic X/gamma/beta/Y leases, gated host launch/drain/consumer/release and failure-safe cleanup. `guard-binding.log` gives exact export joins/refusals; `runtime-guards.log` gives observed host checks/refusals, not invented internal GPU completion. | Implemented as an independent runtime-only bridge; actual native guards and host mocks validated. V1 unchanged. No production CUDA normalization provider, profitability selection or executable WHIRL lowering. |

Validation: 32 source/target cases, 324 queries (124 conditional bindings,
200 refusals), 64 paired full mapped dumps, native immutable-table and quiet
trace checks, all PREOPT controls, eleven new auditor tests plus 85 prior tests.
The current count-limit case admits C0 storage while C1/C2 fail full-row budget;
it neither allocates the huge row nor automatically selects the fallback.
The summary must state runtime enforcement/grid/register allocation unproved,
async unsupported, COST/DECISION/TRANSFORM none and GPU not run. Retain native
`.t`, source checkpoints/dumps, rebuilt WOPT/driver, sources, commands and final
replay. LN3 profitability and LN4 actual WHIRL actions remain separate gates.

LN3 implementation, 2026-10-28:
[Complete profitability detail](AI-COMPILER-LAYERNORM-PROFITABILITY-v0.1.md)
defines an owning-WOPT request for comparable C0/C1/C2 plans, exact native
rebinding, model/profile/RF/budget inputs and an analysis-only result. Explicit
per-warp literal jobs charge all external and pointer-carrier traffic, ordered
arithmetic including division/sqrt issue and dependency latency, SMEM/control/
barriers, fixed RF/shared/CTA slots, waves and invocation overhead. All-miss
global and private-carrier service share one bandwidth engine; no guessed
cache hits or independent overlap discounts. An independent frontier-scan
oracle recomputes schedules/components and safe model bounds.

All still-eligible candidates need complete comparable costs. Unknown/invalid
timing, RF uncertainty, budget and overflow block ranking rather than becoming
zero. Known resource-infeasible candidates are explicitly rejected. Rank nominal
costs separately, then choose the cheapest candidate satisfying
`upper + margin < lower(C0)`, else preserve conditional C0. Evaluate every
alternative, not just the nominal winner. Ties prefer C0; margin cannot wrap.
Reuse common evolution/candidate/cost/plan/fallback services; export the selected
guard freshly but retain every runtime/lowering obligation and analysis-only
flag. The source/matcher v1 and mapped-image layout remain unchanged.

The optional generic scalar hardware extension leaves all existing description
layouts/values unchanged. Built-in extensions are incomplete, not guessed from
GEMM rates. Per-field provenance, units and resource-envelope origin are traced.
The bounded native matrix adds single-row/multi-wave shapes, synthetic timing
preferences, uncertainty/margin/tie, missing/invalid fields, RF pressure, capacity,
budget and overflow controls. Retain raw `.t`, all report logs, paired full
mapped inspections, real PREOPT controls, scope/table/trace parity, sanitizer
evidence and immutable final-path replay. LN4 must prove the selected WHIRL,
carrier storage, loops/tails/barriers, entry/register/launch/runtime conformance;
no production provider or GPU claim follows from analytical selection.

LN3 acceptance: implementation `d5da1c1d`; 40 source/target cases, 728
comparisons, 2,184 candidate costs (1,100 complete), 80 full mapped dumps and
160 actual PREOPT controls. All 32 earlier source cases remain byte/semantic
compatible. The independent oracle, 108 focused tests, 40 scoped ASan/UBSan
cases, three shared-service regressions and 136 host guard invocations
(42,884 checks) pass. Final-path replay from authenticated retained source and
binaries matches traces, images, guards and reports and repeats those checks.
See the [progress ledger](AI-COMPILER-OPTIMIZATION-PROGRESS.md) for immutable
primary/replay paths. These are model/host results, not GPU execution.

Next execution package is LN4: rebind and revalidate the selected source,
profile, recipe and guard; materialize that recipe in authoritative high-level
WHIRL; retain before/after full mapped evidence and actual action traces;
prove tails, carrier/frame storage, uniform barriers and slot reuse; emit CUDA
from WHIRL and bind entry/launch/runtime obligations. A different carrier,
register budget or schedule requires recosting, not reuse of stale LN3 costs.
Driver/default integration must not silently authorize v1 or an incomplete
profile. Native SKU/cache/timing calibration and GPU verification remain LN6.

LN4 implementation, 2026-10-28:
[Selected executable WHIRL detail](AI-COMPILER-LAYERNORM-EXECUTABLE-LOWERING-v0.1.md).
`WOPT_DSL_prepare_normalization_lowering` recomputes LN3 and requires exact
expected-result agreement in the active analysis PU. The driver creates/selects
an empty device PU; `WOPT_DSL_materialize_normalization_device` fills only that
scope. C0 has three ordered loops/no SMEM; C1 has four loops/four uniform
barriers; C2 has five loops/five barriers and explicit X-to-d arena reuse.
Private pointer carriers preserve all rn arithmetic and separately rounded
stages. Source v1 is never promoted. No reduction implementation is imported.

Required acceptance: fresh source/plan/guard joins and full independent C0/C1/C2
cost recomputation; before/after source and device `.B`/full `.T`; native mapped
reopen identity; positive trace-off image/product parity; stale selection,
unsafe FP, nonempty scope and corrupted body/attributes refused; actual
`whirl2c -cuda`, PTX/cubin assembly and RF/shared-resource audit; emitted
control/access code under explicitly substituted host CTA/scalar leaves versus
the exact-rational oracle, including tails, aliases and exceptional values.
`lowering.log` summarizes actual materialization actions, `compile.log` actual
offline tools/resources, `numerical.log` host substitutions and output checks.
Retain raw `.t`, generated `.cu`, manifest, all reports and immutable replay.
The explicit API does not connect unknown built-in profiles to default driver
dispatch; a production CUDA provider and native GPU results remain separate.

LN4 bounded acceptance, implementation `fa2e0b1e`: 65 cases, 45 selected
kernels (C0 13 / C1 4 / C2 28), 20 refusals/no-choice outcomes, 220 full
mapped dumps, 260 actual PREOPT controls and 113 focused tests. All 45 kernels
emit from mapped WHIRL, compile to PTX/cubin and fit the declared RF/static
shared reservations. Positive trace-off image parity and native mutation
controls pass. Host substitutions execute 360 cases with 43,464 exact-oracle
output checks; 65 scoped compiler sanitizer cases, 45 sanitized host kernels,
45 native guard invocations / 14,236 host checks and three shared-service
regressions pass. Immutable replay reproduces all images/traces/reports/guards/
PTX/cubins and repeats validation. See the
[progress ledger](AI-COMPILER-OPTIMIZATION-PROGRESS.md) for retained identities.

LN4 driver/JIT request-profile integration, 2026-10-28:
[Request boundary v0.1](AI-COMPILER-LAYERNORM-DRIVER-REQUEST-v0.1.md).
Paired `-DSL:normalization_request=<JSON>:normalization_output=<fresh.B>` plus
explicit `gpu_arch` enables a terminal backend checkpoint at O3/n64/strict FP.
WOPT decodes a bounded closed schema, binds exact native source/target/profile,
derives fixed C0/C1/C2 storage/events and prepares the complete cost-gated choice
after PREOPT. The driver owns resident PU lifetime, context/BE-scope registration,
empty device creation, before/after standard mapped writing and no-replace
publication. Preserve source PU/interface metadata; add the pointer kernel's
owner-qualified physical-formal records. Ordinary pointer formals are not
tensor-managed merely because mixed-image ABI coverage records them.

Typed JIT calls use the same owned request/preparation contract. Reject unknown
or stale timing, v1, unsupported levels/layouts and unsafe compiler/host FP;
do not set FTZ/DAZ or rounding on behalf of the calling service. The CLI before
checkpoint is isolated because standard SSA writing consumes its manager; the
typed API neither forks nor creates a general compiler service session.

Required tool summaries: `request.log` reports source/target/profile/provenance,
request gates and publication; `physical-plan.log` records complete candidates,
costs and reason; `lowering.log` actual WHIRL actions/mapped identity;
`compile.log` offline assembly/resources; `numerical.log` emitted-code host
oracle checks. Collect all successful phase content in `optimization.log` and
state enabled/refused/selected/materialized/GPU-unverified coverage in
`optimization-summary.log`. Keep full `.t`, request JSON, before/after `.B` and
`-st -src` `.T`/raw diff and WHIRL-derived `.cu`.

Compiler-side acceptance: 36 selected kernels (C0 4 / C1 4 / C2 28), 66
refusals, 193 full mapped inspections, 117 focused tests, offline PTX/cubin and
RF/shared checks, 288 emitted-code host datasets / 26,240 output checks.
Scoped sanitizers pass 36 native requests, 36 real backend-driver executions,
36 reopens, 49 decoder inputs and 36 host kernels, with byte-identical image
and binding parity. Five shared regressions pass. Two broader fixture failures
are independently reproduced with the pre-change gatekeeper and remain
baseline issues, not passing tests. SSE exception-unmask writes are ignored
by this emulator and reported UNSUPPORTED; independent SSE rounding and the
remaining host/compiler FP gates are tested. No GPU verification is claimed.

Implementation `236f52eb` and immutable final-path replay are accepted; see the
[progress ledger](AI-COMPILER-OPTIMIZATION-PROGRESS.md) for primary/replay
identities and exact normalization/correction rules. Replay repeats the core
driver, mapped, offline-CUDA, host-oracle and focused-test checks. Sanitizer and
baseline-isolation evidence is authenticated from the primary package rather
than rerun. Preserve the original comparator failure and corrected exact-byte
handling of the deliberately malformed UTF-8 input.

LN4 compiled-entry follow-on, 2026-10-29:
[Compiled-entry detail v0.1](AI-COMPILER-LAYERNORM-COMPILED-ENTRY-v0.1.md).
Implemented a derived review packager for exact guard/entry/body/resource/image
identity and a separate optional CUDA Driver adapter. Copy/hash cubin before
module loading; query actual context/device, registers/static shared, four
pointer parameters, no mandatory cluster and selected occupancy floor. Refuse
mismatch for explicit recost rather than substituting a plan. Launch exact
subrange pointers at selected geometry with zero dynamic shared. Existing
runtime guards retain canonical leases and failure-safe readiness/drain/consumer
ordering; private ticket associations pin the module through wrapper close.
Failed rollback unload returns a cleanup-only handle rather than losing ownership.

Required tools: `compiled-entry.log` reports source/entry/seals, parent/image
hashes, RF/shared reservations and resident floor. `provider.log` reports actual
resource observations, admit/launch/drain failures, module pins and unload.
Both keep the first-line description and source-line-last compact trace rows.
Collect full successful phase content in `optimization.log`; summary must
separate unchanged compiler/mapped evidence, mock API enforcement, deployment
integration and real GPU certification. No new compiler option or mapped layout.

Compiler-side acceptance: 36 packages/adapter cases, 19,860 adapter checks,
11,392 independent base-runtime checks and 124 focused Python tests. Scoped
ASan/UBSan with leak checking passes the same runtime matrix; 288 generated
package/guard/raw-trace/report files have exact normal/sanitized parity.
The authenticated request producer retains 193 full mapped inspections; its
compiler sources/images remain unchanged and are reused, not regenerated.
Implementation `50335e35` is accepted with final-path source rebuild/replay of
the normal and sanitized matrices plus 124 focused tests. All 576 derived
package/guard/raw-trace/report files reproduce byte-for-byte without
normalization. The progress ledger records immutable primary/replay identities;
indexes/current links were updated only after successful replay.

LN4 compiler-side closure, 2026-10-29:
[Selected host dispatch and modes v0.1](AI-COMPILER-LAYERNORM-HOST-DISPATCH-v0.1.md).
The explicit request checkpoint supports `normalization_mode=standalone|service`;
service is its compatibility default, not a change to the proposed eventual
openpy default. Standalone adds a driver-owned ordinary host PU with two opaque
pointer formals, selected plan/body constants, an effectful runtime call,
immediate status capture and return. Service omits the host PU. Both retain
unchanged source PUs and the same cost-selected device semantics.

Ordinary whirl2c with `normalization_host_entry=<manifest host_dispatch>` admits
the exact high-level wrapper before return lowering and emits host C. CUDA mode
continues to emit device PUs only. The compiled-entry packager retains relative
host C/header/support-header files and their hashes; the optional SDK has an
explicit install target without changing the legacy runtime installation.
The checked runtime ABI compares plan/body identities under its operation token
before reading roots or performing allocation/copies. Mismatch, failed dispatch
and cleanup propagate to the caller without changing the selected plan.

Acceptance: 36 cases / 792 scenarios per normal and sanitized mode, 30,368
consumer checks and 10,152 CUDA API mock checks per mode; 144 full independent
mapped dumps, 108 native host-identity mutation refusals, 40 mode/extraction
refusals and nine standalone level/ABI/FP/target/v1/publication refusals.
All 135 focused Python tests pass; installed SDK/public C ABI and shared
compiler boundaries pass. Service and standalone device sources match except
the timestamp banner; all 72 PTX/cubin files match the authenticated prior
numerical producer exactly. Its 288 datasets / 26,240 numerical checks are
inherited, not rerun as new GPU evidence. Implementation `046b198b` and immutable
final-path replay are accepted; the progress ledger records both paths.
Replay repeats all compiler outputs, host/runtime/CUDA builds, sanitizer cases,
refusals and 135 tests: 864 byte-exact files, 648 controlled-normalized files
and 216 trace/entry joins. Frozen compiler binaries and primary build proof are
authenticated, not falsely described as a fresh compiler rebuild. The original
consumer regressions also preserve 720 prior artifacts exactly in both modes.

`host-dispatch.log` summarizes mode, actual host/device entries, selected
constants, mapped ABI/refusals, emitted/compiled host C, source preservation and
device parity. `execution.log`/`provider.log` retain movement and resource events;
full `optimization.log` includes all phase reports. Summary must distinguish
compiler-side LN4 completion, mock runtime handoff, inherited numerical evidence,
application-owned deployment callbacks and the open LN6 native gate. No main,
performance harness, general compiler session or inference-service policy is
silently generated. LN5 refinements remain separately authorized.

LN4 execution-consumer follow-on, 2026-10-29 (host integration superseded above):
[Consumer detail v0.1](AI-COMPILER-LAYERNORM-EXECUTION-CONSUMER-v0.1.md).
Implemented an optional runtime-only consumer for host roots, borrowed registered
device roots and mixed placement. It uses the caller's shared registry across
consumers, groups canonical roles, acquires leases before input movement, and
copies only guard-sized subranges. READY/PUBLISH compose caller joins with H2D/
D2H work; failed work pins storage/host loans through quiescence and retry/cancel.
Partial allocations remain owned, imported roots are never retired/freed, and
completed chunks/copyback are not repeated. Atomic operation admission rejects
callback/concurrent reentry without relocking a nonrecursive mutex.

`execution.log` must summarize ownership, host/mixed/device mode, copy extents,
shared-lease conflicts, failed/retried phases, quiescence and retirement/free.
Extract `provider.log` from the same raw trace; collect it and inherited
`compiled-entry.log` with execution content in `optimization.log`. All logs keep
the first-line description and source-line-last records. Summary distinguishes
sentinel movement tests, inherited numerical/mapped evidence and real GPU gates.

Acceptance: 36 entries / 792 scenarios, 30,224 consumer checks, 10,152 mock API
checks and 129 focused Python tests. Existing adapter/base-runtime checks pass
19,860 / 11,392, with 72 raw regression traces identical to the prior receipt.
Leak-checked ASan/UBSan passes the same matrix; 360 files have exact normal/
sanitized parity. Additive snapshot declaration leaves the guard ABI unchanged;
its seven BE/WOPT object consumers rebuild byte-identically and gain no runtime
symbol dependency. Reuse the authenticated compiler producer and 193 full
mapped inspections; no new transformation or GPU numerical execution is claimed.

Implementation `e72d3f4c` is accepted with immutable final-path source rebuild
and replay. Both normal and sanitized matrices and all 129 focused tests pass;
720 package/guard/raw-trace/report comparisons are byte-exact without
normalization. Header reverse-compile compatibility is authenticated primary
evidence, not repeated by the runtime replay. The
[progress ledger](AI-COMPILER-OPTIMIZATION-PROGRESS.md) records both immutable
receipts and directly reviewable execution/provider evidence.

Next LN4 compiler package: selected host-PU call emission and driver/service
packaging that invokes this consumer without inventing a second device producer.
Reviewed deployment hash/buffer/producer/consumer/quiescence services, general
compiler-session lifecycle and calibrated profiles remain separate. Keep v1 and
incomplete timing ineligible; performance harness generation stays opt-in.
Actual allocation leases, entry resolution, static/dynamic shared admission,
register/launch limits and device completion must be enforced by the production
adapter. No ordinary source compilation or GPU execution is implied by the
accepted explicit API; native GPU numerical/performance calibration remains LN6.

LN2-d implementation, 2026-10-28:
[Runtime guard detail](AI-COMPILER-LAYERNORM-RUNTIME-GUARDS-v0.1.md) defines the
83-word host-native guard ABI, fresh export and exact manifest matching, separate
runtime-only library, canonical backing/lease registry and failure-safe host
protocol. Tests consume native-exported guards, mutate every field and check
live roots, device/context, grid/thread/shared limits, shared immutable inputs,
exclusive outputs, reentrant/concurrent work, ambiguous launch/drain and consumer
failures. Host-test entries refuse production admission. Internal nodes 2..10
cannot be host-observed through this API; they remain a selected-kernel provider
obligation until executable WHIRL lowering proves their implementation.
The full native suite retains PREOPT trace controls, v1 refusals, all original
mapped source checkpoints and exact source lines. Every condensed report begins
with its summary description. No new compiler option/trace bit or binary image
layout, no implicit fallback, and no dependency on reduction coding.
The LN2-d handoff to bounded LN3 is satisfied above; next LN4:
selected WHIRL/entry/launch/internal-event conformance. Real CUDA provider and
GPU certification stay explicitly open, not prerequisites for compiler-side work.

Keep reduction code/tests/receipts untouched for this contract design. Native
LN1-b work needs existing common builders and PREOPT, not completion of the
other chat's reduction profitability milestone. Later arithmetic/lowering
service reuse is a reviewed integration. `semantic.log` distinguishes verified
v2 arithmetic from producer history and still-unbound target/storage/costs;
the additive `AI_NORM_REF` schema does not change v1 FORM/FACT rows.
No producer audit report is relabeled as a native WOPT trace. All reports
retain their summary first line and explicit maturity/no-rewrite status.

R1 sub-gates, kept independent of MMA1's contracts/target profiles:

| Slice | Current status | Next evidence / required tool summary |
| --- | --- | --- |
| R1-a: source fixtures/census | Implemented for all six blocks. | Preserve exact source/FX/shape/argument census and explicit native gaps. |
| R1-b: source semantic derivation | Implemented for exact rank-2 FP32 row reduction, stable Softmax and affine LayerNorm, in that order. No model-name dispatch or graph mutation. | Report output/reduction domains, logical accesses, alias/effect facts, state/merge/finalize recipe, epsilon/denominator, ownership obligations, graph fingerprint and unresolved conditions. |
| R1-c: numerical witnesses | Implemented strict/permitted CPU comparisons with independent FP64 oracles, adversarial cancellation/overflow and unsafe-formulation negatives. No compiler authorization from sample agreement. | Report permission rejection separately from numerical/domain rejection; retain thresholds/errors, source as well as alternative failures, exact inputs/results and remaining general-accuracy obligations. |
| R1-d: native canonical characterization | Partial: native row-sum, stable-Softmax and centered affine population normalization contracts with WHIRL-derived characterization and exact Python ingestion implemented. General forms and executable lowering remain open. | Six Python normalization API/driver images and four native fixtures, plus prior row-operation cases; separate FORM/FACT tags, strict entry/exit audit and source lines. `semantic.log` reports state, affine broadcasts, denominator/epsilon, numerical permissions/unknowns and alias/owner/storage obligations without executable-plan claims. |

R1-b/c produce analysis-only `semantic-summary.log`, not compiler `.t` or a
transformation report. No candidate is selected, no physical plan is costed,
and no native optimization gate is closed by this frontend milestone.

R1-d next sequence, independent of MMA1:

1. Completed: connect the exact source row-sum matcher to the native
   explicit-result builder, runtime formal/result/return and native driver;
   preserve source positions and numerical prohibitions. See the
   [ingestion detail and retained receipt](AI-COMPILER-NATIVE-REDUCTION-CONTRACT-v0.1.md#python-ingestion-increment-2026-10-27).
2. Completed for bounded row sum: derive state, access and numerical facts
   from canonical native WHIRL. No FX/sample/debug fact is authoritative.
   Generalize axes/types only through separately reviewed contracts; carry
   strict permissions and explicit unknowns into later legality/selection.
3. Completed for bounded native stable Softmax: explicit FP32
   max/subtract/exp/sum/divide contract, active-PU PREOPT preservation and
   canonical-WHIRL characterization. See the
   [native Softmax contract](AI-COMPILER-NATIVE-SOFTMAX-CONTRACT-v0.1.md).
   Completed: connect the exact Python stable-Softmax matcher through the
   explicit-result builder and standalone driver; retain division-site source
   positions, five native/PREOPT cases and ten prepublication rejections.
   Completed for bounded normalization: publish the native centered population
   affine FP32 contract and derive numerical/broadcast/state/epsilon facts in
   actual PREOPT, including ternary emitter integration. See the
   [normalization contract and evidence](AI-COMPILER-NATIVE-NORMALIZATION-CONTRACT-v0.1.md).
   Completed: connect its shared exact Python matcher with three runtime
   formals, binary32 epsilon preflight and final-addition source location;
   six API/driver PREOPT cases and sixteen prepublication rejects. Preserve
   raw `.t`, source-interleaved `.T`, numerical witnesses and immutable receipt.
   Numerical binding and executable
   row-operation selection/lowering remain open.
4. Only then compare legal executable alternatives and lower the selected
   plan into WHIRL. Verification-only trace events do not count as optimizer
   actions. REGION support must be explicit, never inferred by whole-PU traversal.

`locality.log` summarizes access-lifetime/alias obligations;
`residency.log` physical assignment/reservation; `fetch-pipeline.log`
generation/completion/reuse and added waits; `physical-plan.log` complete
selection and WHIRL actions. R0's standalone `comparison.log` is research
output, not a WOPT `.t` trace or a compiler transformation report.

R2 reduction execution queue, independent of MMA1:

| Slice | Status / required action | Required tool summary |
| --- | --- | --- |
| R2-a: numerical binding | Bounded native v2 implemented: positive-zero ascending left fold, per-add FP32 RNE, gradual underflow, no traps/observable flags, NaN class policy. No silent v1/framework-sum upgrade. | `semantic.log`: source version/order/environment/NaN policy, exact source line and PREOPT preservation; unresolved target/real-sum accuracy. |
| R2-b: legal recipes | Direct ordered and staged ordered numerical recipes implemented as a read-only native query; staged bytes `4*min(C,N)` checked against per-active-row budget. Partition tree forbidden. | `alternatives.log`: full set, chunk, scratch/budget, numerical/capacity rejection reason; target unbound, selected false. |
| R2-c: arithmetic/storage/event binding | Direct compiler contract implemented: exact existing architecture lookup, scalar non-FTZ `add.rn.f32` policy, checked canonical allocation subranges/leases, injective row mapping and acyclic host event dependencies. Runtime obligations remain explicit, not discharged by the binder. Staged copy/reuse/tails are extended in R2-c2 below. No MMA profile substitution. | `target-binding.log`: ISA/policy and refusal reasons, not native certification. `residency.log`: footprints/ranges/alignment/lease/alias/owner obligations. `fetch-pipeline.log`: readiness/completion/consumer/release dependencies and rejection; no barrier/async claim. |
| R2-c1: direct runtime guard wiring | Implemented bounded host-mock enforcement: fresh native guard export, existing tensor-ABI validation, canonical backing-root resolver/registry, atomic range leases, exact manifest admission, six-event state machine, conservative failure/drain/abort. Separate runtime, no backend linkage or MMA1 dependency. Production CUDA adapter, selected host/device WHIRL wiring and instruction conformance remain open; no executable reduction selection is claimed. | `runtime-guard.log`: source/guard joins, admitted/refused tickets, aliases/conflicts, completion/consumer/release, failure recovery. `optimization-summary.log`: host-mock proof and explicit open execution/certification gates. Preserve native/PREOPT and runtime `.t`, `.B`/`.T`, guard snapshot and checksums. |
| R2-c2: staged copy/storage/tail binding | Bounded synchronous same-owner staging implemented: reuse direct gate/recipe query; one disjoint shared slot per row-thread, checked padded per-CTA reservation, full-copy visibility before ascending reads, last-read release before next generation, exact column/CTA tails. Target resource figures remain planning envelopes and mask 255 remains outstanding. Async/cooperative/multi-slot copies are refused. No MMA1 or existing runtime ABI change. | `alternatives.log`: all bindings/refusals. `residency.log`: slot partition/extent/padding/reservation and resource provenance. `fetch-pipeline.log`: visibility/carry/tail/active-row rules and planned slices, not executed copies. `numerical.log`: host slice/oracle witnesses. Summary explicitly retains staged runtime, complete costs, selected WHIRL and GPU gates. |
| R2-d: complete costs and selection | Open: compare all legally bound direct/staged plans, including dependent additions, delivery, added staging traffic, occupancy, sync/launch and overlap. Keep direct fallback. | Component costs/units/provenance, legality failures, selection reason and unhidden readiness; no selection if source or target is unbound. |
| R2-e: selected WHIRL lowering | Open: produce high-level loops from the selected plan, retain before/after `.B`/`.T`/diff, emit from WHIRL and later certify on hardware. | Actual WHIRL actions distinct from query/verification events; emitted code and numerical/resource/performance evidence. |

The native query is not yet an automatically enabled production optimizer.
The [runtime guard detail](AI-COMPILER-REDUCTION-RUNTIME-GUARDS-v0.1.md)
specifies the implemented R2-c1 boundary, trusted adapter obligations, exact
failure behavior and independent trace auditor. This does not remove R2-d/e.
The [staged binding detail](AI-COMPILER-REDUCTION-STAGED-BINDING-v0.1.md)
specifies R2-c2 and why the direct-only runtime guard cannot stand in for staged
scratch/copy/lifetime enforcement. Next is R2-d complete costs and comparison,
not automatic selection based on successful binding or presumed overlap.
Actual PREOPT uses the existing AI trace controls for additive
`AI_REDUCE_NUM` binding rows; the focused planner emits `AI_REDUCE_ALT` under
its caller-supplied optional trace stream and verifies identical trace-off facts.
Both paths retain positional headers/source-line-last and no-selection claims.
Host numerical evidence uses an independent integer binary32 oracle, thirteen
adversarial vectors, 104 direct/staged checks and 2,048 pair checks; samples
do not grant numerical permission or certify generated GPU code.

The [direct-fallback binding detail](AI-COMPILER-REDUCTION-DIRECT-BINDING-v0.1.md)
specifies `WOPT_DSL_bind_reduction_direct`, eight native cases and a positional
`AI_REDUCE_DIRECT` auditor. Successful stage mask 15 means source/ISA/storage/
owner-event compiler contracts are consistent; outstanding runtime mask 15
still requires canonical actual buffers, live leases, event enforcement and
launch conformance. It is not a profitability decision, executed guard or
runtime proof. No request/log may become a second executable source of truth.
Selected instruction, address, owner and host-contract actions must first be
materialized in WHIRL before code emission.
For ordered-add lowering, inspect/reuse the existing NVISA
`INTRN_F4ADD_ROUND -> TOP_add_rn_f32` route, explicitly addressing its
`TARG_NVISA` availability and CUDA spelling in the host-built path. This
increment changes neither intrinsic encoding nor emitter support.

Open64 adopts the following design rules from the versioned design:

1. Tensor identity is preserved through a TensorEvolutionGraph rather than
   being replaced by unrelated layout, shard, tile, buffer, and fragment
   records.
2. Fusion, layout, placement, sharding, residency, tiling, fetch, pipeline,
   and runtime choices remain candidates until a complete legal plan has an
   explicit cost record.
3. Profitability belongs to an `OptimizationPlanIR`, not to an isolated local
   rewrite.
4. Common infrastructure owns reusable lineage, representation, memory,
   parallelization, candidate, plan, cost, guard, and telemetry concepts.
   AI domains own Attention, MoE, KV-cache, serving-state, and comparable
   semantic extensions.
5. The fixed architectural phase order is `AI-P0` through `AI-P11`. Individual
   phases are independently controllable for debugging, but their order is not
   user-reorderable.
6. Runtime selection chooses only among statically certified alternatives. It
   does not repair an illegal plan or invent a new schedule.
7. Existing Open64 services remain the implementation foundation: WHIRL and
   TensorDescriptorIR, VHO orchestration, PREOPT/WOPT, LNO dependence and
   locality analysis, target information, loop multiversioning, feedback, and
   mapped-image inspection.
8. Before a phase advances from placeholder to implementation, its architecture
   section must complete the reusable phase-rationale contract in Section 3.1
   of the design document: problem, inputs, candidate space, performance
   mechanism, legality, cost uncertainty, downstream consumers, ownership
   boundary, fallback, and review evidence. A generated candidate alone is not
   a performance claim.

## Optimization Scope Contract

The implementation follows Open64 compilation scope. A phase must not perform
interprocedural analysis merely because a managed table contains identities
from multiple PUs.

| Compiler mode | Maximum optimization scope | AI optimization responsibility |
| --- | --- | --- |
| `-O0` | Legality and direct lowering | Gatekeeper, mandatory shape refinement, descriptor verification, deterministic baseline implementation selection, and straightforward lowering only. No candidate search or optional transformation. |
| `-O1` | Basic block | Local canonicalization and low-risk local cleanup only. No whole-PU graph-plan selection. |
| `-O2` | One PU and its CFG | Semantic tensor/lifetime analysis, local candidate construction, semantic fusion, logical-layout alternatives, and other target-independent graph optimization whose legality and profitability are PU-local. |
| `-O3` | Canonical loops and one-PU target plan | Memory hierarchy, parallelization, sharding intent, communication derivation, residency, hierarchical tiling, async movement, kernel scheduling, guarded runtime variants, and telemetry instrumentation. |
| `-ipa` | Multiple PUs | Explicitly requested propagation or refinement of summaries and plans across PU boundaries. Cross-PU transformation remains limited, reviewed, and separately controlled. |

The backend continues to process one active PU at a time. Per-PU analysis,
REGION handling, symbol-table access, mutation, and verification belong to the
normal backend/VHO driver lifetime. A future IPA phase consumes compact,
versioned summaries; it does not retain local `WN *`, `ST *`, or `CODEREP *`
pointers after the owning PU is inactive.

## Pipeline Placement

The planned per-PU flow is:

```text
mapped binary Very High Level WHIRL
  -> DSL gatekeeper
  -> mandatory tensor shape refinement
  -> DSL canonicalization and PREOPT preparation
  -> VHO DSL AI optimization context
       AI-P0  semantic tensor analysis
       AI-P1  lifetime, reuse, and locality analysis
       AI-P2  high-level fusion candidates
       AI-P3  logical layout alternatives
       AI-P4  placement and sharding alternatives
       AI-P5  communication derivation
       AI-P6  local physical layout and residency
       AI-P7  multi-level tile-plan construction
       AI-P8  fetch, prefetch, and async movement plans
       AI-P9  physical plan and implementation selection
       AI-P10 certified runtime variants and guards
       AI-P11 telemetry bindings
  -> selected-plan verification
  -> VHO_DSL_Lower_Driver
  -> language VHO lowering
  -> existing backend optimization and code generation
```

At `-O0`, the optional AI optimization context is absent. The baseline
implementation selector consumes the same verified logical operator and emits
the direct executable form.

## Existing Open64 Integration

### VHO orchestration

Do not create an independent pass manager. Extend the fixed-order service in:

```text
osprey/be/vho/dsl_opt.h
osprey/be/vho/dsl_opt.cxx
```

The implementation should introduce one per-PU optimization context whose
lifetime spans the registered DSL stages. Existing stage enum values and
callback APIs remain compatibility wrappers. New phase controls are append-only
or are implemented as ordered subphases inside the reviewed owning stage; do
not renumber a published enum.

Proposed new orchestration files:

```text
osprey/be/vho/dsl_ai_opt.h
osprey/be/vho/dsl_ai_opt.cxx
osprey/be/vho/dsl_runtime_variant_opt.h
osprey/be/vho/dsl_runtime_variant_opt.cxx
```

`VHO_DSL_AI_Optimize_Program_Unit()` owns active-PU traversal, phase ordering,
analysis lifetime, candidate budgets, selected-plan application, diagnostics,
tracing, and final per-PU verification. It does not own common record schemas,
operator semantics, Python capture, or target code generation.

The directory boundary is semantic, not merely organizational:

- `common/com` defines IR records and stable IDs, constructs/interns records,
  performs structural verification, and provides generic access and printing;
- `be/vho` captures PU-local facts from WHIRL, discovers candidates, evaluates
  legality and cost, selects plans, and applies VHO transformations;
- `be/opt` owns decisions requiring CFG, SSA, CODEREP, value numbering, PRE,
  or other WOPT state;
- LNO owns canonical-loop decisions and IPA owns explicitly cross-PU work.

A common IR constructor must not decide which record should be created or
selected. The owning phase computes that content and calls the common creation
API. This boundary applies retroactively to AIO services as they are revised;
new milestones must satisfy it when introduced.

### Common semantic substrate

Proposed common services, introduced only as their milestones require them:

```text
osprey/common/com/dsl_tensor_evolution.h
osprey/common/com/dsl_tensor_evolution.cxx
osprey/common/com/dsl_opt_plan.h
osprey/common/com/dsl_opt_plan.cxx
osprey/common/com/dsl_memory_plan.h
osprey/common/com/dsl_memory_plan.cxx
osprey/common/com/dsl_runtime_variant.h
osprey/common/com/dsl_runtime_variant.cxx
```

These common services define and create IR only. They use stable IDs and
fixed-layout records where persistence is required, and may provide structural
verification, generic accessors, and logical printers. They must not harvest
PU facts, discover candidates, model profitability, select an optimization,
or apply a transformation. They must not expose VHO, WOPT, LNO, backend,
Python, CUDA, or vendor-library types in public common interfaces.

### Existing analysis and transformation engines

- Tensor shape facts come from the compiler-owned shape-refinement service.
- PREOPT canonicalizes WHIRL before candidate selection.
- WOPT supplies SSA, value numbering, copy propagation, PRE, CSE, and control
  flow optimization where DSL semantics have reviewed logical CODEREP support.
- LNO supplies dependence, canonical-loop, locality, cache, tiling, and
  guarded-multiversioning design and services. New tensor planning wraps or
  extends these facilities; it does not reproduce them independently.
- Target information supplies stable architectural capabilities. Measured
  tuning data remains separate from architectural legality.
- Existing profile and feedback infrastructure is the starting point for
  `AI-P11`.

## IR Families And Invariants

### TensorEvolutionGraph

The graph starts with the canonical TensorDescriptorIR value and creates
immutable evolution nodes for semantic, logical-layout, distributed, local,
tile, staged-buffer, register-fragment, and instruction-fragment forms.

Required invariants:

1. Every node has a stable graph-local ID and one semantic source tensor.
2. An edge identifies one reviewed transformation kind and whether it
   preserves logical semantics.
3. Descriptor/type changes create or reuse immutable canonical descriptors;
   they never mutate a sealed tensor `TY_IDX` in place.
4. A provisional node is not silently projected into executable WHIRL.
5. Selected nodes retain lineage to the source value and transformation plan.
6. Cycles, orphan nodes, incompatible descriptors, and unowned PU-local values
   fail verification.

### OptimizationCandidateIR

A candidate records one alternative and its dependencies. It is immutable
after publication into the per-PU candidate arena. Refinement creates a child
candidate rather than changing the meaning of a parent already referenced by
another plan.

Every candidate records:

- candidate kind and semantic region;
- source and result evolution-node IDs;
- legality state and diagnostic reason;
- required assumptions and runtime guards;
- parent candidate and refinement relation;
- estimated search cost and deterministic ordering key; and
- owning phase and source provenance.

### OptimizationPlanIR

A plan is the unit of legality and profitability. It binds compatible fusion,
layout, placement, sharding, communication, residency, tile, fetch, pipeline,
kernel, and runtime-guard choices.

No transformation is selected merely because it is legal. A selectable plan
must have:

1. complete legality evidence;
2. a `CandidateCostIR` with known confidence and provenance;
3. compatible descriptors and evolution edges;
4. resource use within the selected target profile;
5. a deterministic fallback, including the `-O0` baseline when applicable;
6. bounded compile-time search evidence; and
7. a post-selection verifier result.

### CandidateCostIR

Store raw and unhidden costs separately:

```text
T_total = T_compute
        + T_memory_unhidden
        + T_communication_unhidden
        + T_sync
        + T_launch
        + T_runtime_selection
```

Every term carries units, confidence, source, and target-profile identity.
Unknown cost is not zero. A plan with insufficient cost confidence remains
unselected or becomes an explicitly guarded measurement candidate.

## Binary WHIRL Strategy

The first milestones keep candidate graphs in compiler memory and print them
only in phase traces. This avoids freezing immature schemas into ELF sections.

A mapped-image section is proposed only when at least one of these requirements
is demonstrated:

1. a later compiler process must consume the plan;
2. human inspection requires selected-plan evidence after process exit;
3. runtime selection needs certified variant records; or
4. IPA needs a stable summary boundary.

Any new section requires, in the same staged change:

- fixed-width row contracts and explicit alignment;
- capability and revision handling;
- complete reader/writer/mapped-load validation;
- `ir_b2a -st -src` logical printing;
- current and previous-reader behavior;
- malformed-image and no-mutation tests; and
- a documented migration path.

No private C++ object, STL container, pointer, `WN *`, `ST *`, `CODEREP *`, or
backend-local ID may enter a binary WHIRL image.

## Option And Debug Contract

The driver passes the complete option set to every phase. AI optimization
selects its own options and silently ignores unrelated options.

The proposed controls are grouped under `-AI:` and introduced with their
owning milestones:

```text
-AI:enable=on|off
-AI:p0=on|off ... -AI:p11=on|off
-AI:check_only=on|off
-AI:max_candidates=<n>
-AI:max_plans=<n>
-AI:dump_candidates=on|off
-AI:dump_selected_plan=on|off
-AI:checkpoint_phase=<0..11>
```

The optimization level supplies defaults; an explicit phase option may disable
an activity for triage but cannot reorder phases or enable a scope broader than
the active compilation mode. In particular, a phase option cannot turn an
ordinary per-PU compilation into IPA.

## Milestone Queue

### AIO-0: Contract Inventory And Baseline

Status: completed on 2026-09-24. The authoritative inventory, ownership
matrix, gap analysis, and baseline findings are recorded in
`AI-COMPILER-OPTIMIZATION-AIO0-INVENTORY.md`.

Actions:

1. Reconfirm the v0.1 design against merged `develop`.
2. Inventory current TensorDescriptorIR, shape, layout, placement, sharding,
   REGION, call-ABI, effect, ownership, and source-provenance services.
3. Inventory reusable WOPT, LNO, target-info, multiversioning, feedback, and
   VHO controls.
4. Record which proposed IR fields already have authoritative representations.
5. Record gaps without adding duplicate records.
6. Capture `-O0`, `-O2`, and `-O3` baseline behavior for one fixed-shape
   `common.matmul` PU.

Acceptance:

- no compiler behavior change;
- checked-in inventory and ownership matrix;
- retained `.B`, `.T`, source, options, and phase traces.

PR boundary: documentation and baseline tests only.

### AIO-1: TensorEvolutionGraph Core

Status: completed on 2026-09-24. The runtime-only, per-PU graph contract and
certification are recorded in
`AI-COMPILER-OPTIMIZATION-AIO1-TENSOR-EVOLUTION.md`.

Actions:

1. Define stable in-memory node and edge IDs.
2. Create one semantic root for each live tensor value in a PU.
3. Add immutable descriptor references and transformation-kind enums.
4. Add deterministic insertion, lookup, enumeration, verification, and logical
   printing.
5. Seed `common.matmul` input/result roots from existing TensorDescriptorIR.
6. Prove repeated construction is deterministic and does not duplicate roots.

Acceptance:

- check-only; no WHIRL mutation;
- one-PU ownership and reset tests;
- malformed graph tests;
- no new `be.so` dependency;
- before/after WHIRL is byte-for-byte unchanged.

PR boundary: common graph service plus focused tests.

### AIO-2: Candidate, Plan, Legality, And Cost Core

Status: completed on 2026-09-24. The runtime-only candidate, legality, cost,
plan, budget, fallback, selection, and certification contract is recorded in
`AI-COMPILER-OPTIMIZATION-AIO2-PLAN-COST.md`.

Actions:

1. Define immutable candidate and plan IDs.
2. Define legality states, rejection reasons, cost terms, confidence, evidence
   source, and fallback relationships.
3. Add deterministic candidate ordering and hard search budgets.
4. Add a baseline matmul plan and one analysis-only alternative.
5. Reject plan selection when cost or legality evidence is incomplete.

Acceptance:

- deterministic plan dump across repeated runs;
- unknown-cost and budget-exhaustion negatives;
- no executable WHIRL change.

PR boundary: candidate/plan/cost substrate.

### AIO-3: AI-P0 Semantic Tensor Analysis

Status: completed on 2026-09-24. The runtime-only per-PU semantic fact,
consumer-role, completeness, ownership, reuse, domain-preservation, and
certification contract is recorded in
`AI-COMPILER-OPTIMIZATION-AIO3-SEMANTIC-TENSOR.md`.

Actions:

1. Classify tensor roles using logical operator contracts and structured
   TensorDescriptorIR traits.
2. Attach producer, consumer, dynamic-dimension, dtype, ownership, and reuse
   role facts to evolution roots.
3. Add common facts without erasing CNN, Transformer, FHE, or other domain
   semantics.
4. Diagnose missing mandatory semantic facts; do not infer from symbol names.

Acceptance:

- matmul, ResNet, and Llama check-only traces;
- domain-visible operator identities remain unchanged;
- source metadata does not affect tensor equivalence.

PR boundary: `AI-P0` analysis and tests.

### AIO-4: AI-P1 Lifetime, Reuse, And Locality

Status: completed on 2026-09-24. The runtime-only per-PU CFG snapshot,
lifetime, ordered-use, size, reuse-distance, working-set, access-pattern,
residency-seed, critical-path, cost-seed, WOPT-adapter, and certification
contract is recorded in
`AI-COMPILER-OPTIMIZATION-AIO4-LIFETIME-LOCALITY.md`.

Actions:

1. Compute producer, ordered consumers, last use, object size, critical-path
   position, and reuse distance inside one PU.
2. Represent unknown and symbolic sizes explicitly.
3. Reuse CFG dominance/postdominance and loop information.
4. Seed access-pattern, residency-benefit, and cost records.

Acceptance:

- branch, loop, REGION, and unknown-shape tests;
- no cross-PU assumptions without `-ipa`;
- conservative results for effects and unresolved aliases.

PR boundary: PU-local lifetime and locality analysis.

### AIO-5: AI-P2 Fusion Candidates

Status: completed on 2026-09-24. The runtime-only per-PU fusion-site,
member/boundary, legality, resource, independent site-plan, control, and
certification contract is recorded in
`AI-COMPILER-OPTIMIZATION-AIO5-FUSION-CANDIDATES.md`. The complete phase
rationale and performance contract is retrofitted in Section 3.3 of the
architecture design.

PR scope characterization: the AIO-5 implementation is intentionally the
basic skeleton of the optimization process, even though the supporting code
and tests are substantial. It proves analysis consumption, candidate
construction, legality, cost, fallback, plan selection, controls,
determinism, and non-mutation. Its two explicit patterns are a vertical slice,
not the intended long-term method for enumerating every fusible operator
sequence.

Actions:

1. Generate candidates without rewriting WHIRL.
2. Start with `matmul+bias+activation` and one residual pattern.
3. Record eliminated materialization, live-range growth, representation
   constraints, effect legality, and alternative boundaries.
4. Preserve `OPR_REGION`, source provenance, and domain gatekeeper evidence.

Future scalable-fusion actions:

1. Define fusibility properties keyed by exact opcode/version for iteration-space
   class, operand indexing, broadcast and reduction behavior, descriptor/layout
   requirements, effects, ownership, multi-use handling, recomputation,
   numerical constraints, and REGION boundaries.
2. Add generic producer-consumer edge discovery over the logical DSL graph.
3. Grow deterministic fusion clusters under explicit candidate/plan budgets,
   with conservative handling of fan-out, diamonds, multiple results, and
   external uses.
4. Use explicit patterns only for semantic compounds, stronger legality, or
   provider/library alternatives; route their candidates through the same
   AIO-2 plan and cost services.
5. Consume AIO-6 logical-layout compatibility during cluster refinement and
   defer target-resource and physical-kernel fusion decisions to their owning
   later phases.
6. Add comparative tests showing that generic discovery finds ordinary
   elementwise and contraction-epilogue chains without a sequence-specific
   matcher, while semantic patterns remain domain-visible.

Initial scalable-fusion slice completed on 2026-09-24:

- opcode/version iteration-space/indexing properties and semantic-only flags;
- deterministic, bounded producer-consumer cluster growth;
- conservative stops for fan-out/diamonds, unsupported operators, REGION and
  effect boundaries, and unsupported result structure;
- AIO-6 layout compatibility consumption without forcing a representation;
- the same AIO-2 candidate, plan, cost, fallback, and selection services for
  semantic and generic candidates; and
- comparative, deterministic, PU-scope, negative, and byte-identical binary
  evidence.

Acceptance:

- legal, effectful, descriptor-mismatch, and resource-unknown cases;
- candidate generation and plan selection independently controlled, with
  transformation application explicitly rejected in this milestone;
- selected fusion has a complete plan-level cost record.

PR boundary: candidate-generation skeleton first; generic cluster expansion
and executable mutation land in later focused PRs.

### AIO-6: AI-P3 Logical Layout Alternatives

Status: implemented as a check-only, per-PU vertical slice. Runtime-only
`CommonLayoutIR` descriptors are immutable and uniqued; provisional evolution
nodes retain the canonical semantic `TY_IDX` and carry a representation ID.
No candidate tensor type or executable WHIRL mutation occurs in this stage.

Actions:

1. Define common logical layout descriptors and explicit layout-cast evolution
   edges.
2. Generate row-major, transposed, blocked, packed-head, or domain-provided
   alternatives without selecting local memory storage.
3. Model conversion cost and layout compatibility.
4. Keep physical target layout out of frontend attributes.
5. Materialize a refined canonical `TY_IDX` only when a later selected
   transformation is applied; use `TY_Intern_Tensor_Type()` to deduplicate it
   and never mutate the source tensor type.

Acceptance:

- immutable/uniqued descriptors;
- round-trip logical printing if persistence is introduced;
- no in-place tensor type mutation.

PR boundary: layout representation and check-only alternatives.

Implemented vertical slice:

- permuted and divisible blocked alternatives for intermediate tensors;
- exact same-block/pure/layout-consumer compatibility proof;
- conservative REGION/effect/unknown-shape behavior;
- exact read-plus-write conversion volume, an incomplete latency term until a
  target bandwidth model exists, and explicit baseline fallback through AIO-2;
- byte-identical before/after/repeat `.B` and `ir_b2a -st -src` evidence.

### AIO-7: AI-P4 And AI-P5 Placement, Sharding, And Communication

Actions:

1. Define placement, ownership, tile-range alias, and communication-epoch
   contracts.
2. Generate replication and sharding alternatives.
3. Derive communication intent from selected ownership, never as an unrelated
   frontend annotation.
4. Keep collectives logical until implementation selection.
5. Add IPA summaries only after the per-PU contracts are stable.

Acceptance:

- disjoint, replicated, reduced, migrated, and unknown ownership cases;
- communication derivation is deterministic;
- ordinary compilation remains PU-scoped;
- IPA tests are separate and explicitly invoke `-ipa`.

PR boundary: common ownership first, communication derivation second, IPA
summary third.

Implemented first vertical slice:

- runtime-only immutable replication, equal-axis sharding,
  partial-reduction, and migration alternatives;
- explicit per-device ranges, distributed alias/disjointness, and one
  visibility epoch per candidate site;
- deterministic logical AllGather, Scatter, AllReduce, and peer-copy intent
  derived from ownership rather than supplied by the frontend;
- TensorEvolutionGraph `place`/`shard` overlays and AIO-2 cost, fallback, and
  selection integration;
- pure/same-block/unique-ownership/contraction/divisibility legality with
  conservative effect, REGION, symbolic-shape, and incomplete-analysis states;
- independent generation, communication-derivation, selection, and prohibited
  application controls;
- PU-local scope and byte-identical before/after/repeat binary evidence.

Deferred beyond this slice:

- executable collective insertion and implementation/provider selection;
- target topology, bandwidth, overlap, and capacity-aware cost refinement;
- mapped-image publication;
- explicit `-ipa` summaries and cross-PU placement planning.

### AIO-8: AI-P6 Residency And Memory Hierarchy

Status: completed as a check-only, runtime-only, per-PU vertical slice on
2026-09-25. `MemoryHierarchyDescriptorIR` provides typed CPU-baseline,
Hopper, and Blackwell adapters; `CommonMemoryResidencyIR` creates capacity and
lifetime checked alternatives, TensorEvolutionGraph `local_physical` overlays,
and AIO-2 plans without rewriting executable or binary WHIRL.

Actions:

1. Define target-independent memory tiers, capacity, lifetime, promotion,
   demotion, spill, and eviction concepts.
2. Import target capabilities through target-info adapters.
3. Build local HBM/L2/shared/register and host/pinned alternatives.
4. Reject capacity-violating or lifetime-incompatible plans.

Acceptance:

- CPU baseline plus distinct Hopper and Blackwell profiles;
- no free-form target capability parsing in hot queries;
- exact resource reasons in rejected-plan traces.

PR boundary: common memory hierarchy, then target adapters.

Implemented first vertical slice:

- closed target-profile, memory-tier, and scope enums with typed hot queries;
- CPU baseline plus distinct Hopper and Blackwell HBM/L2/shared/register
  capabilities;
- system, pinned-host, HBM, L2, shared, and register alternatives where the
  selected profile supports them;
- allocation-rounded capacity checks and conservative lifetime/ownership
  legality;
- explicit promotion, demotion, spill, and eviction policies;
- TensorEvolutionGraph `local_physical` nodes/`local_layout` edges and AIO-2
  cost, fallback, and deterministic selection;
- exact resource/effect/ownership/lifetime/incomplete-analysis reasons;
- PU-local scope and byte-identical before/after/repeat binary evidence.

Deferred beyond this slice:

- driver/runtime capability import and live device discovery;
- simultaneous live-set capacity accounting and cache-contention modeling;
- occupancy-aware register/shared budgets and spill costs;
- executable allocation or transfer insertion;
- mapped-image publication and explicit IPA residency summaries.

### AIO-9: AI-P7 Hierarchical Tile Plans

Status: completed as a check-only, runtime-only, per-PU vertical slice on
2026-09-25. `CommonTilePlanIR` records the `P7.0` through `P7.11` hierarchy,
bounded Hopper/Blackwell families, typed resource evidence, AIO-2
cost/selection/fallback, and provisional TensorEvolutionGraph tile overlays
without rewriting executable or binary WHIRL.

Actions:

1. Implement `P7.0` through `P7.11` as candidate refinements, not one opaque
   tiling transform.
2. Reuse LNO dependence, locality, and blocking analysis where applicable.
3. Represent output, reduction, CTA, shared-memory, warp, thread, register, and
   instruction tile levels.
4. Model coalescing, vectorization, arithmetic intensity, occupancy, register
   pressure, shared-memory footprint, barriers, edge policy, and tuning knobs.
5. Generate deterministic rule-based and bounded search-based families.

Acceptance:

- the naive GEMM fixture produces reviewable `G0` through applicable `G*`
  stage evidence;
- Hopper and Blackwell generate materially different legal candidates;
- every selected candidate has cost and legality evidence;
- numerical results match the `-O0` reference under the active FP contract.

PR boundary: one tile level or tightly related group per PR.

Implemented first vertical slice:

- one unchanged baseline and bounded `cuda_64`, `cuda_128`,
  `cuda_128_coalesced`, and `blackwell_wide` candidate families;
- problem, CTA, warp, thread, register, vector, and instruction tile evidence;
- explicit G0-G11 stage records aligned with P7.0-P7.11;
- global-memory traffic, operation count, shared/register/thread/warp/barrier,
  buffering, edge-policy, and TMA-candidate evidence;
- typed Hopper/Blackwell resource queries through AIO-8;
- AIO-2 candidates, low-confidence relative costs, legality, deterministic
  selection, and baseline fallback;
- provisional runtime-only tile nodes/edges in TensorEvolutionGraph;
- active-PU scope, effect/ownership/resource rejection, numerical GEMM oracle,
  and byte-identical before/after/repeat binary evidence.

Deferred beyond this slice:

- LNO-backed executable loop blocking and dependence legality;
- complete coalescing, occupancy, bank-conflict, wave, and arithmetic-intensity
  models;
- separate A/B shared layouts, tensor-core fragments, and low-precision scale
  tiles;
- AIO-10 fetch/prefetch/TMA/cp.async pipeline realization;
- measured/autotuned cost evidence, runtime variants, and mapped publication;
- explicit IPA summaries and cross-PU tile planning.

Delayed SMEM cache-blocking follow-up (partially implemented): the synchronous
F32 path now retains compact A/B and padded-transposed A/compact B candidates
for `BK=32`, with fixed linear GMEM copy maps. `CommonTilePlanIR` carries the
A layout, stride, and low-confidence bank-conflict work; the selected layout
changes device-WHIRL A allocation, fill, and compute indices. The legacy CUDA
sidecar mirrors that layout, and v7 `COST_MODEL 3` plus `TILE_LAYOUT` rows make
the choice reviewable. A TMA request limits selection to the supported compact
  layout. This does not model B layout alternatives or actual hardware bank
  latency.

The first contiguous-F32 GMEM planning slice is executable for the
synchronous tile. `COST_MODEL 4` counts distinct 32-byte sector requests per
source-level warp instruction for A/B loads and C stores, including edge
predicates and all 4-byte-aligned base residues; `TILE_GMEM` records aligned
and independent worst-case totals. The cost gate also charges low-confidence
shared-A load issue work. A bounded `cuda_128_coalesced` alternative changes
the thread tile from 8x8 to 16x2 while preserving the same 128x128x32 CTA
tile and linear A/B copy map. The selected thread map lowers through the same
device-WHIRL path. On 128x128x32, plan 4 selects the coalesced map; on
128x128x128, plan 5 retains padded 8x8 because of the extra A-load issues.
Both pass host CTA parity. The compact A WHIRL allocation was corrected to
`BM*BK` elements when the new selection exposed its previous under-allocation.
`m2-whirl-kernel/run-028/` retains both `.cu` outputs, raw traces, reports,
device images, parity, and checksums; `run-024/` retains irregular-edge and
I4 rejection evidence. This closes **compiler-side GMEM access-map planning
for contiguous F32 synchronous GEMM**, not PTX transaction verification,
strided/repacked GMEM layouts, cache modeling, or measured profitability.

Compiler/runtime boundary: **M2-B1 target-buffer binding**. The selected
GMEM tile is not itself an allocation. For the first synchronous F32
standalone path, the generated-provider call already emitted in the host
WHIRL PU is the plan-bound invocation point. Use a target-neutral
`TargetBufferService` with validated import, allocate, transfer, and release
operations; the fixed-shape NVIDIA review adapter supplies CUDA callbacks.
Derive A/B/C sizes from the checked selected plan and invocation dimensions.
Host-resident inputs require one allocation and transfer per invocation;
borrowed device-resident inputs must not be recopied or freed. C may be
borrowed on device or runtime-allocated and copied back only for a host
result. Guard partial allocation, transfer failure, completion, and cleanup.
Retain host-mock operation traces and the original host/device WHIRL evidence.
The full standalone host-dispatch PU generator and service adapter remain
subsequent milestones; do not label the review adapter production runtime.

The first review-adapter slice is implemented: a C ABI and target-neutral
service core bind host or borrowed-device buffers, while the NVIDIA adapter
implements its callbacks with CUDA allocation, copy, pointer validation,
and release APIs. The host-mock receipt records `AHAHADRRR` for host A/B/C
(allocate/copy each input, allocate C, copy C home, release in reverse),
`III` for three borrowed device buffers (import only), and `AHR` for a
failed first transfer with cleanup (`AR` also covers a provider that fails
after returning an allocation; `ARR` shows a failed release can be retried).
The applied selected-plan package now
includes and hashes the service source and ABI. This verifies runtime
orchestration and packaging, not native CUDA compilation or the future
generated standalone host PU.
The verified compiler receipt is `m2-buffer-binding/compiler-run-001/`;
`run-005/` retains Linux host-mock operation evidence, and `package-007/`
retains the selected-plan native-review package with the buffer service.
The V1 review adapter's public call still accepts host pointers; borrowed
device buffers are proven at the service-core boundary, not yet through
that adapter's invocation ABI.
Applied synchronous compiler review artifacts also preserve the host CUDA
adapter as `source/matmul.host.cu`, its generic buffer service dependencies,
and a plan/source/trace hash join in `plans/host-buffer-review.json`. The
matching review log describes allocation and transfer source actions; it
does not claim those actions were executed on a GPU.
`m2-buffer-binding/compiler-run-002/` retains this combined host/device source
review with verified checksums.

M2-B1 follow-on gates:

1. [x] Preserve plan identity in the selected host-WHIRL provider call and
   selected device PU; retain `.t`, `.B`, `.T`, and `.cu` evidence.
2. [x] Exercise host staging, borrowed-device import, and partial-failure
   cleanup with a target-neutral mock provider.
3. [x] Package the generic service with the NVIDIA review adapter without
   adding CUDA dependencies to `be.so`.
4. [ ] Generate the standalone host dispatch PU and its buffer-requirement
   metadata from the selected execution plan, rather than relying on the
   fixed-shape review adapter for invocation policy.
5. [ ] Compile and run the NVIDIA provider with native CUDA; verify actual
   allocation/transfer behavior, completion, numerical result, and fallback.

The remaining joint-plan design retains
matching direct/cache-served, one-slot synchronous, and target-legal
multi-slot async A/B plans through AIO-10. Generate separate A/B copy and
consumer maps, padded SMEM ledgers, bank effects, and dynamic K-tile barrier
counts. `-Wb,-DSL:gemm_plan_search=baseline|joint` is now registered for
the bounded existing synchronous/TMA subset with whole-plan costing,
selected-WHIRL lowering and `.t`/derived reports. Default remains `baseline`.
Joint requires `-O3` and device-WHIRL output; direct/cache-served kernels and
`cp.async` remain follow-on work. See
`AI-COMPILER-OPTIMIZATION-JOINT-GEMM-PLAN-SEARCH.md` for the exact contract.
Use the white-paper candidate
`AI-COMPILER-WHITE-PAPER-CANDIDATE-DELAYED-GEMM-PLAN-SELECTION.md` for the
equal-budget evaluation and prior-art review, not as evidence of a speedup.

### AIO-10: AI-P8 Fetch, Prefetch, And Async Pipeline

Status: implemented as a check-only, runtime-only, per-PU vertical slice on
2026-09-25. `CommonFetchPlanIR` and `CommonPipelineIR` consume the selected
AIO-9 tile and record demand, vector, async-copy, and multidimensional-async
alternatives without rewriting executable or binary WHIRL.

Actions:

1. Consume P7 prefetch hints rather than rediscovering tiles.
2. Build demand-load, vector-load, async-copy, and TMA-like alternatives.
3. Model stage count, buffering, issue point, arrival barrier, wait point,
   boundary behavior, fallback, and unhidden latency.
4. Require alias, ownership, and communication-epoch safety.

Acceptance:

- single, double, and deeper buffering feasibility tests;
- unsafe early-fetch rejection;
- target capability fallback;
- traces expose raw and hidden movement cost.

PR boundary: generic fetch/pipeline IR before target-specific movement engines.

Implemented first vertical slice:

- exact selected-tile consumption with two typed operand fetch records;
- one-, two-, and three-stage buffering alternatives;
- issue, arrival-barrier, wait, edge-policy, and fallback evidence;
- typed CPU, Hopper, and Blackwell movement capability profiles;
- raw, hidden, and unhidden low-confidence relative movement cost;
- AIO-2 candidate, plan, deterministic selection, and fallback integration;
- provisional staged-buffer TensorEvolutionGraph overlays;
- PU-local lifetime, unique-ownership, effect, communication, target,
  buffering, and unsafe-distance checks;
- byte-identical before/after/repeat binary and `ir_b2a -st -src` evidence.

Deferred beyond this slice:

- executable OPR_PREFETCH, async-copy, TMA, barrier, and wait emission;
- LNO-backed issue scheduling and dependence proof;
- target instruction, address-space, dtype, swizzle, bank, occupancy, and
  measured-latency modeling;
- host/device, remote, KV-cache, and communication pipelines;
- AIO-11 complete physical-plan selection and atomic application;
- explicit IPA summaries and mapped publication.

### AIO-11: AI-P9 Physical Plan And Implementation Selection

Status: implemented first as a selector-only, runtime-only, per-PU vertical
slice on 2026-09-25. On 2026-09-26, the first reviewed application family
connected selected `common.matmul.v1` cuBLASLt plans to normal VHO DSL
lowering. `CommonPhysicalPlanIR` remains in-memory analysis state; the source
binary WHIRL remains unchanged until that lowering boundary.

Actions:

1. Compare complete legal plans, not isolated transformations.
2. Select generated loops/kernels, runtime baseline, cuBLAS/cuDNN, Triton,
   existing PTX, or another provider only through reviewed capability records.
3. Preserve a deterministic fallback.
4. Apply the selected plan atomically and verify the resulting WHIRL before
   DSL lowering.

Acceptance:

- provider mismatch and unavailable-provider negatives;
- no early runtime-call placeholders in source `.B` files;
- selected-plan identity and fallback visible in retained traces;
- `-O0` remains executable without optional search.

PR boundary: selector first, then one provider/lowering family at a time.

Implemented first vertical slice:

- exact consumption of selected AIO-9 tile and AIO-10 fetch/pipeline plans;
- reviewed, versioned capability records for direct Open64, generated Open64,
  cuBLASLt, cuDNN, Triton, and existing PTX alternatives;
- complete AIO-2 candidate, cost, legality, fallback, and deterministic
  selection evidence for every physical implementation;
- explicit provider mismatch and provider-unavailable rejection;
- mandatory direct baseline and deterministic fallback;
- `-O0` direct-baseline-only behavior;
- PU-local lifetime, immutable tensor/operator identity, and byte-identical
  before/after/repeat binary and `ir_b2a -st -src` evidence;
- independent generation, selection, and fail-closed application controls.

Implemented first application family:

- complete plan/capability/owner/opcode/fallback preflight before WN mutation;
- copied-tree application with PU adoption only after canonical verification;
- append-only `__open64_dsl_matmul_physical_v1` runtime-provider ABI;
- fixed 48-byte read-only physical-plan descriptor with deterministic identity;
- selected cuBLASLt dispatch with runtime-owned CUDA resources and direct
  fallback policy;
- unavailable-provider lowering through the unchanged direct matmul ABI;
- unsupported generated-kernel rejection before tree mutation;
- post-lowering provider-site accounting and canonical-WHIRL verification;
- deterministic provider and fallback `.B/.T` output plus retained source-to-
  G14 diff;
- no cuBLASLt, CUDA, JsonCpp, or frontend-builder linkage added to `be.so`.

Deferred beyond this slice:

- executable generated-loop/kernel construction and atomic WN application;
- executable CUDA runtime adapter and measured cuBLASLt execution;
- cuDNN, Triton, existing-PTX, and generated-kernel lowering families;
- concrete runtime handle, stream, workspace, and error/fallback execution;
- exact physical layout, alignment, address-space, target-instruction, and
  measured-performance validation;
- AIO-12 runtime variants, mapped publication, and explicit IPA summaries.

### AIO-12: AI-P10 Runtime Variants

Status: the first generic runtime-only slice is implemented for the reviewed
rank-2 F4 `common.matmul.v1` physical site. It creates one unconditional direct
variant and one certified cuBLASLt variant guarded by `kid0`/`kid1` runtime
buffer alignment of at least 16 bytes. The two guard checks contribute an
explicit cost of 4 to AIO-2's `runtime_selection` term. Guard-true selects the
fast implementation; guard-false selects the direct fallback. The analysis is
PU-local and does not change executable or binary WHIRL. Common/com owns only
the RuntimeVariantIR records, constructor, structural verifier, accessors, and
generic printer. `be/vho/dsl_runtime_variant_opt.{h,cxx}` owns physical-plan
fact capture, target checks, candidate/cost construction, selection, semantic
verification, and runtime guard evaluation.

Actions:

1. Define certified variants, guards, fallback chains, and guard cost.
2. Reuse Open64 guarded loop-multiversioning principles.
3. Start with shape and alignment guards; add runtime workload-state guards
   only when their producer and ABI are reviewed.
4. Prohibit an unguarded assumption from leaking into a fallback plan.

Acceptance:

- fast and fallback variants both pass independent correctness tests;
- guard false always reaches the conservative variant;
- guard overhead appears in plan cost;
- persisted variants, if introduced, reopen through `ir_b2a -st -src`.

PR boundary: generic guard/variant contract before AI serving-state extensions.

### AIO-13: AI-P11 Telemetry And Feedback

Status: the first PU-local, runtime-only G16 slice is implemented for the
certified AIO-12 rank-2 F4 `common.matmul.v1` variant family. Common owns flat
immutable TelemetryProfileIR records and structural services. VHO owns the
freshness join, interpretation, measured-cost construction, and future-plan
recommendation. The slice reuses Open64's `PROFILE_PHASE_BEFORE_VHO` identity
without changing the existing `.fb` format. It is check-only and leaves source
legality, source plan selection, executable WHIRL, and binary WHIRL unchanged.

Actions:

1. Define measured latency, occupancy, memory traffic, communication, overlap,
   cache behavior, launch overhead, guard hit rate, and selected-variant facts.
2. Reuse Open64 instrumentation and feedback transport where compatible.
3. Keep measured evidence separate from architectural legality.
4. Update future cost estimates without mutating the meaning of a previously
   certified plan.

Acceptance:

- schema/version and stale-profile tests;
- deterministic no-profile behavior;
- feedback can alter profitability but never legality;
- profile-guided and non-profile builds remain independently reproducible.

PR boundary: instrumentation, profile transport, then cost-model consumption.

Implemented first-slice boundary:

- complete latency, occupancy, traffic, communication, overlap, cache, launch,
  guard-hit, and selected-variant records;
- schema, generation, target, owner, plan, and exact variant-identity checks;
- deterministic no-profile behavior;
- separate telemetry-backed OptimizationPlanIR cost view using the standard
  VHO selector;
- feedback may change future profitability but cannot change legality;
- repeated G16 traces and byte-identical `.B`/`ir_b2a -st -src` evidence.

Deferred transport work remains a separate versioned milestone because the
existing Open64 `.fb` record layout has no accelerator telemetry family.

## First Vertical Slice

The first end-to-end slice stops after `AIO-2` and proves the architecture
without transforming code:

```text
fixed-shape common.matmul in one PU
  -> verified TensorDescriptorIR seed facts
  -> three TensorEvolutionGraph roots: kid0, kid1, result
  -> baseline candidate
  -> one provisional tiled alternative
  -> legality record
  -> cost record with explicitly unknown target terms
  -> baseline selected because the alternative is incomplete
  -> unchanged WHIRL
  -> deterministic candidate/plan trace
```

This slice validates identity, ownership, deterministic planning, unknown-cost
handling, and review tooling before fusion, target data, or mutation increases
the blast radius.

## Test And Certification Matrix

Every mutating milestone must include:

1. positive legality and profitability cases;
2. malformed descriptor, effect, ownership, and resource negatives;
3. option-off behavior equal to the prior baseline;
4. repeated-run determinism;
5. failure without partial in-memory or published artifact state;
6. current reader/writer and previous-reader behavior when images change;
7. `be.so`, `lw_inline`, and affected IR-tool link closure;
8. no `DSL_Builder_*` dependency in backend shared consumers;
9. no new library dependency without approval;
10. before/after `.B` and `ir_b2a -st -src` traces for IR transformations;
11. numerical comparison with the `-O0` result; and
12. performance evidence only after correctness and semantic gates pass.

Primary model ladder:

```text
common.matmul micro fixture
  -> naive GEMM fixture
  -> ResNet convolution/fusion cases
  -> Llama prefill
  -> Llama decode and KV-cache cases
  -> distributed and runtime-adaptive cases
```

## Trace, Reports, And Review Artifacts

The compiler uses the existing WOPT trace convention: after confirming the
bit is unused, reserve `AI_OPT_TRACE_FLAG = 0x00800000` under `TP_WOPT2`,
query `Get_Trace(TP_WOPT2, AI_OPT_TRACE_FLAG)`, and write compact positional
`AI_OPT` records to `TFile`. The compiler switch is
`-Wb,-ttOP2:0x00800000`; `-trOP2` separately requests IR dumps. The
development option `-Wb,-DSL:ai_opt_trace=ON` now defaults ON and activates
the same bit when `cuda_tile_output` runs; `=OFF` suppresses AI decision rows.
The matmul artifact runner therefore needs no explicit `-ttOP2` switch.
AIO-9 now emits v3 tile candidate/selection rows when the choice is made,
appending the Python source line to each candidate record and
`selection_reason=lowest_complete_relative_cost` to the selection record.
The report parser also accepts archived v1/v2 rows, reporting an unrecorded
selection reason rather than inferring one. The
CUDA-source path emits its source/WHIRL action after verified lowering. The
full phase-wide trace/report gate remains open. The raw `.t` file is retained
unchanged. The planned general `ai-opt-report` parses its
versioned `AI_OPT` records and fails visibly on an unknown schema or broken
candidate/plan lineage.

From `m1-trace-report` onward, each accepted receipt derives the following
files from the same raw trace:

```text
traces/compile.t
reports/optimization.log
reports/optimization-summary.log
reports/phases/semantic.log
reports/phases/locality.log
reports/phases/fusion.log
reports/phases/layout.log
reports/phases/placement.log
reports/phases/communication.log
reports/phases/residency.log
reports/phases/tile.log
reports/phases/fetch-pipeline.log
reports/phases/physical-plan.log
reports/phases/runtime-variant.log
reports/phases/feedback.log
```

Design Section 9.7 fixes the phase-to-file mapping and exact first-line
descriptions. Every `.log` begins `# What it summarizes: ...`, before any
metadata. `optimization.log` includes the complete content of every phase
log in P0-P11 order, including rejected and non-invoked phases;
`optimization-summary.log` provides one concise row per phase. Candidate,
cost, and rewrite evidence stays in the owning phase log instead of being
duplicated into separate cross-cutting logs.

The driver emits phase coverage even when a phase is not invoked. The
summary distinguishes `disabled_by_option`, `disabled_by_policy`,
`not_applicable`, `no_eligible_region`, `analyzed_no_rewrite`, `rewritten`,
and `failed`, with reason, region/candidate counts, selected plan, rewrite
count, and next blocker. Missing coverage is a trace error, not an inferred
status. The analyzer also rejects duplicate terminal decisions, missing
baseline or cost, unknown units, mismatched IDs, and SELECT/REWRITE or
verification inconsistency. AIO-9 currently emits low-confidence relative
scores, not cycles; keep them separate from measured runtime.

Mirror the FHE effort's durable receipt convention under an AI-specific namespace:

```text
/Users/shinmingliu/open64/artifacts/review/ai-optimization/
  matmul-f32-v1/<target-id>/<milestone>/
    sha256-<full-primary-artifact-digest>/
      receipt.json
      SHA256SUMS
      source/ binary/ traces/ plans/ reports/ measurements/ logs/
    current -> sha256-...
```

The first milestones are `m0-baseline`, `m1-trace-report`,
`m2-multilevel-tiling`, and `m3-prefetch-pipeline`. The pre-trace `m0`
receipt retains source, input `.B`, separate-process `ir_b2a -st -src` `.T`,
correctness and timing evidence, and an explicit AI-trace-unavailable status.
From `m1` onward retain raw `.t`, every derived log, plan and cost evidence,
and transformed `.B`/`.T` where applicable. Every receipt retains exact
commands, target/driver identity, correctness results, raw timing samples
when available, and hashes. Each
receipt identifies its predecessor so baseline, trace, rewrite, and pipeline
evidence remain linked. Produce in fresh staging, complete verification,
hash every file, publish to an immutable digest directory without replacing
existing content, reopen it, then update `INDEX.md`, `index.json`, and
`current`. Never delete, overwrite, or prune accepted receipts without
explicit path-specific user approval. Existing `artifacts/ai_optimization/`
output remains legacy evidence and must not be moved or cleaned by this work.

For the staged GEMM ladder, continue using the reviewed `G*` suffix contract
from `CUDA-HOPPER-BLACKWELL-MATMUL-OPTIMIZATION-PLAN.md`. General AI phase
checkpoints use descriptive `AI-P*` names and must not overwrite the source
artifact.

## Pull-Request Strategy

1. Keep architecture, representation, analysis, selection, and transformation
   changes in reviewable commits even when one coordinated PR is appropriate.
2. Land common read-only services before backend consumers.
3. Land check-only analysis before mutation.
4. Land generic common contracts before domain or target extensions.
5. Land target-independent plans before CUDA, library, or runtime bindings.
6. Do not combine a binary image revision with an unrelated optimization.
7. Cross-reference the design, this plan, focused evidence, and downstream
   dependent PRs.

## Risks And Controls

| Risk | Required control |
| --- | --- |
| Candidate explosion | Hard per-phase and per-PU budgets, deterministic pruning, explicit budget-exhausted result. |
| Cost-model error | Confidence and provenance on every term, conservative fallback, measurement lanes. |
| Premature schema freeze | In-memory/check-only stages before mapped-image publication. |
| Duplicate Open64 infrastructure | Design review naming the WOPT/LNO/VHO/target-info service reused or the demonstrated incompatibility. |
| Scope leakage | Active-PU ownership checks; IPA-only summaries for cross-PU work. |
| Lost domain semantics | Domain gatekeeper runs before promotion or implementation selection. |
| Unsafe runtime adaptation | Only certified variants; explicit guards and fallback chains. |
| Nonreproducible autotuning | Pinned target, inputs, search space, seed, measurements, and tuning database hash. |
| Backend dependency growth | Rebuild and symbol-audit `be.so`, `lw_inline`, and standalone consumers. |
| Unreviewable transformation | Mandatory before/after `.B` and `.T` evidence with source cross-reference. |

## Active Queue

1. [x] Execute `AIO-0`: inventory existing representations and services.
2. [x] Publish the local `common.matmul` baseline artifact family for review.
3. [x] Review and implement the exact TensorEvolutionGraph in-memory schema
   for `AIO-1`.
4. [x] Certify the check-only `common.matmul` vertical slice with byte-identical
   before/after binary WHIRL and `ir_b2a -st -src` traces.
5. [x] Review candidate/plan/cost IDs and unknown-cost semantics for `AIO-2`.
6. [x] Execute `AIO-2`: add the first baseline and analysis-only alternative
   without changing executable WHIRL.
7. [x] Execute `AIO-3`: classify per-PU semantic tensor roles from logical DSL
   contracts and TensorDescriptorIR without erasing domain semantics.
8. [x] Execute `AIO-4`: compute conservative per-PU lifetime, reuse-distance,
   object-size, critical-path, and locality facts.
9. [x] Execute `AIO-5`: establish the check-only fusion candidate, legality,
   cost, fallback, and selection skeleton with two reviewed vertical-slice
   patterns.
10. [x] Execute `AIO-6`: introduce immutable logical-layout alternatives and
    layout-compatibility evidence.
11. [x] Generalize AIO-5 with opcode/version fusibility properties, generic
    producer-consumer edge discovery, and deterministic cluster growth.
12. [x] Execute the first `AIO-7` vertical slice: define common distributed
    ownership alternatives and derive logical communication intent without
    changing executable or binary WHIRL.
13. [x] Execute the first `AIO-8` vertical slice: define typed CPU/Hopper/
    Blackwell memory hierarchies and capacity/lifetime checked residency
    alternatives without allocating storage or changing binary WHIRL.
14. [x] Execute the first `AIO-9` vertical slice: construct explicit G0-G11
    hierarchical tile-plan candidates with distinct Hopper/Blackwell families,
    AIO-2 cost/selection evidence, and no executable or binary WHIRL rewrite.
15. [x] Execute the first `AIO-10` vertical slice: construct demand, vector,
    asynchronous-copy, and multidimensional-async movement/pipeline plans from
    the selected tile without executable or binary WHIRL rewrite.
16. [x] Execute the selector-first `AIO-11` vertical slice: compare complete
    direct, generated, and reviewed-provider physical plans with deterministic
    fallback and no executable or binary WHIRL rewrite.
17. [x] Implement one reviewed AIO-11 provider or generated-kernel lowering
    family with atomic WHIRL application and retained before/after evidence.
    The first family lowers selected rank-2 F4 `common.matmul.v1` to the
    generic cuBLASLt provider ABI, preserves direct fallback, and retains G14
    provider/fallback/rejection evidence without linking CUDA into `be.so`.
18. [x] Execute the first AIO-12 runtime-variant slice with reviewed shape or
    alignment guards, a conservative direct fallback, explicit guard cost,
    and retained true/false-path evidence. The first slice uses two runtime
    operand-alignment guards around the selected cuBLASLt matmul plan, retains
    the direct implementation as an unconditional fallback, accounts for the
    guard cost through AIO-2, and leaves binary WHIRL byte-identical.
19. [x] Audit AIO-0 through AIO-13 against the common/phase ownership rule.
    AIO-0 conforms, AIO-12 conforms after its common/VHO split, AIO-13
    conforms through its common TelemetryProfileIR and PU-local VHO consumer,
    and AIO-1 through AIO-11 require staged ownership cleanup as recorded in
    `AI-COMPILER-OPTIMIZATION-PHASE-OWNERSHIP-AUDIT.md`.
20. [x] Ownership M1: split AIO-11 physical implementation planning. Keep
    provider capability and physical-plan IR in common; move candidate
    discovery, capability/legality checks, costing, and selection into VHO.
21. [x] Ownership M2: move AIO-9 and AIO-10 tile-family and fetch/pipeline
    decisions into VHO while preserving target-description and plan IR in
    common and reserving canonical-loop realization for LNO. Common now owns
    policy-free bulk-created tile/fetch/pipeline records and structural
    services; VHO owns active-PU capture, legality, costs, selection, and
    semantic verification. AIO-10 and AIO-11 consume the neutral IR handles.
22. [x] Ownership M3: move AIO-5 through AIO-8 candidate discovery, legality,
    cost, and selection into VHO while preserving record schemas and traces.
    Common now owns policy-free `FusionPlanIR`, `LogicalLayoutIR`,
    `DistributedPlanIR`, and `ResidencyPlanIR` containers plus construction,
    structural verification, access, and generic printing. VHO owns active-PU
    fact capture, candidate formation, semantic/target/resource legality,
    costs, selection, and semantic verification. AIO-9 through AIO-12 consume
    the neutral common IR handles, preserving the phase ownership boundary.
23. [x] Ownership M4: move AIO-1, AIO-3, and AIO-4 PU fact capture into VHO;
    keep graph/fact/snapshot/locality records and structural services common.
    VHO now owns active-PU semantic-root scanning, semantic tensor fact/use
    derivation, and tensor lifetime/locality derivation. Common retains graph,
    fact, control-snapshot, and locality records with construction,
    verification, access, and printing. WOPT continues to own CFG-derived
    control-snapshot capture through its existing adapter.
24. [x] Ownership M5: relocate AIO-2 selection policy to VHO after all
    production callers have moved. Common retains candidate, cost, plan,
    membership, and recorded-selection IR with policy-free construction,
    structural verification, access, and printing. VHO owns legal-plan cost
    comparison, target filtering, deterministic tie-breaking, and selection.
    Linked tests use the VHO selector and certify unchanged selected records,
    runtime traces, binary WHIRL, mapped-image behavior, runtime ABI, and
    backend shared-library dependency closure.
25. [x] Execute the first AIO-13 telemetry-feedback slice. Define complete
    immutable accelerator telemetry records in common, perform exact PU/target/
    generation/plan/variant freshness joins in VHO, construct a separate
    measured OptimizationPlanIR cost view, and recommend a future variant
    without changing legality, the current selection, executable WHIRL, or
    binary WHIRL. G16 certification covers deterministic profile/no-profile
    behavior, malformed and stale evidence, repeated traces, byte-identical
    `.B` and `ir_b2a -st -src` output, and backend link closure. Runtime
    instrumentation and reviewed durable profile transport remain a later
    versioned milestone.

## Current Matmul Execution Queue

These gates are specific to the first standalone rank-2 F32 matmul. Fusion,
distributed placement, and runtime variants are out of scope; their
phase-status rows still appear in the trace-derived summary.

The immediate development gate is **compiler-side CUDA algorithm review**,
separate from native M0/M2/M3 acceptance. For each candidate implementation,
publish the selected device `.B`, `ir_b2a` view, `whirl2c -cuda` `.cu`, raw
`.t`, `tile.log`, `optimization-summary.log`, host-CTA parity, and checksums.
The WHIRL-derived `.cu` is the manual-review target; the legacy `.cu` is a
comparison only. Review A/B addresses and layout, cooperative copy map,
SMEM allocation, edge zero-fill, uniform barriers, K-loop and accumulator,
and C stores against the selected plan before moving to GMEM alternatives.
This gate needs no GPU. Native CUDA compilation, PTX/resource inspection,
GPU correctness, and calibrated speedup remain separate later gates.

1. [ ] Certify the direct fixed-shape baseline and publish `m0-baseline`
   with source, `.B`/`.T`, correctness, measured runtime, commands, target
   identity, and checksums. The compiled-PU `emulated-smoke-001` passes
   correctness and hash checks, and `native-ready-001` preserves that exact
   executable and WHIRL for native rerun. Neither has native target timing yet.
2. [ ] Implement the WOPT-convention AI trace bit, explicit phase coverage,
   and `ai-opt-report`. Publish `m1-trace-report` with the raw `.t`, complete
   and summary logs, all P0-P11 phase logs, a selected candidate, a skipped
   candidate, and malformed/incomplete-trace negative tests. The first
   standalone-matmul implementation and schema-v7 digest-named checkpoint now
   satisfy the trace/report checks, including P0 semantic and P1 locality
   facts. The 2026-10-21 checksum audit and byte-identical replay of both
   option-on and option-off reports pass; acceptance remains open until a native
   `m0-baseline` receipt can be linked as predecessor.
3. [ ] Reuse AIO-9 G0-G11 plans. Cost the unchanged baseline and at least
   two M/N/K tile families with explicit units, target resources, confidence,
   and rejection reasons. Keep stable plan IDs through selection and rewrite.
   The current trace costs baseline, `cuda_64`, and `cuda_128`, selects plan 3,
   and checks its emitted CUDA geometry against the trace. The added
   `TILE_GRID` rows expose four CTAs for `cuda_64` versus one for selected
   `cuda_128` on the 128x128 fixture; the cost gate does not yet price grid
   underfill. Native paired timings must calibrate this before claiming a
   throughput-optimal choice. Stable identity reaches the opt-in generated
   provider WHIRL rewrite and compiled-PU mock launch; native GPU execution
   remains unverified.
4. [ ] Implement one generated matmul tile path, atomically apply the
   cost-selected plan, verify before/after IR, compare numerically with the
   direct baseline, and measure on the same target. Publish
   `m2-multilevel-tiling` only with an actual tiled rewrite; cuBLASLt
   dispatch alone does not satisfy this gate. M2a now emits a versioned
   `m2-selected-tile.json` handoff from the real compiler trace, CUDA source,
   and input/lowered WHIRL hashes (`compiler-source/run-018/`); the remote
   validation package carries it (`compiler-gpu-validation/run-006/`). The
   opt-in M2b compiler path now atomically rewrites the selected synchronous
   F32 matmul to a versioned generated-provider call at `-O3`; its plan ID,
   tile geometry, and resource contract survive in a read-only 64-byte WHIRL
   descriptor. `m2-applied/run-005/` retains the selected `.cu`, raw trace,
   option-off/on post-lowering WHIRL dumps, object, reports, and checksums;
   `m2-whirl-g14/run-007/` retains matching before/after binary WHIRL,
   independent `ir_b2a -st -src` views, their full diff, ABI size, invalid
   resource rejection, and rollback.
   The fixed CUDA kernel now has a fixed-shape review adapter that binds the
   generated symbol to the exact compiler-emitted source, checks plan identity
   and device/kernel resources, and uses the direct CPU fallback only when the
   plan permits it. Host contract tests and a compiled-PU/mock-CUDA link smoke
   pass. `m2-applied/run-007/` retains a fresh isolated-backend rewrite with
   plan ID macros and compiler-emitted `TILE_GRID` rows;
   `m2-generated-runtime/run-009/` packages its rewritten object, selected
   `.cu`, runtime adapter, raw trace, checksums, SSH transport, and a
   validation-only untiled CUDA control. The native runner will retain both
   full-PU elapsed time and paired CUDA-event kernel time on nonuniform inputs;
   the control is not an Open64 M0 baseline. Host-only integrity and result
   parsing tests, the fresh artifact's SHA256 audit, and its compiled-PU mock
   launch pass; no remote GPU run has occurred.
   The production tuning path requires an opt-in `openpy` driver performance
   harness (provisional `-perf-harness`, default OFF), not a benchmark added
   to every standalone executable. Its selected and independently certified
   baseline implementations must share target, workload, numerical contract,
   residency, and measurement scope. Correctness is a separate gate; the
   harness reports paired kernel-only and end-to-end timings, the baseline
   identity, selected plan, speedup, and model error only when a comparable
   GPU run exists. Without an accepted baseline or GPU, retain diagnostics
   and raw evidence but make no speedup claim. Preserve the raw `.t`, phase
   logs, device images, launch configuration, measurements, and checksums.
   The opt-in `whirl2c -cuda` option now recognizes a target-neutral
   `ST_ATTR_DEVICE_SYMBOL` contract: kernel/device function and
   global/shared/constant data are distinct, serialized symbol attributes.
   The translator still accepts legacy NVISA memory-space bits when the
   attribute is absent. Cloning, IPA merge, verification, and symbol printing
   recognize the new kind; IPA rejects conflicting merged values. This lets
   the x86-64 host-target build carry device intent without interpreting its
   TLS bitfield as NVISA memory space. The added native contract checks
   in-memory access, and the dedicated mapped-image test passes with rebuilt
   isolated producer and `ir_b2a` binaries, preserving all three attribute
   values across `.B`/`.T`. Older `ir_b2a` prints the new kind as unknown, so
   mixed-version toolchains are not supported.
   At this earlier checkpoint, no selected GEMM device PU had been
   materialized, and the existing `.cu` was legacy-template output. The
   subsequent `m2-whirl-kernel/run-008/` checkpoint below attaches these
   attributes to a selected device PU and its A/B staging symbols and checks
   `whirl2c -cuda` against the legacy source under the same selected plan.
   The backend's `-cuda` path now filters a mixed `.B` to device-attributed
   PUs, suppresses ordinary host global declarations, and fails if none were
   emitted. The mixed host/device mapped-image contract passes as
   `m2-device-symbol-contract/run-002/`. The expanded `run-010/` contract
   contains a nonempty high-level WHIRL `DO_LOOP` and shared-memory store.
   Isolated rebuilt backend and `whirl2c -cuda` binaries emit a device-only
   `.cu` with C-linkage kernel naming; the host PU is absent, and the source
   passes a host C++ syntax check
   with CUDA qualifiers stubbed; a separate host-only image is rejected.
   CUDA mode supplies primitive scalar aliases
   without Open64's host `whirl2c.h`. This fixture is not the selected GEMM
   body, and the syntax check is not NVCC validation. GPU-specific globals
   beyond parameter pointers and local
   staging will need declaration coverage before relying on this mode for them.
   This test-handle adapter is not the production runtime provider. M2c still
   needs CUDA compilation, numerical equivalence, resource inspection, and
   same-target timing. No current artifact is an M2 acceptance receipt.
   The opt-in `-Wb,-DSL:cuda_whirl_output=<new-file.B>` now writes a separate
   cost-selected device PU for the exact-divisible synchronous F32 GEMM case.
   Its canonical `DO_LOOP` nest contains A/B global-to-shared loads, CTA
   barriers, register accumulation, and output stores. A fresh isolated
   backend compile and `whirl2c -cuda` translation completed in
   `m2-whirl-kernel/run-008/`; the legacy source remains separately preserved.
   A 256-thread CPU CTA simulation of both emitted kernels gives zero error
   against reference GEMM and each other for the selected 128x128x128 tile.
   `run-009/` verifies the same device PU can be selected and translated with
   `cuda_legacy_emit=OFF`, no legacy source file, and an accurate
   `device_whirl_sidecar` trace/report. This closes synchronous
   source-behavior convergence for that fixture, not M2 acceptance.
   `m2-whirl-kernel/run-010/` adds a single compiler-artifact run with the
   selected host rewrite, trace-linked device `.B`, separate-process `.T`,
   `whirl2c -cuda` source, legacy source, zero-error host CTA parity, and a
   SHA256-bound receipt. The traced device-image path is relative to `binary/`
   and remains valid after publication. This establishes selected-plan/image/
   source provenance for the fixed synchronous fixture, not native CUDA
   code generation or GPU performance. In `run-011/`, VHO stages the
   selected tile and the driver publishes the device image after host-PU
   traversal. The `WHIRL_KERNEL` row follows `TILE_ACTION`; a two-PU
   negative fixture rejects a second selection before image creation.
   `run-012/` moves ownership of the constructed `PU_Info`, mapped-image
   writing, and publication trace to the driver. VHO still selects the tile
   and constructs the device PU under the driver's program-boundary pool.
   Applied and selection-only paths round-trip; host CTA parity remains zero.
   The image remains separate from the main PU tree. `run-013/` replaces the
   one-kernel compiler-side limit for exact-divisible synchronous F32 matmul
   PUs. VHO retains ordered selected plans; the driver publishes one device
   image with deterministic names and `DEVICE_BIND` trace rows. Host PU zero
   keeps the 64-byte v1 plan and fixed entry; later PUs carry a 72-byte v2
   plan with a device-entry ordinal and call the v2 provider ABI. A two-PU
   fixture verifies mapped-image round-trip, both `whirl2c -cuda` entries,
   host-object descriptor sizes and relocations, linked host-only mock
   execution, and per-PU plus aggregate `.t` reports. The package/runtime
   loader still needs to resolve v2 ordinals to device entries; the mock is
   not a production CUDA launch provider. `run-014/` extends the selected
   synchronous device WHIRL to non-divisible M/N/K tiles. It conditionally
   zero-fills only A/B loads whose axis can overrun, guards only potentially
   invalid C stores, and keeps both CTA barriers uniform. An I4 geometry
   gate rejects padded or flattened indices that can overflow. `EDGE_PLAN`
   records those decisions in the raw `.t`, `tile.log`, and summary. The
   130x133x135 all-tail fixture passes source-only and applied host-PU
   paths; 128x128x135 proves the K-only path omits the C guard. Both pass
   mapped-image reopen, `whirl2c -cuda`, and multi-CTA host simulation with
   zero error against reference and legacy source. A 50000x50000x128
   negative fixture is rejected without publishing an I4-unsafe device image.
   The artifact retains `.B`, `.T`, `.cu`, `.t`, phase reports, host object,
   negative compile log, receipt, and checksums.
   `run-015/` revises the low-confidence relative cost model: A/B global
   read bytes count only valid predicated elements, and the sync term counts
   two CTA barriers per grid CTA and K tile. The `COST_MODEL 2` row makes
   that interpretation explicit while old v7 traces keep their earlier
   formula. The all-tail 130x133x135 c128 candidate changes from relative
   cost 5267 (padded loads, static sync=2) to 4942 (valid loads, dynamic
   sync=40); it remains selected. The artifact retains both compilation
   modes, K-only and I4-negative fixtures, raw `.t`, phase reports, CUDA,
   WHIRL, host parity, receipt, and checksums. Valid element bytes still
   omit sector overfetch, cache/HBM behavior, and SM parallelism; the sync
   term counts issued barriers, not exposed latency. No measured speedup
   follows from the revised score. Next, resolve v2 ordinals in the
   package/runtime, model transactions and exposed latency, and attempt
   NVISA/PTX lowering. Native CUDA compilation,
   ptxas resource inspection, GPU correctness, and same-target timing remain
   open.
   The compiler-only manual-review runner now publishes
   `plans/cu-review.json` with the canonical WHIRL-derived `.cu` path and
   hash, selected plan/geometry/SMEM layout, trace and report pointers,
   and host-CTA parity. It rejects incomplete image/trace/parity provenance;
   it does not relabel the legacy template as the selected kernel. The
   checksum-verified `m2-whirl-kernel/run-018/` is a fixed-shape
   manual-review checkpoint. Its compiler-side gate is complete; native M2
   acceptance is still open. At that checkpoint, GMEM access-map and
   sector-aware planning was the next compiler design action.
   The subsequent contiguous-F32 GMEM slice is recorded above: `run-028/`
   selects and emits the 16x2 lane map at K=32, while keeping padded 8x8 at
   K=128. The raw `.t` and `tile.log` show A/B/C source-warp sector requests,
   shared-A issue work, complete relative costs, and both decisions. No GPU
   throughput or native transaction count is inferred from this choice.
5. [ ] Extend the selected tile with P7.4/P8 staging and a reviewed
   fetch/pipeline plan. Retain movement engine, stages, issue/wait, barriers,
   hidden versus unhidden movement, fallback, correctness, and measurement
   in `m3-prefetch-pipeline`. The opt-in `run-015/` source-sidecar checkpoint
   covers plan selection, two-stage TMA emission, fallback, and P8 trace/report
   evidence; it does not close this gate without native CUDA compilation,
   numerical correctness, and same-target timing. `compiler-source/run-017/`
   exposes which launch path was selected, and the byte-preserving
   `compiler-gpu-validation/run-006/` package is prepared to compare both
   paths on a native Hopper-or-later GPU with wall-clock launch-to-completion
   timing that includes host tensor-map setup. Neither package is a WHIRL
   rewrite.
6. [ ] Calibrate the cost model against the retained measurements. Report
   prediction error by compute, memory, synchronization, launch, and
   occupancy term without presenting relative scores as cycles.

## SMEM Package After PR 188

The next compiler-side package is synchronous F32 A/B staging planning, not
closure of native-GPU or asynchronous-P8 acceptance. The implementation:

1. Exposes target bank count/word width/warp width through the common hardware
   description adapter; preserves all WHIRL binary layouts.
2. Retains compact/padded A and compact/column-XOR B alternatives with the
   existing thread maps. `cuda_smem_layout_search=ON|OFF` controls B expansion
   (default ON). No transformation before legality and complete-cost selection.
3. Counts A/B fill stores and compute loads separately, preserving broadcasts;
   records per-operand bytes, read issues and incremental XOR address work.
   `COST_MODEL 5` explicitly charges all these modeled bank/read/address terms.
4. Lowers selected B addressing into device WHIRL, including zero-fill. Emits
   canonical CUDA through `whirl2c -cuda`; preserves legacy source for parity.
5. Requires the trace tool to recompute `TILE_SMEM`, reject corrupt records and
   summarize allocation, four bank terms, costs, selection and WHIRL actions
   in `tile.log` and the aggregate logs. Retain `.t` and option-OFF evidence.
6. Validates short/long K, irregular edges, model unit contracts, option gating,
   mapped-image inspection, host CTA parity, and AIO-9 compatibility. Publish
   artifacts under `m3-smem-planning`; no GPU speedup claim follows from this.

Next compiler work after this synchronous package: represent multi-stage
allocation, TMA-specific shared swizzles and issue/wait/reuse semantics in
WHIRL; couple stage depth and layout choices before selecting a P7/P8 plan.
Occupancy calibration, native CUDA/PTX inspection and GPU testing remain open.
The complete algorithm and report schema are in the synchronous-SMEM addendum
of `AI-COMPILER-HARDWARE-RESOURCE-AND-MEMORY-PLANNING-DESIGN-v0.1.md`.

Compiler-side package verified at `7efdf8da`: 52 unit tests, short/long K
and search-OFF selection, corrupt trace rejection, irregular edges/I4 rejection,
Hopper/Blackwell AIO-9 compatibility, multi-device-PU binding, and compact TMA
source-sidecar regression. Host CTA simulations report zero error against
reference and legacy kernels. The durable SHA256-verified bundle is
`/Users/shinmingliu/open64/artifacts/review/ai-optimization/m3/smem-planning/sha256-0dbd3c72e90e8036f947036821ad9bb3f5c8191189c2cc3f04b3431a738a3534/`.
It preserves canonical and parity `.cu`, input/device `.B/.T`, raw `.t`,
phase and summary logs, search-OFF comparisons, receipts and checksums.
This closes only the synchronous SMEM compiler-review slice, not `m3` native
prefetch/pipeline acceptance.

## Executable P8 Package After PR 189

Compiler-side scope: materialize the selected P8 schedule in device WHIRL,
not just in the legacy CUDA template. Synchronous selected fetch plans use
one cooperative scalar staging slot with publication and release barriers.
`cuda_tma_prefetch=ON` plus `cuda_whirl_output` now constructs the two-slot
exact compact TMA schedule. Expected transaction bytes are armed before
the two operand issues; all consumers acquire-wait before reading and release
through a uniform CTA barrier before guarded refill. Prologue bounds,
slot/parity expressions, operation order, K-loop bounds and refill conditions
are structurally checked; per-slot induction establishes generation lifetime.
The driver emits `PIPELINE_KERNEL` only after verified image construction and
publication. Calls remain conservatively effectful; common binary formats
are unchanged. The scalar source implementation of a logical vector fetch
plan is not a claim of vector PTX.

The report tool must require selected tile/fetch/binding agreement and summarize
engine, slot count, total logical storage including barriers, operation order,
proof status, kernel ABI and actual device-WHIRL action in `fetch-pipeline.log`
and the aggregate summary. Missing or contradictory proof is a hard error.
Preserve the raw `.t` as the first debugging artifact, not just its reports.

The five-argument pointer-map TMA entry is source-reviewable but deliberately
not admitted to the existing synchronous generated-host provider ABI. Native
map setup/launch integration is the next runtime boundary. Static TMA storage
is capped conservatively at 48 KiB until dynamic shared allocation is lowered;
irregular TMA, padded/XOR TMA, cp.async, cluster multicast, GPU correctness,
resource calibration and measured overlap remain open. See the executable
contract in `AI-COMPILER-OPTIMIZATION-AIO10-FETCH-PIPELINE.md`.

The `dsl_lower.cxx` architectural header and all function definitions/forward
declarations now have entry contracts, enforced by `test_source_contract.py`.
Do not confuse the active P8 worktree with the older primary checkout.

Verified compiler milestone: `5fb45858`. All 53 unit tests pass. The executable
suite retains synchronous K=135 and TMA K=16/32/48/80/144 kernels (one through
multiple slot wraps), with zero host-simulated reference error and matched
issue/completion/release censuses. It rejects corrupted order/parity/refill
source, corrupted proof traces, irregular TMA and the unsupported host ABI.
Two TMA PUs share target-operation and CUDA coordinate builtin identities.
Applied synchronous, SMEM-choice, edge, multi-PU, legacy TMA and AIO-10
Hopper/Blackwell/CPU/unsafe-distance regressions pass. Accepted artifacts are:
`/Users/shinmingliu/open64/artifacts/review/ai-optimization/m3/executable-p8/sha256-46791c6a18371b6766acf3f30d006974d1de8a9d4b18302dee8b717ecd1b903d/`.
The bundle includes exact commands, binary hashes, mapped images/dumps, `.cu`,
target-operation header, raw `.t`, reports, simulations, receipts and checksums.
This does not close native-GPU M3 acceptance or the TMA host launch adapter.

## Joint Profitability And Lowering After PR 190

- [x] Defer P7 selection and preserve generated layout/thread-map siblings
  while constructing each permitted synchronous/TMA P8 alternative.
- [x] Share executable and signed-I4 preflight between the planner/lowerer;
  reject unsupported pairs before they can win, without binary-IR changes.
- [x] Evaluate full-GEMM relative compute, exposed input/output movement,
  SMEM work, dynamic synchronization, bounded overlap, setup and provisional
  capacity pressure exactly once per pair.
- [x] Select deterministic minimum complete cost; retain and report the best
  legal synchronous compile-time fallback. Lower only the selected pair.
- [x] Register `gemm_plan_search=baseline|joint`, default baseline, with
  explicit optimization/output gates and synchronous host-provider policy.
- [x] Independently audit the pair census/costs/winner/fallback and summarize
  P9 complete candidates in `physical-plan.log` and aggregate reports.
- [ ] Native CUDA/GPU correctness, launch integration and cost calibration.
- [x] Compiler-side direct GMEM alternative within the existing proven P7
  family, with zero staging storage and distinct warp-request accounting.
- [ ] Measured cache service, `cp.async`, calibrated occupancy/grid waves,
  dynamic shared memory and runtime multiversion fallback dispatch.

The exact formulas and trace columns are in
`AI-COMPILER-OPTIMIZATION-JOINT-GEMM-PLAN-SEARCH.md`. These are explicit
low-confidence relative scores, not measured latency or speedup.

Compiler checkpoint `0084f7fe` passes 59 unit tests, the joint short/long/edge
and option-control suite, the executable-P8 synchronous and delayed-copy TMA
regression, and the AIO-10 Hopper/Blackwell/CPU/unsafe-distance contract.
The 128x128x144 fixture compares 16 complete pairs and selects synchronous
XOR-B tile plan 6 at relative total 9279; compact TMA remains legal but loses
at 11646. Every host-only numerical simulation reports zero reference error.
These are model decisions and compiler-review results, not GPU measurements.

Durable evidence (raw `.t`, source/device `.B/.T`, explicit before/after
scope/diff, `.cu`, reports, commands, PDF, receipts and checksums):
`/Users/shinmingliu/open64/artifacts/review/ai-optimization/m3/joint-gemm-plan-search/sha256-4d4174f64dcf7706275132574f6d592b49aed3f743b0c18a0e5c21a551dd9dfa/`.

## D/S1/T2 Comparison After PR 191

The current joint model is model 2, specified by
`AI-COMPILER-OPTIMIZATION-D-S1-T2-COMPARISON.md`. The model-1 Markdown/PDF
pair remains the prior checkpoint, not the current D algorithm specification.

- [x] Construct D in device WHIRL with guarded global A/B loads, A-register
  reuse across j, register accumulation and guarded C stores. No A/B shared
  symbols, barrier symbols or async operations are constructed for D.
- [x] Enumerate S1, optional D for compact layouts, and permitted T2 before
  final selection. Bound 16 tile records by 48 complete pairs.
- [x] Price D's actual warp-issued sectors and repeated loads without cache
  hit/overlap assumptions; remove all inactive SMEM charges.
- [x] Retain the best S1 fallback even when D wins; explicitly restrict the
  generated-host provider to S1 and avoid an independent D source template.
- [x] Trace D/S1/T2 kind and `DIRECT_ACCESS`; independently audit costs,
  direct traffic, selected zero allocation and actual device publication.
- [x] Cover direct/staged winners, non-square tails, multi-CTA shapes, mixed
  D/S1 PU images and malformed direct planning/evidence.
- [ ] Native CUDA/GPU correctness and calibration. No GPU result is inferred
  from host simulation or a relative model minimum.

Compiler-side checkpoint: `be85a5c0` (2026-10-25). All 64 Python unit tests,
the direct/staged integration suite, joint-search controls and executable P8
regressions pass. The rebuilt native record test rejects six malformed direct
contracts and checks two analytic sector-count oracles. Host numerical
simulations report zero reference error. The 3x5x7 tail case selects D from
19 pairs at relative cost 4, retaining S1 pair 12 as fallback; 128x128x144
selects S1 at 9279 rather than compact T2 at 11646. These are uncalibrated
model scores, not FLOP rates or measured time.

Immutable SHA256-verified evidence, including before/after WHIRL, direct
CUDA, raw traces, reports, commands and producer-source/binary fingerprints:
`/Users/shinmingliu/open64/artifacts/review/ai-optimization/m3/d-s1-t2-comparison/sha256-e90e39c0a17ac15ac58ba41338cb4ca774d5da21a9d70bb138857bf42d845918/`.

## Remaining FP32 Multilevel-Tiling Compiler Work

Order 2 occupancy increment is controlled by
[FP32 occupancy planning](AI-COMPILER-OPTIMIZATION-OCCUPANCY.md). Implement
table-owned rounding/capacities, PU-local residency-round cost refinement,
model6 positional trace/audits and old/new ranking evidence. Architectural
maxima, configured envelope and estimated allocation/live-value assumptions
must remain distinct. Shared throughput is never multiplied by resident CTAs.
Native occupancy and GPU certification remain open regardless of this result.

Order 2 bounded occupancy acceptance: checkpoint `b19e22e0`, 109 tests,
7875 literal schedule oracles, fifteen fresh compiler/source configurations,
linked contracts and backend dependency checks pass. Fourteen readiness
configurations retain the old winner; seven nonwinning candidate costs change
in each larger-grid case. Model6 traces expose the actual unchanged result,
not an invented speedup. The 1384-file immutable M9 receipt and read-only
durable reopen/replay proof are indexed in the occupancy design's Acceptance
section. Native allocation/occupancy and timing calibration remain pending.

Order 1 compiler increment (2026-10-26): joint P7 now defers movement resource
budgets, preserving semantically safe topologies for separate D/S1/T2 checks.
P8 owns independent register-value, active SMEM (including TMA barriers), and
thread ledgers; selected lowering recomputes the ledger. Joint model 3 emits
mandatory `JOINT_RESOURCE` rows, independently audited and included in phase
and aggregate logs. Baseline search and cost formulas remain unchanged.
See [movement-resource design](AI-COMPILER-OPTIMIZATION-MOVEMENT-RESOURCES.md).
Occupancy, allocation granularity, actual registers/spills and grid waves are
not implemented by this increment. The constrained native contracts, rather
than a new production tile family, demonstrate staged rejection preserving D.
Checkpoint `ef7cebce` passes 77 unit tests, D/S1/T2 integration, joint
controls/baseline parity, executable P8 and linked AIO-10 contracts. The
immutable receipt and independent reopen/replay results are indexed in
the movement-resource design's Compiler Checkpoint section.

Current priority (2026-10-25): continue fixed-shape F32 D/S1/T2 optimization
without requiring a GPU. The selected-plan WHIRL and its `whirl2c -cuda`
output remain the review authority. Historical M0-M3 acceptance boxes above
also include native execution and must not be read as evidence that the
implemented compiler transformations are absent.

| Order | Remaining compiler work | Required review evidence |
| --- | --- | --- |
| 1 (implemented) | Movement-aware candidate/resource discovery: evaluate D, S1 and T2 resource legality before staged-only filtering can discard a useful D seed; refine register estimates independently of SMEM use. Keep enumeration bounded and deterministic. | Candidate census, per-plan rejection reasons, resource accounting, selected/fallback records and WHIRL-derived CUDA; tests in which staged resource rejection does not incorrectly reject D. |
| 2 (bounded estimate implemented; native refinement open) | Table-owned allocation rounding, resident blocks/warps, grid underfill and full/tail rounds, shared-throughput readiness costs and D-specific issued-sector/Roofline diagnostics. Read-only bubble experiment remains separate; native register allocation, partitions, cache/HBM service and calibration are not certified. | M9 immutable receipt: old/new winners, complete costs/resource bounds, 109 tests, 7875 literal oracles and fifteen compiler/source configurations. No claimed native speedup; incomplete models fail closed. |
| 3 | Expand executable movement choices as separately gated increments: actual aligned vector loads with scalar tails, non-TMA asynchronous copies, and additional legal stage/layout combinations. Dynamic SMEM beyond the current conservative static limit requires a matching launch-resource contract. | Plan-to-WHIRL address, alignment, capacity and acquire/issue/wait/release proofs; no vector/overlap credit for scalar or synchronous code. Preserve a legal synchronous fallback. |
| 4 | Complete selected-plan launch integration: generated-host application currently supports S1 only; carry D/T2 requirements, tensor-map setup, selected-entry resolution and buffer/stream ordering through the generic provider ABI and target launch adapter. | Compiler-generated host/device review sources, ABI and mock-runtime tests; distinguish compiler completion from native launch certification. |
| 5 | Close the compiler-only review matrix for the supported subset, including shapes/tails, multiple PUs, option controls and rejected plans. | Immutable raw `.t`, before/after WHIRL, `.cu`, `tile.log`, `fetch-pipeline.log`, `physical-plan.log`, `optimization.log` and `optimization-summary.log`, with costs, selection reasons and actual transformation actions. |

Orders 1 and the bounded compiler estimate in order 2 are implemented. Orders
3-5 remain separate compiler packages; native refinement/calibration stays
open. Further
movement extensions should be selected by explicit legality and cost evidence,
not enabled as unconditional rewrites. The list is a remaining-work roadmap,
not a claim that each optional movement extension is necessary for the current
bounded FP32 subset to compile correctly.

Native CUDA compilation, PTX/SASS inspection, measured resource/spill counts,
GPU correctness, baseline timing and cache/overlap calibration remain separate
acceptance gates. Host simulation and relative cost minima cannot close them.

## Bubble Model Experiment

Hardware-description follow-on (2026-10-26):
[target selection](AI-COMPILER-HARDWARE-DESCRIPTION-TARGET-SELECTION.md) is now
implemented. Model 5 resolves exact `gpu_arch=sm_*` names through common
Hardware Description IR and consumes its per-path startup, rates and
synchronization parameters. No optimizer-owned timing default remains;
the old latency option is explicit-override only. Model 4 below is historical.
Initial tables remain estimated, not calibrated NVIDIA specifications.

| HW step | Status and acceptance |
| --- | --- |
| HW0: common description contract | Implemented policy-free immutable architecture registry and standalone performance payload; no binary WHIRL change. |
| HW1: timing/rate consumers | Evaluator and adapter consume table data; literal recurrence tests vary hardware parameters. |
| HW2: controls and target gates | Exact sm_90/sm_90a selection; sm_100/sm_100a planning descriptions; unknown/suffix and unsupported emission rejection. |
| HW3: trace/report evidence | Passed: model-5 records, independent audits, thirteen compiler/source configurations, 104 tests, native contracts and 1281-file immutable evidence. Durable WHIRL reopen and summary replay match; see target-selection Acceptance Evidence. |
| HW4: actual characterization | Open: SKU/refinement, measured timing/clock domains, calibration and native GPU certification. |

Priority update 2026-10-26: implement the lightweight
[analytical readiness selector](AI-COMPILER-OPTIMIZATION-ANALYTICAL-READINESS.md)
before production simulator integration. This is a separate path, not a claim
that the B2/B4 event-model gates below are complete.

| Analytical step | Status and acceptance |
| --- | --- |
| AR0: contract and definitions | Defined assumed profile, units, D/S1/T2 formulas, ownership, uncertainty, trace obligations and exclusions. |
| AR1: pure schedule evaluator | Implemented max-plus two-slot recurrence; literal schedule oracle, large-K, overflow and invalid-input coverage. |
| AR2: joint selector integration | Historical model-4 compiler/source review passed for five shapes and ten configurations. Current model 5 uses resolved HW descriptions; relative model 3 retained; winner reconstruction uses identical controls. |
| AR3: trace/report verification | Independent profile/ledger/recurrence/winner audits and missing/duplicate/corrupt record rejection pass. 1119 files promoted immutably; durable WHIRL reopen and summary replay match. See analytical design Review Evidence. |
| AR4: calibration/refinement | Open: measured target profiles, exact tail classes, native occupancy, cache/queue effects, uncertainty-aware selection and GPU verification. |

Initial analytical outcome: 128x128x144 changes actual selection from S1 #12
to T2 #3, costing 31336 versus best S1 #1 at 43237 assumed reference cycles.
65x67x17 changes from D #8 to S1 #1; three tiny/tail shapes retain D #2.
102 unit tests and 2340 literal recurrence oracles pass. Low-latency T2 also
wins in the analytical model; its disagreement with the shadow simulator is
recorded for calibration rather than hidden or coefficient-fitted away.

Controlling design:
[GEMM Bubble Prediction And Candidate-Selection Experiment](AI-COMPILER-OPTIMIZATION-BUBBLE-MODEL.md),
with selection/event/simulation pseudocode in Sections 4-5. This queue refines
FP32 order 2; it does not reopen numerical work, add executable candidates or
require a GPU to begin. The initial B0/B1 and downstream B3 replay slice is
implemented in `tests/ai_matmul_cuda/gemm_bubble.py`; see design Section 10.
It consumes authenticated compiler traces and retains synthetic source-warp
event evidence, with independent interval audits. B2's production VHO
adapter/options, B4 selection and B5 native calibration remain pending.
A predicted ranking change is not a measured performance improvement.

Initial replay result: 96 tests pass; five compiler cases times three
synthetic profiles yield 11 changed/four unchanged hypothetical rankings.
The 128x128x144 case prefers T2 only at the higher modeled memory latencies;
the actual emitted S1 and all producer artifacts are preserved. Source-warp
assumptions and uncertainty remain review items before production integration.
Checkpoint `f352ccbd` retains all 168 independently audited schedules in a
331-file immutable review receipt, indexed in bubble design Section 11.
Production integration is not implied by completing this downstream replay.

| Step | Deliverable and owner | Acceptance evidence |
| --- | --- | --- |
| B0: representation and profile audit | VHO/target owners review LNO cache modeling, CG dependence/SWP/resource estimation, existing plan/lowering recipe and hardware descriptors. Define reusable runtime-only evidence and explain any adapter mismatch; no new backend library dependency. | Reviewed units, actors, latency versus initiation interval, shared service/queue rules, scope and provenance. Synthetic profiles cannot impersonate calibrated hardware. |
| B1: deterministic event-model oracle | Implement pure dependency/resource simulation with explicit instruction-group accuracy, fixed scheduling policy and finite capacities. No compiler selector change. | Hand-calculated load-use waits, covered/all-warp stalls, bandwidth/queue contention, initiation interval, recurrence, bank, barrier/slot-generation, fill/drain and output-completion tests. Overflow, unknown facts, budget and deadlock cases fail closed; cause accounting does not double count. |
| B2: read-only plan adapter and shadow control | VHO derives event graphs from the same supported F32 D/S1/T2 lowering contracts; integrate proposed off/shadow controls with joint/-O3/output gates. Preserve the current winner, S1 fallback and candidate census. | Compare per-plan predicted operations/actor behavior with generated WHIRL; source/plan identities and full candidate coverage. Shadow on/off yields equivalent actual WHIRL/CUDA; O0/O1/O2, invalid modes, host restrictions and multiple-PU isolation covered. |
| B3: candidate comparison and trace/report audit | Compare model-3 and cycle-model rankings on retained 3x5x7/128x128x144 cases plus bounded shapes, tails, small grids and coherent hardware/scenario sweeps. Extend positional `.t` producer and analyzer together. | Old/shadow/emitted IDs, same-model cycle margin, changed/unchanged/incomplete reason, profile/model identity, unknowns and sensitivity. Independent event/resource/winner replay; log first lines, aggregate/summary and trace-off compatibility. No forced reversal or native speedup claim. |
| B4: separately reviewed selection gate | Only after B0-B3, propose enabling select with complete comparisons, uncertainty policy and the same executable legality/fallback/publication gates. Retain current selector when evidence is incomplete or inconclusive. | Positive/negative confidence-margin tests, deterministic ties, no mutation/publication on failure, correct actual transformation trace. Synthetic selection is test-only; diagnostic cycles never mix with old relative scores. |
| B5: native refinement and calibration | When toolchain/hardware becomes available, map events to SASS, import actual registers/spills, calibrate memory/issue assumptions and compare timings with profiling evidence. | Retained native binaries/disassembly, unprofiled timings separately from counters, numerical correctness, prediction error, rank agreement and regret. No exact cycle claim from sampled stalls or instruction count alone. |

Proposed `-Wb,-DSL:gemm_bubble_model=off|shadow|select` and
`-Wb,-DSL:gemm_bubble_profile=<versioned-profile-path>` are NOT registered.
Compatibility default is off. The analyzer CLI is separate from these
proposed controls. B2 implements shadow, not select; B4 requires
explicit review before selection changes. Existing WOPT trace controls remain
the raw `.t` authority; introduce no separate ad hoc compiler log or new trace
bit for this experiment.

The analyzer obligations are phase-specific: `tile.log` explains reuse/traffic
and resource assumptions; `fetch-pipeline.log` explains readiness, queues,
slot lifetimes and fill/drain; `physical-plan.log` compares complete rankings;
new proposed `bubble.log` attributes unused compute opportunities and model
limitations. `optimization-summary.log` states the actual versus hypothetical
winner, and `optimization.log` includes completed phase bodies. Every file's
first line starts `What it summarizes:`. Disabled/skipped/unknown phases remain
visible in the summary rather than appearing successfully executed.

Preserve raw `.t`, exact profiles/scenarios and revisions, graph/timeline,
all reports, generated sources, before/after mapped `.B` plus independent
`ir_b2a -st -src` `.T`, diffs, commands and checksums in a new immutable review
receipt. The first experiment must distinguish algorithm-oracle success,
compiler ranking outcome and still-open GPU correctness/performance evidence.
Complete B0-B3 before deciding whether the cycle model is strong enough to
change selection; B5 remains separate from GPU-free compiler progress.

## Target-Specific Numerical Planning Follow-On

**Deferred (2026-10-25, user direction):** resume native partial-sum promotion
and related numerical integration only when FP8 support is explicitly started.
Retain the existing contract prototype, tests and evidence; do not make further
FP8 work a prerequisite for FP32 multilevel-tiling milestones. Blackwell FP4
remains a separate future target-profile effort.

The proposed
[numerical accumulation design](AI-COMPILER-NUMERICAL-ACCUMULATION-DESIGN-v0.1.md)
separates Hopper FP8 WGMMA promotion from Blackwell FP4 block-scaled MMA.
This follow-on does not change the completed FP32 D/S1/T2 checkpoint or close
its native GPU gate. Minimum execution sequence:

- [ ] Policy-free numerical/accumulation records, target evidence and verifier.
- [ ] Explicit Hopper partial/reset/wait/scale/FP32-merge WHIRL; prove maximum
  reduction span independently of SMEM BK and slot count.
- [ ] Joint numerical-legality and profitability search with source-format
  fallback, complete trace/report evidence and adversarial numerical tests.
- [ ] Separate Blackwell NVFP4/MXFP4 representation, scale and instruction
  lowering; do not inherit Hopper's empirical accumulation penalty.
- [ ] Exact-target native accuracy/performance and model-level acceptance.

The first compiler-side contract slice now implements common runtime records,
an active-PU -O3 segment planner and detached scalar F32 WHIRL materialization
with postchecks. It includes an independent `AI_ACC 1` audit/report stream.
It does not close the first full target-profile gate: rounding policy,
production phase protection and actual Hopper WGMMA reset/wait/merge lowering
remain open. Native FP8 requests cannot use the scalar adapter; Blackwell
planning is rejected until its independent scaled profile exists. See
Section 7 of the numerical design for exact implemented APIs and tests.
Current AI_OPT v7 and production D/S1/T2 FP32 behavior remain unchanged.

Contract checkpoint `f606852c`: 71 Python tests, 45 scalar segment cases,
14 malformed contracts and four altered WHIRL sequences pass, along with
the final D/S1/T2 regression. Production backend build and the no-frontend-
builder symbol-boundary check pass. The standalone 257-element scalar case
emits three resets and three outer merges. Native Hopper/Blackwell lowering,
pipeline integration, optimizing-phase protection and model acceptance remain
open; scalar host evidence must not close those gates.

Immutable evidence (same-PU before/after `.B/.T`, raw diff, WHIRL-derived
`.cu`, `.t`, complete reports, commands, build logs and checksums):
`/Users/shinmingliu/open64/artifacts/review/ai-optimization/m4/accumulation-contract/sha256-ca49313ac3fa783e29803efe7137fd92b4660cdf64bfdd6671af77eac99f19e8/`.

## Related Documents

- `AI-COMPILER-OPTIMIZATION-PROGRESS.md` - running status, execution gates,
  option maturity, and evidence index.
- `OPEN64-AI-COMPILATION-AND-RUNTIME-ARCHITECTURE.md` - umbrella architecture
  for frontend artifacts, optimization plans, target lowering, AOT and late
  compilation, executable packages, runtime providers, serving adapters, and
  telemetry attribution.
- `AI_compiler_optimization_design_v0.3.md` - living architecture, phase
  report contract, and matmul trace/artifact convention.
- `AI-COMPILER-OPTIMIZATION-AIO0-INVENTORY.md` - merged-source inventory,
  ownership matrix, gap analysis, and fixed-shape baseline evidence.
- `AI-COMPILER-OPTIMIZATION-AIO1-TENSOR-EVOLUTION.md` - runtime-only graph
  schema, per-PU ownership, invariants, inspection, and certification.
- `AI-COMPILER-OPTIMIZATION-AIO2-PLAN-COST.md` - immutable candidate, legality,
  cost, plan, fallback, budget, selection, and inspection contract.
- `AI-COMPILER-OPTIMIZATION-AIO3-SEMANTIC-TENSOR.md` - per-PU semantic tensor
  facts, consumer roles, completeness, domain preservation, and certification.
- `AI-COMPILER-OPTIMIZATION-AIO4-LIFETIME-LOCALITY.md` - per-PU lifetime,
  locality, reuse, control-scope, and conservative-boundary evidence.
- `AI-COMPILER-OPTIMIZATION-AIO6-LOGICAL-LAYOUT.md` - runtime-only immutable
  layout descriptors, TensorEvolutionGraph overlays, compatibility, conversion
  cost, type materialization boundary, and certification.
- `AI-COMPILER-OPTIMIZATION-AIO7-DISTRIBUTED.md` - runtime-only placement,
  sharding, distributed alias/range, communication epoch/intent, AIO-2 plan,
  PU-scope, compatibility, and certification contract.
- `AI-COMPILER-OPTIMIZATION-AIO8-RESIDENCY.md` - typed memory hierarchy
  adapters, runtime-only residency alternatives, capacity/lifetime legality,
  AIO-2 plans, compatibility, and certification.
- `AI-COMPILER-OPTIMIZATION-AIO9-HIERARCHICAL-TILING.md` - explicit G0-G11
  tile hierarchy, typed target/resource evidence, AIO-2 plans, compatibility,
  certification, and executable-transformation boundary.
- `AI-COMPILER-OPTIMIZATION-AIO10-FETCH-PIPELINE.md` - selected-tile movement,
  buffering, issue/wait, overlap cost, target capability, and fallback plans.
- `AI-COMPILER-OPTIMIZATION-AIO11-PHYSICAL-PLAN.md` - complete direct,
  generated, and reviewed-provider alternatives, capability validation,
  deterministic fallback, selection, and executable-application boundary.
- `AI-COMPILER-OPTIMIZATION-AIO12-RUNTIME-VARIANT.md` - certified PU-local
  variants, runtime guards, guard cost, conservative fallback, runtime
  evaluation, compatibility, and G15 certification.
- `AI-COMPILER-OPTIMIZATION-AIO13-TELEMETRY-FEEDBACK.md` - PU-local telemetry
  schema, Open64 feedback continuity, stale-profile handling, measured-cost
  refinement, no-profile behavior, and G16 certification.
- `AI-COMPILER-OPTIMIZATION-PHASE-OWNERSHIP-AUDIT.md` - AIO-0 through AIO-13
  conformance matrix and staged common/VHO/WOPT/LNO/IPA ownership migration.
- `AI-COMPILER-OPTIMIZATION-AIO5-FUSION-CANDIDATES.md` - initial fusion
  candidate skeleton, legality, cost, fallback, selection, and certification.
- `VHO-DSL-OPTIMIZATION-PLAN.md` - fixed VHO DSL optimization pipeline and
  optimization-level policy.
- `VHO-DSL-PARALLELIZATION-PLAN.md` - architecture-independent parallel work.
- `WHIRL-DSL-SHAPE-PROPAGATION-DESIGN.md` - compiler-owned tensor shape facts.
- `WHIRL-DSL-SHAPE-PROPAGATION-IMPLEMENTATION-PLAN.md` - shape refinement
  execution and immutable tensor-type management.
- `CUDA-HOPPER-BLACKWELL-MATMUL-OPTIMIZATION-PLAN.md` - target-specific GEMM
  optimization ladder and `G*` review checkpoints.
- `NVIDIA-DSL-RUNTIME-INTEGRATION-PLAN.md` - executable NVIDIA runtime and
  provider boundary.
- `DSL-RUNTIME-VALIDATION-AND-BENCHMARK-HARNESS-PLAN.md` - correctness and
  performance harness.
- `WOPT-DSL-ADAPTATION-PLAN.md` - logical DSL CODEREP and WOPT reuse.
- `WHIRL-DSL-INFRASTRUCTURE.md` - native DSL WHIRL representation,
  compatibility, inspection, and lowering boundary.
