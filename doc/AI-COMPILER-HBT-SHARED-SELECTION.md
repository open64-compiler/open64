# BF16 source-derived candidates and direct selected-plan lowering

December 11, 2026. This extends HBT1/HBT2 after the HBT4 offline closure.
The source and target contracts now construct the implemented shared candidates;
production no longer asks the historical H20 decision journal or reruns that
selector at materialization. Automatic selection remains disabled. GPU
correctness, actual hardware resources and timing remain unverified while the
H20 machine is unavailable.

The controlling scope and preservation gates are in the
[H20 integration plan](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md).
Qualification preparation uses the [BF16 workload adapter](AI-COMPILER-HBT5-BF16-QUALIFICATION.md)
and the reusable [host/target protocol](HOST-TARGET-COMPILER-DEVELOPMENT-PROTOCOL.md).

## Before and after

| Boundary | Previous production behavior | Current behavior |
| --- | --- | --- |
| Candidate admission | Run the legacy sequence of BF16 resource/recipe decisions, then project its answer into shared rows | Derive a source-local availability catalog directly from source geometry, precision, exact target/instruction profiles, toolchain and queried resource contracts |
| Complete candidate | Shared rows represent a recipe already selected by the old journal | `DSL_bf16_candidate_get()` constructs any admitted complete P7/P8/compute/P9 tuple on demand, independently of the journal |
| Forced choice | The legacy decision sequence determines the explicit request and predecessor | `DSL_bf16_candidate_select()` applies the preserved explicit-request/fallback ordering to the catalog and constructs the selected complete tuple |
| Driver handoff | Re-run legacy selection, reconstruct a second plan and compare controls | Revalidate fresh source/context/options, catalog admission witness and decoded shared tuple, then consume the selected rows directly |
| Diagnostics | Decision helpers both print and determine controls | Read-only rendering after selection retains the established vocabulary and exact frozen logs |
| Automatic ranking | Typed shadow model only | Still shadow-only; no execution-changing automatic choice or new compiler option |

Admission and construction are separate: the compiler does not eagerly allocate
all complete plans before filtering. Explicit enumeration builds a tuple only
on demand. These nonpersistent records belong to VHO and die within the
driver-owned compilation lifetime. `common/com` mapped rows, opcodes, types,
ELF sections and reader/writer behavior are unchanged.

## Implemented catalog and ownership

`osprey/be/vho/dsl_bf16_plan_opt.{h,cxx}` owns PU-local candidate admission,
shared projection and handoff verification. `dsl_lower.cxx` captures the active
source, requests the plan and calls existing typed-SIMT/WGMMA materializers in
the driver-established fresh device PU. `be/be/driver.cxx` continues to own PU,
map, pool and publication lifetimes. The emitter prints selected lowered WHIRL;
no CUDA template or emission heuristic chooses a recipe.

The finite catalog has 15 ordinals: SIMT; K16 array fragment; K16 register
fragment; K64 panel; two-slot TMA; paired-store TMA; scalar-store producer
slots 2/3/4; native m64n128 atom; output tiles 128x64/128x128; and paired-store
producer slots 2/3/4. These identities are runtime catalog entries, not persisted
WHIRL IDs or performance ranks. A caller enumerating an experimental tuple must
own the explicit numerical acceptance; target capability grants none.

The implemented advanced register paths retain the existing 1024-cubed source
restriction. The 128x128x144 pilot retains its K16 array path. General tails,
broader shapes, new formats and targets require separate materializer admission
and numerical/native validation. Full register allocation, spills, native
padding, occupancy at execution and GPU service rates are not inferred from a
capacity floor.

The current compatibility ladder retains the predecessor checkpoint resource
obligations, including K64 and default two-slot admission before opt-in variants.
Failed producer, output-tile or wide-atom requests fall back to the established
compatible predecessor; they do not select a different experimental sibling.
Paired stores retain the runtime four-byte alignment guard and two-byte-aligned
scalar fallback. The existing `gemm_compute` spellings and
`gemm_pack_output_stores` option are unchanged.

Source BF16 storage/operands/results and explicit FP32 product/accumulation
remain distinct from experimental reassociation permission. Source precision is
the default. O0-O2 retain straightforward serial semantics; O3 with no explicit
compute request remains typed SIMT. sm_90a availability never silently narrows
source precision. No measured timing, model calibration or automatic benefit is
claimed.

## Selected-plan safety and binary preservation

The handoff first checks copied source identities, descriptors, dimensions,
precision, context stamp, request, packing and optimization level through the
existing shared join verifiers. It then checks current pure admission facts and
the selected catalog witness, and compares decoded geometry/protocol controls
with that ordinal's contract. It constructs no second plan, calls no legacy
selector and allocates no compiler IR during refusal. A structurally legal
substituted plan cannot change the forced request merely by forging its ordinal.

Final lowering deliberately retains the existing scratch/checkpoint allocation
order, including unused predecessor bindings, so symbol/type identities and
mapped images remain identical. Existing body/protocol verifiers, source scope
restoration and publication/failure behavior remain in force. The existing develop driver retains the frozen BF16-v4 diagnostic and
publication contract. The PR leaves that driver unchanged.

## Offline evidence and reproduction

The retained experiment authenticates the immutable HBT0/HBT4 inventories and
seven CUDA archives before replay. The SDK is the same CUDA 13.0.48 / PTX 9.0
installation, audited across 1,852 installed files/links. Both original-profile
and admitted-profile 33-case corpora are compiled from their exact frozen input
`.B` files through production `opencc`, independently reopened with
`ir_b2a -st -src`, emitted from selected WHIRL, and compiled with the frozen
NVCC flags. Only the already-approved first CUDA timestamp line is incidental.
All other protected `.B`, `.T`, CUDA, PTX, whole cubin, resource, SASS and
selection bytes are compared by the unchanged HBT0 comparator. Caller contracts
are recomputed from the new selected/native products.

The experiment also covers resource fallback, checkpoint-off, typed defaults,
actual malformed/refusal and output-preservation boundaries; native catalog and
forged-handoff tests; typed shadow arithmetic/global budgets; and live PU/table
nonmutation. Shared F16/BF16 numerical and WGMMA pipeline tests, backend shared
consumer/link closure, semantic conversion and miniature checkpoint lanes are
selected through the impact manifest. Historical full-model receipts are not
relabeled as fresh producer evidence.

The December 11-12 validation on the original integration branch closes all 195 existing compatibility rows:
33 original-profile BF16, 33 admitted-profile BF16, 85 boundary/default/fallback
rows, 31 F32 functional rows, seven F32 native contexts and six production
shadow contexts. Nine F32 CPU simulator executions report zero reference error;
six traced/untraced shadow pairs preserve all 44 mapped images/dumps. Compiler
cost passes with CPU/elapsed/peak-RSS ratios 0.978622/0.961321/1.007382 and
maximum relative MAD below 0.48%; all 1,056 paired cost-window images match.
Fourteen BF16 qualification-adapter tests pass on both development host and
pinned Linux, with no GPU execution. Exact counts, command provenance and
explicitly inherited fixture metadata remain in the receipt.

Compiler-cost validation reuses the frozen forty-invocation protocol: one
warmup, seven rotating paired observations, fixed Linux logical CPU, raw CPU and
elapsed sums and peak RSS. The pre-edit backend at
`817b30ca0f6be600832de24ad74608437655d428` is authenticated independently.
Unchanged tools/dependencies are shared byte-for-byte; the candidate backend is
rebuilt from the reviewed source snapshot. Acceptance keeps relative MAD <= 5%,
CPU/elapsed median ratios <= 1.10 and peak RSS ratio <= 1.05. Noise remains
inconclusive; samples are not dropped and limits are not relaxed. Compiler cost
is separate from GPU latency.

The PR is isolated from the earlier unsubmitted BT0/BT1 work onto develop; its
[fresh build and validation supplement](AI-COMPILER-HBT-SHARED-SELECTION-VALIDATION.md) is recorded separately from the original
`52db85425d` integration receipt. The BF16 implementation and qualification
adapter sources are byte-identical to that reviewed commit; the PR keeps only
the BF16 impact rules and updates documentation provenance.

The content-addressed review bundle under
`artifacts/review/ai-optimization/h20-bf16/shared-selection/` retains exact
commands, original runner adaptations, input/tool/source identities, all failed
attempts, raw products/diffs, comparison reports, compliance review, producer
binaries and final-path reopen evidence. Its receipt states the actual checks
and dispositions; this document does not convert an incomplete gate into a pass.
Use the retained scripts and mount/source mappings when replaying. In particular,
request an explicit canonical-stem `.T` output from `ir_b2a`; do not replace a
file-written dump with empty stdout or overwrite an `input.t` phase trace.

## Work waiting for H20

The checked-in BF16 qualification adapter can be CPU-tested and can prepare a
reviewed finite packet without a GPU. A complete packet still needs the actual
protected-row mapping, selected host/native/plan artifacts, independent input
references and reviewed numerical/measurement policy. Target Driver and sanitizer
pins remain absent until the target is available; null pins deny execution.
The combined/HTTP catalog has not been extended by this change.

When hardware returns, freeze the source-owned packet and run correctness,
actual function/resource/descriptor checks and all mandatory sanitizers before
paired unprofiled event and synchronized wall timing on one existing physical
lease. Independently review the raw return, including failures and uncertainty.
A passing forced-recipe run cannot by itself enable automatic ranking. That
requires the declared held-out calibration, same-contract fallback, numerical
permissions and reviewed MMA6 controls. Historical PR #282 GPU authentication
and timing remain a separate, unverified lineage.
