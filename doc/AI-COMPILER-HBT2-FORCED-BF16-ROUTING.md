# HBT2 forced BF16 requests through shared planning

December 6, 2026. HBT2 implements the fixed-request routing boundary in the
[H20 BF16 integration plan](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md).
It preserves source precision, SIMT defaults, the existing eleven request
spellings and fallback ladder, selected execution and binary WHIRL compatibility.
Historical GPU authentication, GPU arithmetic/race qualification and timing
remain unverified. HBT3 typed shadow costs and ranking remain separate work.

## Ownership and handoff

The driver restores and validates its one source PU, then asks
`VHO_DSL_bf16_gemm_plan()` to prepare an owned `DSL_BF16_FIXED_PLAN` before any
device WN, symbol, type or PU is allocated. Existing compatibility admission
still determines the one fixed recipe. No candidate search or cost ranking is
introduced. `dsl_bf16_plan_opt.{h,cxx}` projects that completed decision into the
existing backend-owned P7/P8/compute/P9 vocabulary:

| Boundary | Shared contract | HBT2 responsibility |
| --- | --- | --- |
| Source | Precision snapshot and real owner/node/value/TY IDs | Copy strict source semantics while its PU is active; retain no WN/ST pointer |
| P7 | Tile site/plan/stage records and copied store | Record actual instruction, CTA, panel and thread geometry; validate bounded WGMMA topology |
| P8 | Fetch site/plan/operand/slot records and copied store | Join A/B delivery, logical panels, barriers and all unavailable movement costs |
| Compute | Version-two realization, precision, schedule, protocol and fallback | Join the finite HBT1 catalog, instruction fragments, completion requirements and accepted conversion |
| P9 | Plan/member/candidate plus explicit forced disposition | Record a user request pending materialization, with no cost winner or proven legality claim |
| Driver application | `VHO_DSL_bf16_gemm_selected_device()` | Recapture the source, revalidate freshness and decode the joined selection before creating the isolated device PU |

These are transient phase records. No mapped-image row, section, opcode, type
kind, reader or writer changes. Local projection roots/fragments/representation
IDs are not inserted into persistent tables. Actual semantic values and tensor
TY IDs are copied from the active source image. Old legal inputs without a
persisted PU source identity retain an explicitly local snapshot identity under
their owner/node/generation; this is neither durable identity nor IPA authority.

The source numerical snapshot remains strict BF16 storage/result with FP32
product/partial/outer state and zero reassociation permissions. Only an existing
explicit admitted experiment supplies the historical alternative-order
acceptance. The candidate inherits the entire source contract and adds that
reviewed permission separately. sm_90a capability supplies no source precision
or permission. Internal bits/evidence and timing remain unknown.

The handoff checks exact source extents, position, owner/node/value/type IDs,
precision/acceptance/generation, all imported context dependency stamps, request,
packing control and optimization level. P9, compute, tile and movement must form
one closed source/lineage join. It rejects coordinated substitutions of source
roots or semantic nodes as well as individually malformed rows. Borrowed links
are formed only during validation; copying the owned plan cannot leave pointers
into its previous address.

The selected materializer consumes controls decoded from those shared records.
A silent read-only replay of historical admission detects a substituted valid
recipe but does not supply the controls used for construction. Existing typed
and WGMMA body verifiers gate publication. The compatibility device API routes
through this same preparation and handoff. Freshness rejection occurs before
compiler allocation; later materialization retains the established isolated-PU
and atomic program-publication behavior.

## Controls, resources and unavailable evidence

The minimum level for WGMMA remains `-O3`, with maximum scope one driver-selected
PU. The existing `gemm_compute` and `gemm_pack_output_stores` options control the
same experiments. `-O0` through `-O2` retain straightforward serial lowering;
unspecified compute at `-O3` retains typed SIMT. No new option, cross-PU analysis,
backend library dependency or CUDA-emitter policy is added.

The shared stores admit WGMMA only through explicitly marked provisional
compute joins with UNKNOWN legality and INCOMPLETE analysis. P8 candidate and
operand raw/hidden/unhidden quantities must all be UNKNOWN together; sentinels
never enter arithmetic. Ordinary known-cost paths retain checked accounting and
reject unavailable or wrapped sums. The structural demand baseline has no cost
record or selection authority: its zero accounting is not a zero-time estimate.
HBT3 must not rank it as one. Ordinary P9 complete-cost selection is unchanged;
`DSL_opt_plan_forced_disposition_verify()` exposes only a pending fixed-request
contract, never a cheaper-plan or executable-legality assertion.

Logical panel/barrier reservations, RF fragment requirements, threads, alignment,
ring depth, producer release and packed-store guard must agree. RF rows remain
logical requirements, not complete native temporary-register demand, occupancy
or a no-spill claim. Native static alignment/padding is separate from logical
shared bytes and the dynamic arena. Existing native compilation/resource reports
and host-contract checks retain actual static-plus-dynamic launch/opt-in evidence.
No planner-side native compilation or hardware probing is introduced.

Ready, issue, MMA completion, result access, reuse and producer release remain
distinct requirements. The unchanged body verifiers enforce the actual ordered
WGMMA wait-zero, all-reader joins and release/parity implementation. Slots are
live operand buffers, not outstanding MMA groups. Host tensor maps, BF16 RNE
conversion, four-byte packed-store guard and two-byte scalar fallback retain
their existing contracts. There is still no production BF16 host-launch PU in
this baseline; mock-host evidence does not qualify real CUDA driver execution.

The allocator and checkpoint chronology below the handoff is preserved. In
particular, unused predecessor fragments, maps and scratch remain where the
historical checkpoints created them. Removing these bindings would change `.B`
identity despite an equivalent final kernel, and is outside this milestone.

## Validation and retained evidence

The implementation is checked against the original and fully admitted HBT0
lineages, with frozen inputs and policies. The only permitted source exclusion
is the existing precisely identified first CUDA timestamp comment. Selected and
immediate before/after `.B`, independent `ir_b2a -st -src` `.T`, CUDA bodies,
PTX, whole cubins, resource/SASS output, diagnostics, decisions and admitted
host descriptors must remain equal. Raw diffs are retained.

Focused production-API tests cover 15 fixed recipes and four defaults, malformed
and stale detached joins, copied-store compatibility and live source/context/
option mutations. Live negative tests compare every original WN allocation,
active compiler context and native/managed table counts before and after refusal.
They require no device materialization or mutation. Tests also cover fallback
capacity/thread boundaries, independent packed-store fallback, checkpoint-off
allocation, strict/default precision, optimization levels and atomic publication.

Existing numerical, typed-SIMT, WGMMA, pipeline, F32 joint/H4, generic lowering,
previous-reader reopen, miniature publication and backend symbol/link gates
remain required. Compiler-cost repeatability uses the unchanged 40-invocation
HBT0 protocol, one warmup plus seven rotating pairs, CPU affinity and frozen
CPU/elapsed/RSS/noise thresholds. Compiler timing is not GPU timing.

The December 6 offline checks pass 705 detached, 407 shared-store and 30 live
rejections, both protected 33-case lineages, 25 paired fallback/checkpoint-off
requests and 66 mock-host executions. The final cost repeat passes with CPU
ratio 1.031316439, elapsed ratio 1.027329850 and RSS ratio 0.992735296; maximum
relative MAD is 0.034499970. All 1,056 paired cost-corpus images match exactly.
The initial noisy window remains retained and inconclusive; its thresholds were
not relaxed. The one predeclared repeat pins both sides to CPU 2 after observed
unrelated CPU 0 contention. These are compiler observations, not H20 timings.

Review evidence is promoted without replacement under the primary checkout's
`artifacts/review/ai-optimization/h20-bf16/hbt2/sha256-<report digest>/`, with
complete SHA256SUMS, exact source snapshots, commands, failed attempts and a
file-by-file compliance review. A separate immutable completion receipt binds
the final local commit and final-path replay. No PR or push is part of HBT2.
