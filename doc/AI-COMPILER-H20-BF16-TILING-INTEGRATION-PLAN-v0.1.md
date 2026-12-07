# H20 BF16 multi-step tiling integration plan v0.1

December 6, 2026. Status: **HBT0 offline acceptance complete** for the
user-authorized reconstructed lineage and declared kernel-checkpoint/caller
contract scope. [Closure evidence](AI-COMPILER-HBT0-OFFLINE-CLOSURE.md) covers
admitted recipes, boundary/host checks and noise-qualified compiler cost.
HBT1 is also complete in its [detached contract/join scope](AI-COMPILER-HBT1-TARGET-AWARE-PRECISION.md).
HBT2 forced routing and HBT3 typed shadow modeling are complete locally.
[HBT4 offline integration closure](AI-COMPILER-HBT4-OFFLINE-INTEGRATION-CLOSURE.md)
certifies the finite reconstructed kernel/caller scope. HBT5 hardware
qualification remains pending. Historical GPU authentication and timing remain
unverified. The controlling [integration design](AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md)
extends the [MMA queue](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#mma-compute-realization-queue)
and [H20 tracker](AI-COMPILER-H20-GEMM-TUNING-TRACKER.md). This queue does not
renumber or complete MMA6, the PREC queue, H7 or historical tuning experiments.

## Scope and ordering

Integrate the existing H20 BF16 recipes into P7/P8/P9 while preserving current
execution. Initial scope is O3, one driver-established PU and admitted dense,
static/full-tile BF16 contractions with FP32 accumulation/BF16 output. Retain
the source numerical contract, exact recipe shape restrictions, pilot/large-path
coverage, defaults, explicit experimental requests and fallback/diagnostics.
O0-O2 and existing F32 behavior remain compatibility gates. Generic loop
recognition, general tails, new targets, F16/TF32/FP8 realization, new ABI/image
formats and runtime autotuning are outside this queue's offline implementation.

~~~text
HBT0 authenticate/freeze baseline and comparator protocol
  -> HBT1 target-aware numerical contracts and complete candidate joins
  -> HBT2 forced-request integration and selected-only materialization parity
  -> HBT3 typed shadow costs, bounded exploration and deterministic reports
  -> HBT4 offline regression closure with unchanged execution
  -> HBT5 remote H20 qualification and separately approved MMA6 promotion
~~~

HBT0 is a prerequisite for planner implementation; final gates are cumulative.
Documentation can be accepted now without implying any queue gate passed.
No local H20 is required for HBT0-HBT4. HBT5 remains pending applicable hardware.
Missing original archives blocks historical-native identity claims. Missing
pinned tools or required coverage blocks the applicable local parity gate.
Report exact gaps; do not silently substitute an unqualified baseline or
regenerate expensive runs.
The December 6 user authorization explicitly permits a separately named local
reconstruction. It does not authenticate original jobs or close untested gates.

## Milestones and acceptance

### HBT0: authenticated baseline and repeatability

December 5 preparation and the [initial local reconstruction](AI-COMPILER-HBT0-LOCAL-BASELINE.md)
remain retained unchanged. The [offline closure](AI-COMPILER-HBT0-OFFLINE-CLOSURE.md)
adds a separately pinned admitted-resource corpus; both baseline identities are
protected. Forty-eight native BF16 boundaries, twelve exact-B default parity
checks, compiled caller/epilogue contracts, F32 joint/H4 and finite-budget
compatibility, pipeline negatives and a predeclared forty-case compiler-cost
protocol close the local gate. No historical H20 authentication is inferred.
HBT1 subsequently closes the detached contract/join scope described below;
HBT2 forced-request routing was subsequently completed.

Freeze develop e4f50f87c8c26331e730512e98fdafca120935cd and a coverage manifest.
Locate/import the original PR #282 compiler, selected artifacts and job receipts
under the retention policy. Authenticate exact paths/checksums and links to
historical H20 runs. The documented primary ai/h4 root is currently absent;
its recovery is pending, not established by this plan. Under the December 6
authorization, the independently pinned new local lineage may instead anchor
offline acceptance, while historical authentication remains explicitly
unverified. Local coverage, repeatability and host/cost requirements still apply.

Protect both BF16 workloads and every admitted explicit recipe, typed defaults,
O-level/strict/target/resource/budget boundaries, aligned/two-byte-aligned store
paths and representative F32 joint cases. Record unsupported combinations and
expected refusal instead of inventing a Cartesian product. Distinguish
historically device-qualified cases from offline-only compatibility fixtures.

Audit and reuse existing H4/WGMMA review runners, native tests, trace parsers,
CUDA build tools and remote package/receiver services. Record reusable entry
points and gaps before adding harness code. Pin source, environment/container,
CUDA/compiler bytes and flags, stable paths, plan/precision identities and host
contract. Rebuild baseline twice, retaining raw native/WHIRL/source differences.
Publish a protected exact comparison specification and narrowly reviewed
non-executable allowlist. Demonstrate mutation rejection. Freeze the repeated
CPU-time/elapsed/peak-memory protocol and noise-aware acceptance envelope before
candidate results; unresolved instability or missing tools blocks the gate.

Exit: authenticated original package or expressly authorized/pinned new local
lineage, repeatability and comparator reports,
coverage/host contract inventory and explicit compiler-cost thresholds. No new
GPU run is claimed. The first coding milestone is this harness/baseline gate,
not a BF16 planner change.

### HBT1: target-aware precision and candidate bridge

December 6: [HBT1 offline implementation and evidence](AI-COMPILER-HBT1-TARGET-AWARE-PRECISION.md)
complete source-policy resolution, the finite BF16 structural joins and their
contract/default/compatibility gates. Existing production dispatch is unchanged;
HBT2 still owns fixed-candidate construction/routing and selected materialization.
HBT3 still owns the BF16 cost adapter. No timing or automatic promotion is implied.

Preserve explicit source semantics, with FP32 only for otherwise unspecified
floating precision/default unbound reduction state. Separate storage, realized
operand precision, product/internal accumulation, partial/outer state, result
conversion, acceptance and target eligibility in existing numerical/compute/
representation records. sm_90/sm_90a capability grants no narrowing permission.
Keep TF32 as a distinct proposed compute-precision contract rather than assuming
a new WHIRL storage type; actual lowering is deferred. Resolve and record all
policy before search; include effective permission and evidence in keys.

Extend VHO typed capture/tile admission and compute-realization joins for only
the implemented BF16 catalog. Derive instruction geometry before finalizing
outer tiles, and join movement, fragment ownership, slots, producer and
epilogue. Inventory exact compatible combinations; preserve current bounded
shape and materializer restrictions. Hardware descriptions remain target-owned;
selection and nonpersistent candidate records remain backend-owned.

Exit: contract/identity/legality tests, explicit versus unspecified dtype and
exact-target negatives, stale/unknown permission rejection, same-contract typed
fallback and unchanged default outputs. No new auto/precision option is added.

### HBT2: forced selection through shared P7/P8/P9

December 6: [HBT2 implementation and offline gates](AI-COMPILER-HBT2-FORCED-BF16-ROUTING.md)
describes owned fixed-candidate routing, source/context freshness and explicit
P9 forced disposition. HBT3 subsequently completed typed shadow costs/ranking; neither
historical GPU authentication nor timing is promoted by this offline work.

Translate each existing explicit Hopper request into a fixed complete candidate.
Keep the current dispatch result, including defaults, admitted experiments and
refusals. Revalidate source/profile/permission/resource identity at the driver
handoff, then invoke the existing verified typed-SIMT/WGMMA materializers in the
fresh driver-owned device PU. Search/capture must not traverse another PU or
switch compiler context. Rebuild/invalidate owner analyses after actual mutation.

Charge full RF/SMEM/threads/barriers/alignment and host opt-in obligations.
Validate readiness, MMA completion, accumulator access, release generations and
progress separately. Preserve packed-store numerical/alignment fallback and
host tensor-map setup. Update function contracts and generated explanations
with the code. Reuse the current .B writer and emitter; keep binary contracts
and backend library dependencies intact.

Exit: frozen-baseline selection/WHIRL/CUDA/PTX/native and host/launch equality,
existing numeric/protocol tests, malformed/mutation/rollback negatives and
source-isolation checks. Retain immediate before/after B, independent -st -src
T and full raw diffs for actual transforms. New executable differences block
this offline preservation milestone even when estimated to be faster.

### HBT3: complete typed shadow model

December 6: [typed shadow model and preserved execution](AI-COMPILER-HBT3-TYPED-SHADOW-MODEL.md)
complete the conditional serialized-service adapter and shared-budget gates.
Production timing/full allocation remain unknown and ranking stays shadow-only.

Add a versioned BF16/WGMMA adapter to existing cost/occupancy services. Extend
the older FP32-output, fixed-shape MMA model only through explicit compatible
contracts. Count actual atom issue/work, persistent fragments, tensor service,
conversion/store and delivery/event costs. Include resource rounding, grid
underfill/waves, source and staged traffic, startup/drain and epilogue. Separate
kernel/warm-invocation/setup-inclusive boundaries, units and provenance.
Unknown service or accumulation evidence remains unavailable; never borrow a
scalar rate or assume zero spills/hidden latency from capacity fit.

Use the existing global proposal/estimate/cache/memory/deadline owner; charge
all strategies and avoid per-candidate native allocation, compilation, tests or
GPU execution. Ranking is shadow-only. Baseline winners and all explicit option
semantics remain unchanged. Tie/budget/missing-input behavior is deterministic;
new candidates cannot enter older ranking after incomplete evaluation.

Exit: independent literal work/event/cost oracles, known/unknown and overflow
negatives, footprint/residency/underfill/tie scenarios, global-budget tests,
source/table isolation, preserved executable output and compiler-cost gate.
Historical measured ranking is a held-out observation only where applicable;
do not tune and certify on the same measurements or report synthetic ns as GPU time.

### HBT4: offline integration closure

December 6: [offline closure](AI-COMPILER-HBT4-OFFLINE-INTEGRATION-CLOSURE.md)
checks all 195 protected case/context rows, complete source/tool/library identity,
native and caller obligations, comparator mutations and the frozen cost window.
Historical GPU authentication/timing remain unverified; HBT5 is not closed.

Run the complete HBT0 matrix against frozen baseline and integrated compiler.
Require all mandatory design gates: selection/precision, selected WHIRL and
source, native load-relevant image, host/launch/setup, correctness/protocol,
comparator mutation rejection and compiler cost. Keep raw differences, approved
incidental exclusions and machine-readable dispositions for every case.
No protected case may be omitted, rebaselined or relabeled unsupported to pass.

Review every changed/untracked milestone file against actual scoped AGENTS.md,
including tests, helpers, docs and build wiring. Record contract comments,
naming/inline rules, ownership, compatibility, options, reverse dependencies
and impact-selected validation. Native code/link changes require affected
Linux builds and existing be.so/shared-consumer symbol/link gates. Tests alone
cannot replace this review. Commit coherent verified slices with explicit paths.

Exit: all protected cases offline_execution_preserved and all compliance items
checked; hardware_requalification_required or incomplete blocks closure.
Publish an immutable receipt under artifacts/review/ai-optimization/h20-bf16/
with checksums, source, baseline/candidate identities, raw B/T/source/native and
host comparisons, commands, failures and summaries. This is offline execution
preservation at stated coverage/environment, never fresh native timing or
universal performance proof. Original H20 timings keep their old receipt IDs.

### HBT5: hardware qualification and automatic selection

Pending hardware and separate implementation authorization. Reuse existing
remote build/run/receiver contracts to compare frozen baseline and changed
candidate on an applicable H20 allocation. Qualify correctness and relevant
sanitizers before paired rotated unprofiled event and synchronized wall timing;
report setup separately and retain actual resources, cubin/launch/profile
identities, raw samples and reviewed regression/uncertainty thresholds.

Extend to held-out shapes/contracts only after materializer admission. Review
prediction error, rank agreement and selector regret for the declared finite
catalog. Automatic promotion requires same-contract fallback, numerical
permission and complete benefit/uncertainty evidence under MMA6; missing or
overlapping bounds retain the compatible incumbent. Keep preserve-source as
the default. New precision-changing policies/options require a separately
reviewed interface and numerical acceptance; architecture alone is insufficient.

Exit: applicable hardware receipts and reviewed automatic-selection controls.
HBT4 cannot close HBT5, broader H7 four-family acceptance or model calibration.

## Likely source owners for later implementation

These are review destinations, not code changes authorized by this document.

| Boundary | Existing owner paths |
| --- | --- |
| Options, dispatch and PU lifetime | osprey/common/util/config_dsl.{h,cxx}; osprey/be/be/driver.cxx |
| Numerical/compute/typed source | osprey/be/vho/dsl_accumulation.{h,cxx}, dsl_compute_realization.{h,cxx}, dsl_typed_simt*.{h,cxx} |
| Tile, movement and costs | osprey/be/vho/dsl_tile_candidate*.{h,cxx}, dsl_fetch_pipeline*.{h,cxx}, dsl_movement_gemm.cxx, dsl_movement_cost*.{h,cxx} |
| Exact target inventory | osprey/common/targ_info/access/dsl_compute_profile.{h,cxx}, dsl_compute_format.h, dsl_memory_hierarchy.{h,cxx} |
| Selected lowering/verification | osprey/be/vho/dsl_lower.{h,cxx}, dsl_wgmma_opt.{h,cxx}, dsl_wgmma_pipeline_model_opt.cxx |
| Emission and validation | osprey/be/whirl2c/{wn2c,st2c}.cxx; existing osprey/be/vho/tests H4/WGMMA runners and native fixtures |

Use the [impact strategy](IMPACTFUL-TEST-STRATEGY.md),
[measurement protocol](AI-COMPILER-PERFORMANCE-MEASUREMENT-PLAN-v0.1.md)
and [retention policy](REVIEW-ARTIFACT-RETENTION-POLICY.md). The design's upstream
comparisons are source/documentation observations, not copied precision defaults
or evidence that proposed Open64 formats/options are implemented.
