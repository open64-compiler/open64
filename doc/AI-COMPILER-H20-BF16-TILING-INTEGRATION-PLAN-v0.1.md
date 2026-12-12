# H20 BF16 multi-step tiling integration plan v0.1

December 6, 2026. Status: **HBT0 offline acceptance complete** for the
user-authorized reconstructed lineage and declared kernel-checkpoint/caller
contract scope. [Closure evidence](AI-COMPILER-HBT0-OFFLINE-CLOSURE.md) covers
admitted recipes, boundary/host checks and noise-qualified compiler cost.
HBT1 is also complete in its [detached contract/join scope](AI-COMPILER-HBT1-TARGET-AWARE-PRECISION.md).
HBT2 forced routing and HBT3 typed shadow modeling are complete locally.
The December 11 [shared-selection retirement extension](AI-COMPILER-HBT-SHARED-SELECTION.md)
removes the remaining production dependency on the historical BF16 selector.
Its fresh offline evidence is separate from the earlier HBT0-HBT4 receipts.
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

Pending hardware. The December 11 request authorizes the source-derived catalog,
direct selected-plan materialization and qualification preparation; the
[BF16 workload adapter](AI-COMPILER-HBT5-BF16-QUALIFICATION.md) now implements
packet preparation, fixed-native execution and independent return review.
Automatic-selection promotion remains a separate gated milestone. Reuse existing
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

### HBT5 H20 verification handoff

This applies the reusable [host/target compiler development protocol](HOST-TARGET-COMPILER-DEVELOPMENT-PROTOCOL.md).
This is the unfinished-work checklist for the HBT0-HBT4 integration PR. HBT4
is offline-validated. The [BF16 GPU execution/receiver adapter](AI-COMPILER-HBT5-BF16-QUALIFICATION.md)
is now implemented and CPU-tested. A complete reviewed source-owned packet,
independent numerical references, approved measurement policy and target-runtime
pins are still required before the complete HBT5 matrix can run. No GPU is
available for the December 11 extension. The historical commands below provide source,
receipt, environment and native-compile checks now; they do not launch BF16.
The adapter document gives its implemented executable interfaces and remaining
hardware prerequisites.

#### 1. Freeze source and transfer evidence

Use baseline commit `e4f50f87c8c26331e730512e98fdafca120935cd` and the integrated
production producer `bf8386b9b3d2a9e113b2e83806f7aab8634e5ef0`. HBT4 audit commit
is `f5ec6dc10917e4d68a7d2afba613e97dcd09f934`; later documentation-only commits
change neither producer. Record the actual PR checkout SHA separately.

The ignored review artifacts are **not in a Git clone or the PR**. Copy the
following immutable directories from the development machine's primary
`/Users/shinmingliu/open64/artifacts/review/` into the same relative hierarchy
under an H20-host review root. Use a new destination; preserve every file and
nested manifest. Do not copy only `current` symlinks or replace any receipt.

| Required receipt | Location relative to `artifacts/review` |
| --- | --- |
| Original reconstructed baseline | `ai-optimization/h20-bf16/hbt0/local/sha256-a7daf6cc9d161f11786a88be96a76278695ec7103b210621485fb1be1c049dd5` |
| Admitted baseline and original complete-inventory supplement | `ai-optimization/h20-bf16/hbt0/local/closure/sha256-d3a4e0b11988cdc177cfa9a4b91f46e65f772b3ec8de19d78356c4842de12f44` |
| Frozen request/fallback catalog | `ai-optimization/h20-bf16/hbt2/sha256-b9eeca6f4ffea3051a387613653cd3065c031510d07d7b044243be47b59b2766` |
| Integrated producer and native/host/cost proof | `ai-optimization/h20-bf16/hbt3/sha256-67f200f3b379a58e7f758fd63cf8ef5fa11f5de4720f3d84e5fa4878c36ee5a1` |
| Integrated commit binding | `ai-optimization/h20-bf16/hbt3/completion/sha256-a685bfba5c4b33dbe846465d958fe2305ccf8992676b67cc92e173b96cbde896` |
| Frozen profile provider | `ai-optimization/research/h3-movement-cost/sha256-20ea93a69bc38a24b7fd70686686a60dd73da81a00718e23619af132a51aadcd` |
| HBT4 supplements, commands, raw B/T/native/mutants | `ai-optimization/h20-bf16/hbt4/sha256-1ee36f63b0f2ab9264c86af4a5700023a723e13373a66e1f0481731acad173ed` |
| HBT4 commit and final-path replay | `ai-optimization/h20-bf16/hbt4/completion/sha256-f6dde99018669eed62b918283b8531889149d534b83011b4436ae95ccf37314e` |

The HBT4 primary manifest SHA-256 is
`57fa93a1424c6a20937485983c129dba58d743d4dd0333058882d42258e3bd7d`;
its completion manifest is
`20b31bc0a1559320701a66fe9b942028b9580ab2ac39e3be485c88626fb26b13`.
All earlier held pins are in `hbt4_offline_closure.py`, including the original
manifest's complete-inventory supplement. Full census/hash verification is
mandatory; `sha256sum -c` alone does not detect unlisted additions.

Also transfer the installed CUDA toolkit used by the offline producer, or
reconstruct it from the seven authenticated archives in the original baseline's
`cuda/` directory using that receipt's extraction recipe. The exact offline SDK
is CUDA 13.0.48 / PTX 9.0 with 1,852 installed inputs. A different installed CUDA is
a new native environment: record it and recompile **both** sides, retaining the
old native images. It cannot stand in for the pinned SDK in the offline audit.
Source-interleaved dumps additionally need original DST source paths mounted;
keep source file hashes and the retained commands. Do not edit binary paths.

#### 2. Checks available immediately on the H20 host

These HBT4 producer-audit commands apply to the recorded HBT4 audit checkout,
not a later production-modified checkout. Its source audit deliberately refuses
the new selector-retirement producer. Preserve that refusal; use the new
shared-selection receipt for its fresh comparisons. Set the following absolute paths for the receiving
machine. The run directory must not exist; `mkdir` fails instead of overwriting
an earlier result. Set `HBT_CUDA_ROOT` to the authenticated offline toolkit.

```sh
set -eu
export HBT_REVIEW_ROOT=/srv/open64/hbt-review/artifacts/review
export HBT_CUDA_ROOT=/srv/open64/hbt-review/cuda/toolkit
export HBT_RUN_ROOT=/srv/open64/hbt-runs/qualification-001
mkdir -p "$(dirname "$HBT_RUN_ROOT")"
mkdir "$HBT_RUN_ROOT"
export HBT4_RECEIPT="$HBT_REVIEW_ROOT/ai-optimization/h20-bf16/hbt4/sha256-1ee36f63b0f2ab9264c86af4a5700023a723e13373a66e1f0481731acad173ed"
export HBT4_COMPLETION="$HBT_REVIEW_ROOT/ai-optimization/h20-bf16/hbt4/completion/sha256-f6dde99018669eed62b918283b8531889149d534b83011b4436ae95ccf37314e"
PYTHONPATH="$PWD/osprey/be/vho/tests" python3 -B - <<'PYTHON'
import os
from pathlib import Path
from hbt0_baseline import audit_receipt, read_json, sha256
from hbt4_offline_closure import require
primary, completion = (Path(os.environ[n]) for n in ('HBT4_RECEIPT', 'HBT4_COMPLETION'))
primary_pin = '57fa93a1424c6a20937485983c129dba58d743d4dd0333058882d42258e3bd7d'
completion_pin = '20b31bc0a1559320701a66fe9b942028b9580ab2ac39e3be485c88626fb26b13'
audit_receipt(primary, primary_pin)
audit_receipt(completion, completion_pin)
done = read_json(completion / 'report.json')
require(done['primary_sha256'] == sha256(primary / 'report.json') and
        done['primary_manifest_sha256'] == primary_pin, 'HBT4 receipt join changed')
require(done['commit'] == 'f5ec6dc10917e4d68a7d2afba613e97dcd09f934' and
        done['committed_sources_match_retained_snapshot'] is True and
        done['final_path_replay']['status'] == 'passed', 'HBT4 commit/replay binding changed')
print('Both HBT4 complete inventories and commit/replay binding verified')
PYTHON
git rev-parse HEAD > "$HBT_RUN_ROOT/checkout.txt"
git status --porcelain > "$HBT_RUN_ROOT/worktree.txt"
python3 -B -m unittest discover -s osprey/be/vho/tests -p 'test_hbt*.py'
python3 -B osprey/be/vho/tests/hbt4_offline_closure.py \
  --review-root "$HBT_REVIEW_ROOT" --repo "$PWD" \
  --supplement "$HBT4_RECEIPT" --cuda-root "$HBT_CUDA_ROOT" \
  --output "$HBT_RUN_ROOT/offline-audit.json"
nvidia-smi -L > "$HBT_RUN_ROOT/devices.txt"
nvidia-smi -q > "$HBT_RUN_ROOT/device-query.txt"
"$HBT_CUDA_ROOT/bin/nvcc" --version > "$HBT_RUN_ROOT/nvcc.txt"
compute-sanitizer --version > "$HBT_RUN_ROOT/sanitizer-version.txt"
compute-sanitizer --help > "$HBT_RUN_ROOT/sanitizer-help.txt"
```

Expected offline outcome: 65 tests pass; audit status `HBT4_OFFLINE_COMPLETE`,
195 unique `offline_execution_preserved` rows and zero blockers. Dirty or
production-changed source, missing receipt/tool or wrong hashes require triage.
This audit validates the recorded producers; it does not probe GPU execution.
The actual Linux/toolkit probes and CUDA Driver eligibility must be recorded
again by the hardware adapter. Name/UUID, SM90a compatibility, actual limits,
96GB variant and full-device/MIG state must agree with the admitted target.
Do not infer H20 eligibility from SM90 alone. `h20_141gb` requires separate
compiler/target admission for this BF16 catalog; F32 H4 coverage is insufficient.

A paired native-compile smoke check is also available now. This four-slot
checkpoint-off case has the exact same selected B/T on both compiler sides.
The commands compile frozen emitted CUDA, never a hand-rewritten kernel.

```sh
set -eu
export HBT_PAIR="$HBT4_RECEIPT/fallback-native-v2/no-checkpoint-07"
for side in a b; do
  mkdir "$HBT_RUN_ROOT/native-$side"
  "$HBT_CUDA_ROOT/bin/nvcc" -std=c++11 -arch=sm_90a \
    --fmad=false --ftz=false -I"$PWD/osprey/be/whirl2c" \
    -cubin -Xptxas=-v "$HBT_PAIR/$side/selected.cu" \
    -o "$HBT_RUN_ROOT/native-$side/selected.cubin" \
    > "$HBT_RUN_ROOT/native-$side/build.log" 2>&1
  "$HBT_CUDA_ROOT/bin/cuobjdump" --dump-resource-usage \
    "$HBT_RUN_ROOT/native-$side/selected.cubin" \
    > "$HBT_RUN_ROOT/native-$side/resources.log"
done
cmp "$HBT_RUN_ROOT/native-a/selected.cubin" "$HBT_RUN_ROOT/native-b/selected.cubin"
```

A compile pass still provides no GPU correctness, descriptor or timing evidence.
Retain raw differences if native bytes differ; do not normalize them to pass.
Inspect `selected.T`, `selected.cu` and `host-contract.json` in each original
side: BF16 A/B/C with explicit FP32 accumulation, entry `ai_matmul_bf16`, grid
16x16x1, block 160x1x1, four slots and 65,536 dynamic shared bytes. The native
static allocation is additional. Both four-byte-aligned and two-byte-aligned
output paths are required; a mock trace cannot validate either on hardware.
This smoke case uses scalar stores; the separate packed-store cases and both
branches of their alignment dispatch remain mandatory in the full hardware run.

#### 3. Unfinished implementation and hardware gates

Complete these in order. Keep individual statuses; blocked or missing work is
`INCOMPLETE`/`UNAVAILABLE`, wrong execution or corruption is `FAIL`.

| Work item | Implementation or H20 action | Required evidence / exit |
| --- | --- | --- |
| HBT5-A: BF16 package/runner/receiver adaptation | Implemented and CPU-tested in `hbt5_{contract,runner,return,worker}.py`; see the adapter document. Reuses existing GS1 backend injection, physical lease, Q7 children/sanitizers/archive reader and H7 Driver. Combined/HTTP catalog integration remains separate. | Freeze the complete actual compiler-produced packet, numerical references and measurement policy; check-only launches nothing. Adapter tests do not qualify hardware. |
| HBT5-B: actual host ABI and device admission | Load frozen cubin/entry; query function registers, static/local bytes, maximum threads and occupancy. Allocate original BF16 buffers; encode real A/B tensor maps, upload/align descriptors, set required dynamic-shared opt-in and launch the recorded grid/block on one owned stream. | Actual device UUID/variant/partition, limits, native attributes and descriptor arguments/bytes. Match selected strides/swizzle/slots, native static plus dynamic allocation, at least one resident CTA and recorded completion-before-download/release. Mock `hbt0_host_contract.cxx` is not a GPU host launcher. |
| HBT5-C: independent correctness | Freeze data and approved numerical rules before candidate execution. Exercise pilot 128x128x144 and 1024 cubed, original/admitted selections and checkpoint-off predecessors, SIMT/defaults, packed/scalar stores at both alignments, repeated launches, changed inputs, nonuniform/cancellation and authorized exceptional inputs. | Output bytes, input/guard hashes and independent reference results per side/case. Strict SIMT and experimentally accepted WGMMA keep distinct arithmetic contracts. Same A/B output alone is insufficient if both are wrong; do not invent an allclose tolerance. |
| HBT5-D: sanitizers | Run memcheck, racecheck, initcheck and synccheck as separate bounded real-GPU children over the admitted matrix. Reuse `mla_q7_common.sanitizer_flags()` and `check_sanitizer()` including bulk/proxy/shared instrumentation. | Actual same-cubin/case/alignment child census, clean summaries and no warnings/errors/missing instrumentation. No timing after a missing or failed mandatory sanitizer gate. |
| HBT5-E: paired timing | Freeze reviewed timing/regression policy first. Remeasure baseline and integrated candidate on the same leased GPU, rotating A/B order. Keep event and synchronized host-wall batches separate and unprofiled; validate final outputs outside timing. | Per-case raw samples, warmup/repetition/cache rules, setup/load/encoding costs separately, clocks/power/thermal/sharing observations, estimates and uncertainty. Missing/unstable measurements remain inconclusive; old PR #282 times are not a denominator. |
| HBT5-F: independent import and retention | Implemented as the HBT5 GS1 workload delegate and `hbt5_return.py`; authenticate raw data without executing returned code. Existing combined/HTTP catalog delegation is separate. Use existing owned child cleanup and partial result collection even on failure. | CPU corruption/refusal tests are available. Actual returns still require independent operator provenance and a new no-replace content-addressed receipt with raw data, checksums, source, commands and human report; reopen it before indexing. |
| HBT5-G: calibration/automatic selection, later | Obtain physical profile evidence, separately evaluate held-out admitted shapes, rank agreement, prediction error and finite-catalog selector regret. Review MMA6 controls and same-contract fallback before enabling selection. | New reviewed model/control receipts and numerical permission. Preserve-source, SIMT defaults and shadow-only ranking stay in force until this gate is explicitly delivered; a fast forced recipe does not close it. |

The hardware case manifest must map all 195 HBT4 rows. Not every compiler refusal
row has a kernel to launch: retain its exact diagnostic/no-output check and map
its role explicitly. Execute every applicable native case plus both alignments;
report duplicate execution-class joins with their original request identities.
Do not shrink coverage to the one native smoke case above. Record resource
failures against actual hardware without rewriting mock profiles as queried.
A physical-profile rebind is a new experiment, not the frozen-baseline proof.

For HBT5-E the measurement plan proposes 30 paired blocks after declared warmup,
a 95% interval and a 5% practical regression limit. Those remain **proposals**,
not an approved HBT5 GPU threshold. Freeze sample count, warmup, maximum runtime,
noise floor, interval/multiple-case method and practical limits in a reviewed
protocol before measuring. A claim of no material regression needs every case's
upper uncertainty bound within its approved limit; overlapping/absent evidence
is inconclusive. Compiler CPU/elapsed/RSS limits of 1.10/1.10/1.05 do not apply to
GPU latency. Profiling is optional, separate and never replaces unprofiled data.

#### 4. H20 return package and completion decision

Return the complete source packet ID, actual checkout/runner/oracle identities,
per-case baseline/candidate selected B/T/CUDA/PTX/cubin/resource/launch joins,
device/toolkit/driver and environment queries, real descriptor/setup/completion
records, output/guard/reference data, all sanitizer logs, raw paired wall/event
samples and frozen protocol. Include failures/timeouts, command exits, coverage
counts and a concise report listing every unfinished gate. Use the implemented
HBT5 GS1 workload delegate and data-only receiver. The existing combined/HTTP
F32 catalog still cannot accept an invented BF16 profile name; integrating that
catalog is separate from this offline adapter work.

Fresh hardware qualification and historical authentication remain independent.
A new successful H20 run does not recover/authenticate the missing historical
PR #282 jobs, calibrate synthetic H3 rates or enable automatic selection. Mark only
the specific native correctness/sanitizer/resource/timing gates actually proven.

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
