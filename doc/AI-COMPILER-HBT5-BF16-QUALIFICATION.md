# HBT5 BF16 qualification adapter

Status: implemented test adapter and offline contract tests; **GPU qualification
pending**. No H20 endpoint is allocated. Nothing here enables automatic compiler
execution, changes ranking, calibrates a model, or claims a GPU result.

This is the bounded BF16 workload adapter for the
[host/target protocol](HOST-TARGET-COMPILER-DEVELOPMENT-PROTOCOL.md) and the
[HBT5 handoff](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md#hbt5-h20-verification-handoff).
The compiler owner supplies complete selected shared plans and exact frozen
parity evidence. These scripts consume those artifacts; they neither rerun an
old selector nor generate a replacement CUDA algorithm.

## Ownership and reuse

| File under `osprey/be/vho/tests/` | Responsibility |
| --- | --- |
| `hbt5_contract.py` | Full packet inventory, source/precision/host/oracle joins, bounded protocol and independent numerical/statistical checks |
| `hbt5_runner.py` | Fixed-cubin Driver invocation, guarded BF16 storage, actual resources/maps/completion, sanitizer children and paired timing |
| `hbt5_return.py` | Closed-data collection and independent return review; no execution of returned code |
| `hbt5_worker.py` | Packet preparation and the existing GS1 `Worker(backend=...)` delegation interface |
| `hbt5_contract_test.py` | Explicitly synthetic, CPU-only positive and negative contracts |

The adapter reuses `gpu_test_worker_state.Store` and `gpu_test_worker.Worker`
for persistent jobs, idempotency, non-expiring physical leases, process gates,
cancellation, recovery, quarantine and publication. Use **one existing store
for the GPU host**, including other strategies. It reuses Q7 `run_step` for
owned child-group cleanup, H7/Q7 Driver context/stream/event services, Q7
sanitizer capability and summary checks, suite snapshots, and Q7 `Archive` for
safe streaming return authentication. Existing service source bytes are copied
unchanged into each prepared packet and covered by its manifest.

The combined v1/v2 catalog and HTTP service currently recognize their existing
Q7/H7 roles. This change does not edit them. Use the existing GS1 backend
extension interface below; adding BF16 to the combined/HTTP catalog is a
separate owner change. No SSH client, second queue, remote server, or second
lease database is added. The ordinary GS1 CLI still owns submit/status/cancel
and device registration; the HBT5 companion owns only explicit HBT5 run/recover.

## Frozen input contract

The compiler/evidence owner prepares a fresh input directory with `hbt5.json`
and an ordinary `SHA256SUMS` covering every other file. Hold the manifest digest
independently before preparing a packet. Each file reference is exactly
`{"path": "safe/relative/name", "sha256": "<64 lowercase hex>"}`. Files must be
nonempty, regular and listed. Symlinks, additions, duplicate/unsafe paths,
nonfinite JSON and ambiguous keys are refused. The schema is
`open64.hbt5.bf16.packet.v1`; the test fixture is an executable schema example,
with fake native bytes explicitly unsuitable for a GPU.

Required top-level data:

- `gpu_device: "h20_96gb"`; full `source_commit` and `baseline_commit`;
  `source_snapshot` and `producer_receipt` file references. A different H20
  variant needs separate admission. SM90 alone is insufficient.
- `automatic_promotion: false`, `search_invocations: 0` and `runner_sha256`.
  Preparation sets the last field from the actual installed runner and retains
  the unmodified input metadata and manifest as `input-hbt5.json` and
  `input-SHA256SUMS`. All four adapter files and the copied services are checked
  against the packet before runner dispatch.
- `protected_inventory`, a file containing the externally frozen protected row
  ID list; `coverage`, exactly one row per ID. An `execute` row maps to a named
  case and carries `offline_evidence`; a `refusal` row has `case_id: null` and
  carries the actual offline diagnostic/no-output evidence. Every native case
  must be mapped. Duplicate execution classes keep every original request ID.
- `cases`, the complete finite native catalog. This adapter verifies the
  supplied inventory; the receiving reviewer must authenticate it against the
  immutable HBT4 inventory/receipt. A reduced packet qualifies only its declared
  finite scope and cannot close the full HBT5 matrix. No count is inferred from
  fresh outputs. The existing 195 HBT4 roles and later admitted additions remain
  the compiler owner's inventory authority.
- `target_runtime`: initially `null` while hardware is absent. Before execution,
  freeze `driver_sha256` and `sanitizer_sha256` from the actual target's installed
  Driver library and Compute Sanitizer. This creates a new packet ID. Null pins
  allow CPU checks but refuse GPU workflow execution before its first child.

Each case has a safe `id`, `m/n/k`, common `source_B` and `source_T`, and exact
precision `{storage: bf16, operand: bf16, accumulator: f32, result: bf16,
conversion: rne}`. `sides.baseline` and `sides.candidate` each contain:

- `artifacts`: `selected_B`, `selected_T`, `cuda`, `ptx`, `cubin`,
  `host_contract`, and `plan`, each independently hashed. Both frozen sides
  need their exact native products and host identity, even when source/native
  bytes happen to match. No native compilation occurs on the execution target.
- `host`, exactly matching the referenced host-contract JSON: `abi`, `entry`,
  three-dimensional `grid`, `threads`, `dynamic_shared_bytes`, `maps`,
  `source_precision`, and `arithmetic`. Supported arithmetic is `ordered-f32`
  or explicitly permitted `reassociate-f32`; the latter additionally requires
  `reassociate_permission: true`. The importer is a structural boundary, not a
  substitute for compiler-side source/precision/freshness verification.
  Exact one-thread serial SIMT launches are admitted, including O0-O2 defaults;
  supported thread counts are 1/32/64/128/160/256/512, never guessed from a label.

The pointer ABI is `bf16-pointers-v1`, arguments A/B/C, no tensor maps. The TMA
ABI is `bf16-tma-device-pointers-v1`, arguments A/B/C/mapA/mapB, all device
pointers. Maps are BF16 rank 2, noninterleaved, 128-byte swizzled, no L2
promotion, ordinary OOB fill, unit element strides, box `[64,64]`;
A dimensions `[K,M]`, stride `[2*K]`; B dimensions `[N,K]`, stride `[2*N]`.
The bounded adapter rejects other map layouts instead of guessing them.
The producer must export/adapt its selected host metadata to this explicit
contract without inferring layout from a recipe name or journal.

Every case has at least two distinct input variants (`id`, BF16 `a` and `b`
file references). Each variant has `references.baseline/candidate` and an
`oracle_provenance` reference. The provenance binds the two input hashes,
precision, independent oracle implementation bytes and both complete reference
rules. A rule binds its `arithmetic`, expected `output` and either `bf16-bits`
or `bf16-vs-f64` with explicit reviewed finite nonnegative `atol/rtol`.
There is no invented tolerance. Exact comparison preserves signed zero and
NaN bits; the explicitly approved FP64 comparison preserves signed-zero and
nonfinite classes. The receiving host recomputes comparisons against its held
reference bytes; candidate-side pass flags and A/B agreement are insufficient.
Generating/reviewing independent reference data is an input prerequisite, not
a kernel implementation supplied by this adapter.

Freeze pilot/large, original/admitted/checkpoint-off/default classes, scalar
and packed stores, nonuniform/cancellation/authorized exceptional inputs in
this catalog as required by HBT5. Every variant runs twice, on both sides, at
both C pointer residues modulo four (0 and 2). The runner changes inputs between
variants; A/B data remain immutable during each invocation.

## Native execution and evidence boundaries

The real Linux x86-64 Driver must observe H20 name, full-device/MIG-disabled
state, capacity, capability and UUID, matching the existing GS1 physical lease
and `CUDA_VISIBLE_DEVICES`. The adapter checks the loaded Driver bytes and
frozen sanitizer bytes. The existing worker supplies read-only idle-device
preflight/finalization; it cannot exclude outside system users or establish
system-wide MPS isolation. The receiving operator must review that environment.

Before allocation, query function registers, static/local bytes, maximum
threads, PTX/binary version; opt in the selected dynamic shared bytes; query
active CTAs with that exact dynamic size. Static plus dynamic must fit actual
opt-in capacity and at least one CTA must reside. Observed local bytes are
reported, never converted into a no-spill/full-register claim. Same-cubin
resources must agree across all lanes.

TMA maps use aligned 128-byte opaque objects encoded with the Driver, uploaded
to aligned device storage and passed by device pointer. Return their raw bytes,
input addresses and encoding fields. No opaque descriptor is decoded by the
receiver. Consumer stream completion precedes every download and retirement;
TMA readiness alone does not authorize release. Return raw output and guard
files, input hashes, actual argument order, native resources, setup duration
and before/after raw `nvidia-smi -q` observations. All selected source/native
and host bindings remain in the packet/record.
Every invocation is downloaded and checked; byte-identical output/guard blobs
share content-addressed files, with every invocation record retained. Metadata
is bounded to 16,000 timing and 4,000 correctness invocations per packet; larger
experiments require explicitly separated frozen packets, not omitted cases.

CUDA ABI constants and map alignment were checked against the official
[CUDA 13.0 tensor-map API](https://docs.nvidia.com/cuda/archive/13.0.0/cuda-driver-api/group__CUDA__TENSOR__MEMORY.html)
and [Driver types](https://docs.nvidia.com/cuda/archive/13.0.0/cuda-driver-api/group__CUDA__TYPES.html).
An incompatible API or missing capability refuses the run; these reference
checks are not a substitute for target validation.

Correctness precedes separate memcheck/racecheck/initcheck/synccheck children
over the identical native/variant/alignment/repeat matrix. Existing Q7 helpers
require bulk/proxy/shared instrumentation and clean summaries. The timing
child independently checks its completed predecessor gates; missing/failed
sanitizers deny timing. Each child has bounded owned cleanup; an unproven drain
remains GS1 quarantine, never successful release inferred from elapsed time.

## Reviewed measurement protocol

`policy` must contain `reviewed: true`, a named `reviewer`, finite `pairs`
(balanced even count), `warmup`, `repetitions`, `bootstrap`,
`step_timeout_seconds`, `confidence`, `max_regression`,
`max_relative_interval`, `cache: "warm-resident-inputs"` and
`interval: "paired-ratio-mean-bootstrap-bonferroni-v1"`. No values are approved
by this document or filled from an HBT3 synthetic rate. Freeze them before
candidate observations; absent approval blocks packet admission.

Timing covers each case's first frozen input variant and both output
alignments. Every pair rotates baseline/candidate then candidate/baseline.
Wall batches include enqueue through stream completion and contain no CUDA
event recording. Separate device batches use stream events and retain their
own samples. Reset/poison, independent output checks and transfers occur
outside timing; every measured batch is checked afterward. Raw samples are
per-invocation microseconds (batch duration divided by frozen repetitions).
Module load/allocation/map/upload setup is recorded separately. No profiling,
cache-flush inference, overlap estimate, search or adaptive sample exclusion.

The receiver recomputes paired candidate/baseline duration ratios, their mean
and a deterministic seed-zero paired bootstrap percentile interval with
Bonferroni tails over all case/alignment/boundary comparisons. This is the
declared finite measurement method, not a distribution-free confidence proof.
Intervals wider than the reviewed relative-width budget or crossing the
regression threshold remain inconclusive. A claim of no material regression
requires every upper bound within the reviewed limit. Any demonstrated
regression fails. This evidence does not calibrate H3 rates, prove held-out
selector regret, or authorize automatic promotion.

## Runnable handoff

Run the offline tests now, without CUDA or an endpoint:

```sh
python3 -B osprey/be/vho/tests/hbt5_contract_test.py -v
```

After the compiler owner supplies reviewed frozen native/oracle inputs:

```sh
python3 -B osprey/be/vho/tests/hbt5_worker.py prepare \
  --input /absolute/frozen-bf16-inputs --input-sha256 HELD_INPUT_MANIFEST_SHA256 \
  --output /absolute/new-hbt5-packet
```

Record the printed packet and source-archive hashes independently. Transfer
using the existing authenticated/manual service, verify before registration,
and retain the old input/packet/attempt. On the receiving host, CPU-only check:

```sh
python3 -B /absolute/new-hbt5-packet/tools/hbt5_runner.py \
  --packet /absolute/new-hbt5-packet --expected-sha256 HELD_PACKET_SHA256 \
  --output /absolute/new-check-only-run --check-only
```

This needs no GPU/store and launches no tool probes. Its return is INCOMPLETE.
For future target execution, first freeze actual target runtime hashes and
reissue/review the packet. Register into the existing GS1 store:

```sh
python3 -B osprey/be/vho/tests/hbt5_worker.py register \
  --store /absolute/existing-gs1-store --packet /absolute/new-hbt5-packet \
  --packet-sha256 HELD_PACKET_SHA256 --archive /absolute/new-hbt5-packet.tar.gz \
  --archive-sha256 HELD_SOURCE_ARCHIVE_SHA256
```

Use the existing `gpu_test_worker.py --store ... register-gpu/submit/status`
CLI and v1 typed job request. `profile` remains `combined` for GS1 request
compatibility, not a claim that the old combined catalog includes BF16.
Set packet ID, `mode: qualify`, target physical UUID, samples equal frozen
`pairs`, warmup equal frozen `warmup`, profiling off, timeline false, retry
lineage and a finite execution timeout. The HBT5 companion consumes only an
explicit HBT5 job, leaving unrelated queued strategies alone:

```sh
python3 -B osprey/be/vho/tests/hbt5_worker.py run-once \
  --store /absolute/existing-gs1-store --job-id job_HELD_ID \
  --sanitizer /absolute/pinned/compute-sanitizer
```

It delegates supervision to GS1, automatically collects a closed success or
partial return, and retains `Open64_GPU_Test_results.tar.gz` plus its checksum.
`run-once --recover` uses the existing GS1 recovery path without retrying GPU
execution. Do not run this command until a target is authorized and available.

On the independent receiving host use trusted adapter code, not returned code:

```sh
python3 -B osprey/be/vho/tests/hbt5_return.py review \
  --packet /absolute/held-source-packet --expected-sha256 HELD_PACKET_SHA256 \
  --archive /absolute/returned.tar.gz --archive-sha256 HELD_RETURN_SHA256 \
  --output /absolute/new-independent-review
```

The receiver authenticates all tar members before consuming data and never
extracts/imports returned scripts. Raw numerical outputs are checked with a
second bounded streaming pass. Source packet/native substitution, duplicate or
missing invocations, wrong UUID/precision/host/map/argument/resource joins,
unclean diagnostics and malformed or unrotated timing fail closed. Partial,
failed and unavailable returns remain returnable.

Without independent execution provenance the result is INCOMPLETE, even when
all raw gates are internally consistent. Optional `--provenance` is a separate
operator-controlled JSON, held outside the returned archive, binding
`packet_sha256`, `archive_sha256`, `job_id`, compact Driver `gpu_uuid`,
`runner_sha256`, named `operator`, `reviewed_execution: true`, and
`environment_reviewed: true`. It is a trusted operator attestation, not a
cryptographic signature or a self-authenticating remote pass flag. Review GS1
job/lease/drain/environment records before issuing it. The target-local worker
does not issue this record and thus cannot certify its own physical execution.

Exit codes retain GS1 receiver meanings: 0 PASS_REPORTED, 1 FAIL, 2 INCOMPLETE,
3 INVALID. Every result has `automatic_promotion: false` and unqualified model
calibration. PASS_REPORTED covers only the supplied finite raw gates and trusted
provenance, not full HBT5/MMA6 automatic-selection acceptance.

## Retention and remaining gates

Tests retain their synthetic fixtures and subprocess logs under a printed
temporary family. Do not publish them as hardware receipts. Accepted real
evidence must use the [immutable retention policy](REVIEW-ARTIFACT-RETENTION-POLICY.md):
new content-addressed receipt under the primary `artifacts/review`, all raw
inputs/returns/source/commands/reports/checksums, no-replace publication and
independent final-path reopen before indexing. These scripts never overwrite
an existing source packet, return or review directory and do not mutate durable
receipts or indexes. Expensive producers are not rerun for adapter-only changes.

Still pending: actual compiler-owned complete-catalog export and immutable
inventory authentication; approved real numerical/timing policies and owners;
target runtime pins; real H20 resources/correctness/sanitizers/paired timings;
independent operator provenance and durable accepted return; separate physical
model calibration, held-out ranking/regret and MMA6 promotion review. Until
those gates close, preserve-source/SIMT defaults and automatic ranking remain
unchanged and disabled by their compiler owners.
