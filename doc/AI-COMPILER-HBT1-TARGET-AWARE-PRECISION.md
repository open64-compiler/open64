# HBT1 target-aware precision and BF16 candidate joins

December 6, 2026. HBT1 is complete for the offline scope of the
[integration plan](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md).
HBT2 forced-request routing and HBT3 shadow costs remain open. Source precision,
SIMT defaults, existing explicit execution and binary WHIRL compatibility are
preserved. Historical GPU authentication, GPU arithmetic/race qualification and
timing remain unverified. No automatic selection or new option is introduced.

## Implementation boundary

VHO's `dsl_compute_realization.{h,cxx}` now exposes a detached precision snapshot
and a separate version-two BF16 join API alongside the unchanged MMA1/version-
one interface. Existing numerical, profile, tile, representation, movement,
resource, protocol and fallback records retain their layouts. The new records
are backend-owned runtime data, never mapped-image rows.

`DSL_precision_contract_resolve()` preserves explicit source/input/product/
partial/outer/result formats, permissions and evidence. It defaults omitted
source floating precision to FP32, omitted operands/results to the resolved
source format and unbound arithmetic/state to FP32. An FP64 source retains FP64
arithmetic when those fields are omitted, rather than acquiring an implicit
narrowing. Explicit F16/BF16/FP64 state recipes remain explicit. Unsupported
formats, unknown permission bits, inconsistent evidence and unauthorized lossy
conversions reject before publishing the caller-owned output.

The snapshot retains declared and effective contracts, acceptance and generation.
`DSL_precision_contract_equal()` compares every semantic field, including
permissions/evidence and omitted-versus-explicit state, without pointer/padding
identity. Internal precision bits/evidence stay unknown. TF32 has a distinct
proposed compute-precision label, not a new storage MTYPE; this BF16 API rejects
it. F64=7 extends runtime vocabulary only; existing format IDs are preserved.

Gatekeeper-backed `common.matmul.v4` source capture resolves its explicit
BF16/FP32/BF16 contract before target consultation. The driver-owned handoff
rechecks the snapshot before creating symbols or WNs. Only an existing explicit
experimental request supplies the historical alternative-order acceptance;
sm_90/sm_90a capability cannot supply permission.

`DSL_compute_bf16_realization_verify()` binds the existing realization to exact
h20_96gb/sm_90a identity, immutable profile/revision, toolchain floors, O3,
source/plan/value lineage, numerical acceptance 4 and generation. Instruction
geometry precedes outer-tile checks. Movement, fragment ownership/register
floors, panel layout, live slots, producer release and output conversion/guard
must form an implemented combination. Count-sized arrays reject before reads;
static extents must admit the existing same-contract typed-SIMT fallback.
Rejection mutates no input and produces no apparently valid report.

This is structural admission, not alias/fragment-bit proof, native allocation,
spill-free certification or event-graph/progress proof. Existing materializer
verifiers retain those responsibilities. Logical shared reservations remain
distinct from native alignment padding and actual static-plus-dynamic usage.
The existing version-one shadow model is not broadened to BF16 output or new
geometries; unavailable timing remains explicit and cannot become a scalar rate.

## Finite supported catalog

The fourteen large-case schedules below retain the existing 1024x1024x1024
restriction for register/panel/TMA experiments. The additional 128x128x144 pilot
fixture admits only the original cooperative K16 atom; its advanced requests
retain their prior fallback. This is not a Cartesian product.

| Large-case schedule | CTA MxN | Atom MxNxK | Panel K | Threads | Slots | Store bits |
| --- | --- | --- | --- | --- | --- | --- |
| Array fragment, cooperative | 64x64 | 64x64x16 | 16 | 128 | 1 | 16 |
| Register fragment, cooperative | 64x64 | 64x64x16 | 16 | 128 | 1 | 16 |
| Register fragment, cooperative K64 | 64x64 | 64x64x16 | 64 | 128 | 1 | 16 |
| Two-slot TMA, scalar or packed | 64x64 | 64x64x16 | 64 | 128 | 2 | 16 or 32 |
| Producer warp, scalar or packed | 64x64 | 64x64x16 | 64 | 160 | 2, 3 or 4 | 16 or 32 |
| Native wide atom | 64x128 | 64x128x16 | 64 | 128 | 2 | 16 |
| Wider output strip | 128x64 | 64x64x16 | 64 | 256 | 2 | 16 |
| Wider output tile | 128x128 | 64x64x16 | 64 | 512 | 2 | 16 |

Packed stores require the existing four-byte runtime guard with scalar BF16
fallback for two-byte alignment. Global operand alignment, shared base alignment
and swizzle are separate. Producer release may not alias operand readiness,
MMA issue/completion, result read or all-reader reuse. Slot/protocol rows record
requirements only; copy readiness does not establish MMA completion.

Production forced selection still uses the existing decision journal and
materializers. HBT2 will construct and route the fixed complete candidate through
shared P7/P8/P9; HBT1 does not enable search, change winners or allocate native IR
during exploration. O0-O2 retain serial lowering; O3 retains typed SIMT by default.

## Validation and evidence

The immutable receipt is `artifacts/review/ai-optimization/h20-bf16/hbt1/sha256-dd4da7bb2a2c4ac9f38b0b954c59bbf28ec2e76ef740d8b406e635dafb85eee5`, relative to the primary checkout.
Its `report.json`, `compliance-review.md`, exact source snapshots, binary/trace
corpora, raw diffs, build/native logs and compiler-cost observations are retained
with a strict complete-file SHA256SUMS inventory. Existing HBT0 pins and their
single CUDA timestamp-comment exclusion remain unchanged.

| Boundary | Result |
| --- | --- |
| New production contract APIs | 15 complete fixtures (14 large schedules plus pilot), 756 malformed joins, precision/default/identity tests, exact-target/policy negatives, guard-page count preflight and fallback extent bound pass. |
| Protected execution | Both pinned 33-case lineages reproduce exact B/T, PTX, whole cubin, resources/SASS, requests and selection. Admitted host-contract descriptors match. Only the frozen first CUDA timestamp comment differs. |
| Driver/defaults | 48 strict, O-level, target, unknown/resource, malformed, conflict and atomic-failure boundaries; 12 matched-input default/strict/lower-level comparisons pass. |
| Typed numerical baseline | 18 F16/BF16 cases, 88 host/backend runs and 65,536 widening patterns per format pass. |
| Existing WGMMA | 10 cases, 20 offline native kernels and 40 host runs pass. |
| Existing pipeline | 20 cases, 40 offline native kernels, 80 host runs, 1,100 negatives, 2,474 mutations, 210 source mutations and 660 model corners pass; GPU arithmetic/timing remain unknown. |
| Generic compatibility | Complete lowering suite publishes/reopens its terminal B; FHE semantic conversion, miniature publication checkpoint and backend symbol/link closure pass. |
| F32 and compiler cost | Final frozen 40-case paired protocol passes with CPU ratio 1.000091, elapsed ratio 1.001054 and peak-RSS ratio 1.000860. Seven samples per side plus warmups are retained, with no discarded observations. All 1,056 paired B comparisons, including representative F32 joint/default/H4/budget/legacy cases, are exact. |

The compiler-cost limits remain 1.10 CPU/elapsed, 1.05 peak RSS and 0.05 maximum
relative MAD. The first passing window predates final read-only count/extent guards and is
retained separately. The next full window was inconclusive after a synchronized
baseline/candidate slowdown exceeded the noise limit. One complete quiet repeat
was declared before measurement, with identical policy, no discarded samples
and no retry of a valid ratio failure. That repeat qualifies; every earlier
observation remains retained. These are compiler measurements, not GPU latency
or universal performance guarantees.

Fresh linking also exposed omitted existing objects in two standalone test
families. Test-local dependencies now match their production owners. The old
lowering fixture's shared-program census failure reproduces with the frozen
HBT0 lowerer/header. Independent fixtures now begin fresh programs; terminal
publication seals repaired descriptors after shape negatives. Full program
verification and negative cases remain enabled. No production builder change is
included. Failed attempts and diagnostic variants are retained and distinguished
from the final accepted corpus.

HBT0's authenticated caller/epilogue evidence is inherited only where exact
selected code, native resources and host descriptors match. No production BF16
host-launch PU is invented: external caller obligations remain as documented in
[HBT0 closure](AI-COMPILER-HBT0-OFFLINE-CLOSURE.md). HBT2-HBT4 still require their
own implementation and integrated gates; HBT5 requires applicable hardware.
