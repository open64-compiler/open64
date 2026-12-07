# HBT3 typed BF16 shadow model

HBT3 adds a runtime-only VHO adapter for the implemented BF16 SIMT and Hopper
WGMMA recipes. It leaves source precision, explicit alternative-order acceptance,
SIMT defaults, forced selection and binary WHIRL unchanged. The controlling
milestone is `doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md`.

## Scope and invocation

The driver supplies one verified `common.matmul.v4` source in its active PU at
O3. `VHO_DSL_bf16_gemm_shadow()` runs under the existing AI optimization trace
option and `TP_WOPT2/AI_OPT_TRACE_FLAG`. O0–O2 do not enumerate. An imported
`h20_96gb` / `sm_90a` context binds the supported catalog; a target spelling alone
does not create rates, precision permission or allocation evidence.

A forced WGMMA request explores its typed SIMT companion and the fourteen
implemented large-shape recipes through the same HBT2 P7/P8/compute/P9 joins.
Pilot requests retain the existing K16 fallback; equivalent aliases reuse one
estimate. A default or refused WGMMA request explores only typed SIMT. The
forced plan is passed unchanged to device materialization after this observer.
No ranking result is consumed by selection, lowering, host launch or emission.

The existing `DSL_H3_SEARCH` owns all proposal, per-source and request estimate,
retained-memory, scratch and monotonic deadline limits. A budget-only setup
supplies no physical timing model. Without an imported H3 owner, the single-PU
BF16 driver path uses limits of 32 per source, 64 per request, 16 MiB retained
plus reserved working space within that total, and one second. Every attempted
lookup, including a hit, consumes a proposal (at most sixteen times the request
estimate limit). One pending POD ticket excludes other estimation work. Failed
estimates remain charged. No native construction, WN/ST/TY allocation, GPU
execution, callback or per-candidate compiler subprocess occurs during search.
The driver owns scope and lifetime; this service never visits another PU.

## Typed work and resource interpretation

For CTA BM x BN, atom 64 x A x 16, panel Q, K panels P=K/Q and
G=(BM/64)*(BN/A) math groups, the model counts G*K/16 MMA issues and G*P
fence/commit/wait-zero groups per CTA. Tensor work uses BF16 operands and explicit
FP32 accumulation; strict SIMT counts separate multiply/add and widening work.
Internal implementation precision remains unknown, with no source conversion.

TMA issues `(BM/64+BN/64)*P` transactions, not two for every tile. There are P
ready epochs, 128*G*P participating thread waits, 4*G*P warp wait entries and
three initializer proxy/release-fence instructions. Cooperative TMA has P+1 CTA
joins. Producer rings have two CTA joins, 2*S barrier inits and invalidations,
max(P-S,0) reuse waits and 4*P release votes, including the final S generations.
MMA completion does not substitute for all-reader release. Startup, following
panels and final waited math groups are reported separately; there is no extra
drain transfer. Poll retries are covered only by an explicit abstract wait
service, never a presumed single instruction.

Descriptor constructions/advances count participating scalar requests. Register
initialization includes the producer's unused accumulator slots. Register
copyouts are distinct from the array baseline's private reads/writes. The latter
include initial writes and final reads, giving 8*BM*BN*(P+1) bytes per CTA.
Strict SIMT also reports its source volatile product/accumulator requests.
These logical accesses are not inferred native spills or HBM transactions.
Packed output counts both the aligned pair path and scalar fallback; an unknown
alignment encloses both, with the larger nominal estimate. The pair conversion
service includes NaN repair. No alignment probability or zero-NaN assumption is
introduced.

Full allocation is an explicit caller assumption: complete math/producer RF,
native static shared padding and explicit spill reads/writes. Accumulator floors
and logical shared fit are insufficient. Missing allocation leaves occupancy and
cost unavailable. Known synthetic zero spills are a labeled assumption, never
native evidence. Shared occupancy uses static plus dynamic bytes once; it does
not add the logical alignment reserve again. Existing register/shared quanta and
occupancy services determine full and tail residency rounds.

## Conditional costs and objectives

Version 1 describes a **serialized synthetic service scenario**, not calibrated
GPU time or a physical upper bound. A legal reference execution initializes and
publishes state, issues one panel, waits ready, completes its math/results and
joins/releases before reuse, then drains/invalidates. Slot depth changes live
storage and protocol work; it earns no speculative overlap credit. More resident
CTAs share one per-SM engine; they do not multiply its throughput. Device-byte
service is charged once per residency round, while per-SM work uses the most
loaded SM in the declared uniform assignment. Uneven SIMT column tails retain
counts with unknown cost until an appropriate assignment model exists.

Rates and durations use distinct corners: rate upper produces duration lower;
duration lower remains duration lower. All sums/products reserve the unknown
sentinel and reject overflow atomically. Tensor, scalar, widening, source-local,
register-request, descriptor/address, synchronization and output services stay
separate. Typed result/global latency fields mean additional dependency gaps
after separately charged service. An input must not include that service again.
Aggregate prologue/preparation services cover remaining loop/control work.
Neither requested-byte division nor this serialization certifies cache/HBM
traffic, latency hiding, native scheduling, correctness or performance.

The three independent availability bits describe:

- Kernel: device/shared/compute/issue/dependency/preparation/protocol/epilogue.
- Warm invocation: kernel plus one launch and completion, requiring explicit
  prebound buffers/maps and immutable resident-input reuse.
- Setup-inclusive: kernel plus one launch/completion, three buffers (five with
  two tensor-map uploads), map encoding when applicable, input/descriptor upload,
  output download and release. Cold setup may be known when warm reuse is not.

Host allocation/map services include required function dynamic-SMEM opt-in,
stream/event/runtime initialization and map-setup ordering in their declared
boundary; completion includes necessary event/synchronization obligations.
Transfer duration per byte includes its call overhead for the modeled size.
The caller supplies an authenticated tensor-map ABI size (128 bytes in the
pinned CUDA 13 offline fixture); no map ABI size or setup timing is inferred
from a target. These are conditional boundary assumptions, not claims about a
particular external host runner. Missing host service disables only objectives
that need it. Component ledgers reconcile all known objective totals.

Production currently supplies unknown services and unknown full allocation.
Trace output therefore prints exact work, unavailable costs, shadow-only ranking
and `GPU_timing=unknown`. The synthetic unit-test scenarios exercise complete
estimation without being promoted into production defaults. H3 nanoseconds are
never reinterpreted as synthetic cycles.

## Comparison, caching and failure

The cache binds the complete source values/types/owner/node/lifetime/precision,
explicit acceptance, context/toolchain/resource identity, canonical geometry,
schedule, every model interval and allocation assumption. Diagnostic request
aliases are excluded only after full fixed-plan revalidation. Cache entries are
bounded versioned POD records; incomplete results retain unavailable bits.
Owner-bound size-checked tickets publish exactly once; a refusal cannot become a
zero-cost cache hit. Per-source usage is shared across physical and typed APIs.

Ranking compares a single objective with complete source/numerical/context,
scenario, resource and boundary assumptions. Known bits require coherent cycles,
synthetic provenance, positive scenario/residency and known valid occupancy.
Unknown contenders block a bounded winner. Unproved infeasibility cannot remove
a contender. Nominal ties use the lowest stable catalog ordinal; a bounded
winner requires the complete catalog and strict envelope separation. All
winners are diagnostic only. Budget exhaustion and malformed/overflow inputs
preserve source and forced execution; failed analyzer outputs remain unchanged.

## Validation and remaining boundaries

The HBT3 evidence retains independently derived literal recipe/event counts,
synthetic component and range tests, resource/unknown/overflow/rank/cache/budget
negatives, and live-PU catalog snapshots proving no source/table/control changes.
Frozen HBT0 comparisons, native compilation and host checks establish offline
parity only. Compiler-cost gates retain every paired sample and exact image
comparison. Per-file compliance and the final immutable receipt accompany the
local milestone. No H20 execution or historical GPU timing is authenticated.

HBT4 still owns final candidate closure; HBT5 owns hardware qualification.
Asynchronous overlap or a calibrated latency-hiding model requires a separately
reviewed event scheduler and evidence. This milestone grants neither automatic
BF16 conversion nor performance selection.
