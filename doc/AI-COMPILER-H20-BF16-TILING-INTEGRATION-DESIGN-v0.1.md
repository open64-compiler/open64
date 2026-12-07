# H20 BF16 integration into multi-step tiling v0.1

December 5, 2026. Status: design adopted for staged implementation; no compiler
change, option registration, new hardware qualification or automatic promotion
is delivered by this document. The [implementation queue](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md)
separates offline execution preservation from later H20 performance acceptance.

This amendment controls the H20 BF16 integration under the
[MMA compute design](AI-COMPILER-MMA-COMPUTE-REALIZATION-DESIGN-v0.1.md),
[common execution planning](AI-COMPILER-COMMON-EXECUTION-PLANNING.md),
[hardware/resource design](AI-COMPILER-HARDWARE-RESOURCE-AND-MEMORY-PLANNING-DESIGN-v0.2.md)
and [numerical contract](AI-COMPILER-NUMERICAL-ACCUMULATION-DESIGN-v0.1.md).
Historical milestones and their evidence keep their original scope.

## 1. Source precision and target-aware contracts

Preserve declared source types and arithmetic by default. FP32 is the portable
fallback for otherwise unspecified floating tensor precision; it does not
replace explicit BF16, FP16, FP64, quantized or other source contracts. Resolve
unspecified precision at ingestion/semantic admission and record it explicitly
before planning. No late target-dependent reinterpretation of an untyped value
is allowed. FP32 default reduction state applies only where the accepted
source/region contract has not already specified another recipe.

Selecting sm_90 or sm_90a changes available implementations, shapes and target
obligations. It grants no permission to narrow, reassociate or alter rounding,
contraction, subnormal or nonfinite behavior. Exact suffix/toolchain eligibility
is independent of source dtype and numerical acceptance. Neither ISA spelling
supplies an H20 board identity, partition, usable memory budget or calibration.
The currently qualified BF16 recipe targets h20_96gb/sm_90a; this amendment does
not grant it to generic sm_90, h20_141gb or another device.

Each complete candidate must bind the following distinct properties:

| Property | Required meaning |
| --- | --- |
| Semantic source dtype | Original values and arithmetic obligations; preserve the frontend's explicit type. |
| Storage representation | Encoding, element bytes, packing, scale format/granularity where relevant, layout and conversion lifetime. |
| Instruction operand precision | Exact realized BF16/FP16/TF32/FP8 or full-precision operands; distinct from memory carrier type. |
| Product/internal accumulation | Instruction-specific evidence for precision, rounding, contraction and partial state; unknown internal guarantees remain unknown. |
| Partial and outer state | Typed partial sums, promotion/merge order and complete reduction lifetime. |
| Result/output | Semantic result type, store encoding and explicit conversion/rounding. |
| Permission and acceptance | Source/region-authorized numerical alternatives plus applicable evidence; target support and low cost are insufficient. |
| Target and implementation | Exact atom, participants, descriptor/layout, toolkit/PTX, resource and completion requirements, materializer/verifier support. |

For example, FP32 storage with TF32 multiplication is a different numerical
realization from preserved FP32 arithmetic. BF16 input with FP32 accumulation
and a BF16 result is different again. An FP32 result alone proves neither
ordered FP32 arithmetic nor every internal accumulation guarantee. TF32 compute
precision need not become a new WHIRL storage MTYPE. Extend existing numerical,
compute-profile and representation contracts compatibly; do not replace their
established IDs or create a parallel precision registry.

A future named precision policy may admit exact alternative recipes, but must
be explicit, versioned, diagnosable and bound into plan/cache/freshness keys.
The resolved permissions and acceptance identity are part of the candidate;
compute selection never supplies missing permission. Proposed spellings in
older plans remain proposals. No target-native policy or simt/shadow/auto
option is registered here. Retain the same-contract typed fallback and the
original-source-precision path for any separately authorized narrowing.

## 2. Evidence from other toolchains

The following documentation/source review was performed December 5, 2026;
these are comparison contracts, not locally executed compiler experiments.

| Tool | Relevant distinction | Open64 consequence |
| --- | --- | --- |
| nvcc/CUDA | Architecture selects features; FP controls separately govern contraction/denormals/approximations. WMMA explicitly distinguishes BF16 operands, float accumulators and TF32 precision with float storage. | Preserve source types; resolve numerical permission separately from instruction eligibility. |
| Triton | tl.dot separates operand dtype, input_precision and accumulator/output dtype. Its NVIDIA API documentation defaults FP32 dot input precision to TF32; this is an API policy, not a retyping of buffers. | Record the effective precision policy explicitly; preserve-source remains our default. Triton's ieee setting does not certify our strict sequential fold. |
| Triton backend | Current source supplies architecture-dependent FP8 imprecise-accumulation defaults and maps numeric capability 90 to an architecture-specific assembler target. | Do not equate a frontend dtype or capability number with full numerical/target semantics; pin exact effective contracts. |
| cuBLAS library | Matrix A/B/C storage types are separate from computeType, including explicitly permitted fast TF32/BF16 modes. | Candidate compatibility includes arithmetic policy as well as buffer types. |

Primary references: [nvcc controls](https://docs.nvidia.com/cuda/cuda-compiler-driver-nvcc/index.html#use-fast-math-use-fast-math),
[CUDA alternate formats](https://docs.nvidia.com/cuda/archive/13.0.0/cuda-c-programming-guide/index.html#alternate-floating-point),
[Triton dot API](https://triton-lang.org/main/python-api/generated/triton.language.dot.html),
[Triton semantic implementation](https://github.com/triton-lang/triton/blob/main/python/triton/language/semantic.py),
[Triton NVIDIA backend](https://github.com/triton-lang/triton/blob/main/third_party/nvidia/backend/compiler.py)
and [cuBLAS compute types](https://docs.nvidia.com/cuda/cublas/#cublascomputetype-t).
Upstream main/documentation may change. Pin source revisions and toolchain
bytes before using them as implementation or validation evidence. None of
these comparisons admits TF32/FP8 lowering or new arithmetic in this milestone.

## 3. One complete tile, compute, movement and epilogue candidate

P7.0-P7.11 are projections of a jointly refined candidate, not irrevocable
successive selections. Instruction/fragment choice feeds outer tile geometry;
P8 movement, buffering and completion feed resource feasibility and P9 cost.

| Existing H20 decision | Shared planning responsibility |
| --- | --- |
| Output tile and coverage | P7.1/P7.5: CTA ownership, tails, grid coverage and waves. |
| K16/K64 operand panel | P7.3/P7.4: reduction scope and separate operand layouts. |
| Persistent FP32 fragments | P7.6/P7.7: thread ownership, registers and accumulator lifetime. |
| 64x64x16/64x128x16 atom | P7.10/P7.11: exact warpgroup participation and fragment mapping. |
| Cooperative or tensor-map delivery | P8: source accesses, descriptors, readiness and visibility. |
| Slot count and producer warp | P8 with P7.5: live panels, ready/release generations, progress and resources. |
| Scalar/packed BF16 stores | Epilogue: coverage, conversion, alignment guard and complete cost. |
| Winner and fallback | P9: complete legality, same-boundary cost, uncertainty and selected application. |

Enumerate only implemented compatible combinations; the recipe catalog is not
an unrestricted Cartesian product. Keep initially qualified dense/static/full-
tile scope and the existing shape restrictions. General tails, broader shapes,
F16 extensions, new targets and canonical-loop GEMM recognition require their
own acceptance. The pilot's K144 is divisible by the K16 atom but does not
thereby qualify a K64 delivery recipe. Preserve its current admitted paths.

Reuse DSL_COMPUTE_REALIZATION_RECORD to join semantic operation, tile/plan,
profile, numerical acceptance, representations, resources, protocol and
fallback. The current F32 tile admission, four-byte/scalar GEMM work adapters,
two-stage production joint search and old fixed FP32-output MMA5 analytical
model are implementation boundaries to extend, not valid BF16 substitutions.

Capture current PU facts once, enumerate bounded detached records, and select
or reconstruct only the fixed incumbent. Charge every proposal and estimate
to the existing request-wide budget/cache/deadline owner. No exploration
creates WN/ST/TY, device PUs, compiles kernels, runs correctness or measures a
GPU. Unknown/partial comparison preserves existing behavior; new candidates
must not leak into a legacy cost fallback when a budget expires.

Resource accounting includes persistent accumulators, epilogue/address/copy
and producer temporaries, threads/warps, A/B slots, barriers, padding and static/
dynamic shared reservations. Register floors are not actual allocation or
spill-free proof. Prove transfer-ready, proxy visibility, MMA issue/completion,
result access and all-reader release for every reused generation. Copy-ready
and a CTA barrier alone do not prove asynchronous MMA completion.

Cost adapters retain explicit units and provenance. Include typed Tensor Core
service, issue/dependence, operand preparation, movement, synchronization,
conversion/epilogue, coverage/residency and launch/setup. Do not reuse scalar
rates, double-count shared engines or assume overlap from slot count. Separate
warm kernel, warm invocation and setup-inclusive objectives. Unknown required
timing stays incomplete; measured rankings apply only to their original case,
profile and timing boundary. No runtime benchmarking is added to search.

## 4. Ownership and compatibility

VHO owns bounded semantic-GEMM characterization, legality, candidate generation,
cost/selection and selected materialization. The backend driver owns target
import, active PU lifetime, fresh device-PU construction handoff and publication.
LNO continues to own canonical-loop transformations and their dependence/DU/
alias services; moving this bounded path through LNO is not an integration
prerequisite or proof of general loop discovery. IPA alone expands PU scope.

Keep immutable hardware descriptions in common/targ_info/access and
nonpersistent planning records in their backend owners. Preserve .B layouts,
ELF sections, opcodes, type kinds, reader/writer contracts and existing native
signatures unless a separately reviewed compatible API change is necessary.
This work authorizes no new be.so dependency or frontend-library leakage.
Selected WHIRL is the executable authority; CUDA/PTX emitters print verified
selected semantics and explanations. Host launch consumes the same plan.

O0-O2 do not acquire this O3 hierarchy search. Preserve all existing default,
explicit-request, strict, unsupported-input and fallback/diagnostic behavior.
During offline integration, existing options resolve to the same recipe and
launch as before; newly computed rankings are diagnostic only. An explicit
experimental request retains its original experimental evidence scope.

## 5. Offline regression gates without H20

Freeze baseline develop e4f50f87c8c26331e730512e98fdafca120935cd before source
changes. Authenticate the PR #282 archives and their original H20 receipts.
The documented artifacts/review/ai/h4 directory was absent from the active
primary checkout during the December 5 inspection; locate/import and verify
the original bundle before claiming native identity with historical runs.
Other H20 receipts and a fresh offline rebuild are not replacements for that
missing lineage. Report unresolved absence as a retention/qualification gap.

December 6 authorization permits a separately named, pinned local offline
reconstruction from the same frozen source. Its [receipt and finite coverage](AI-COMPILER-HBT0-LOCAL-BASELINE.md)
can anchor new offline comparisons without asserting historical equivalence.
Keep original receipt pins unchanged and GPU authentication/timing unverified.
The local policy excludes only the reviewed first CUDA timestamp comment;
all WHIRL, PTX, whole-cubin and resource bytes remain exact. The subsequent
[HBT0 offline closure](AI-COMPILER-HBT0-OFFLINE-CLOSURE.md) completes the local
boundary, external caller-contract and noise-qualified compiler-cost gates.
The baseline emits no production BF16 host-launch PU: its recorded caller
obligations are checked by a compiled mock adapter. Real driver/opaque-map/GPU
qualification remains HBT5 work; HBT4 must validate the actual integration.

Protect both workloads (128x128x144 and 1024 cubed), existing explicit recipes
where admitted, O0-O3 typed defaults, strict/generic-target/resource refusals,
packed-store alignment fallback, and representative F32 joint-search cases.
Freeze source/input bytes, profile/model/permission identities, compiler and
CUDA tools, complete options/environment, selected plans, B/T/raw diffs, CUDA/
PTX/cubins, resource reports and launch/host descriptors. Record tested coverage;
finite corpus parity is not a universal performance guarantee.

First rebuild baseline twice with the same pinned tools and stable build paths.
Require repeatability before baseline-to-candidate comparison. Preserve every
raw file/diff. A reviewed allowlist may exclude only established non-executable
translation timestamps/debug paths or descriptive comments; never broadly
normalize instructions, native rows, IDs carrying semantics or load metadata.
Baseline replacement and allowlist changes are separate explicit reviews.

| Gate | Required equality or check |
| --- | --- |
| Selection | Same executed recipe, fallback/diagnostic and effective numerical policy under the same source/options/profile; new diagnostic alternatives cannot affect dispatch. |
| WHIRL/source | Reopen both B images independently with ir_b2a -st -src, preserving source mapping and raw T diff. Compare actual addressing, guards, arithmetic/conversions, loops, buffers and events. CUDA/PTX executable content must match. |
| Native device image | Prefer whole-cubin byte equality. Otherwise compare exact executable/load-relevant sections, constants, relocations, symbols/ABI, entry attributes and resource metadata; exclude only reviewed debug/incidental data. Matching disassembly text or register counts alone is insufficient. |
| Host and launch | Same kernel entry/ABI, grid/block, launch count/order, dynamic shared request, opt-in attributes, tensor-map encoding, setup/repacking/transfers, stream/event/synchronization and alignment dispatch; retain ordinary host product behavior. |
| Correctness/protocol | Existing independent numeric/conversion/addressing/guard tests and malformed/rollback/epoch/completion negatives pass. Host or mocked GPU work never certifies ISA arithmetic or races. |
| Comparator independence | Deliberate instruction, constant/resource, launch, selection and wait mutations are rejected; baseline, oracle and allowlist are protected from candidate-driven replacement. |
| Compiler cost | Shared budget/cache/deadline accounting remains enforced, with no native construction during search. Compare CPU/elapsed time and peak memory in a pinned repeated local protocol; investigate material degradation before closure. |

Pin CPU benchmark repetitions, noise handling and acceptance envelope in HBT0
before implementation; do not choose thresholds after observing the candidate.
A noisy result is inconclusive, not a pass. Additional shadow work must stay
bounded and not add runtime work. Missing CUDA tools makes the native gate
incomplete, even when source/WHIRL checks pass. A pinned Linux CUDA toolchain
can produce PTX/cubin without executing H20, but tool availability must be
verified rather than assumed on the development host.

Use these report dispositions per protected case:

- offline_execution_preserved: all selection/device/host gates pass with exact
  stated coverage and pinned environment; historical timing stays historical.
- hardware_requalification_required: any executable, launch, host setup or
  selected-plan difference remains; it blocks offline production acceptance.
- incomplete: missing archive, tools, unresolved repeatability, numerical/
  protocol failure or another unchecked mandatory gate blocks closure.

Execution preservation establishes absence of an integration-induced change to
the checked executed program under the recorded environment. It neither
measures fresh H20 latency nor proves unchanged performance for untested cases,
a different driver/toolchain, workload or environment. Preserve-source and
current dispatch stay in force; no automatic promotion follows from an offline
pass, model ranking or historical winner.

## 6. Later hardware acceptance and evidence

Changed kernels/selections require paired frozen-baseline/candidate runs on an
applicable H20, independent correctness and the relevant sanitizer matrix,
separate unprofiled CUDA-event and synchronized wall timing, setup reporting,
order rotation, raw samples and reviewed uncertainty/regression thresholds.
Include assembler resources, actual launch/binary identity and profile joins.
Automatic selection additionally needs held-out shape evidence, model/rank
error and selector-regret review under MMA6; a faster one-case kernel does not
close it. Existing explicit experiments keep their prior status until a new
contract or executable difference invalidates their scope.

Follow the [performance protocol](AI-COMPILER-PERFORMANCE-MEASUREMENT-PLAN-v0.1.md)
and [retention policy](REVIEW-ARTIFACT-RETENTION-POLICY.md). Reuse existing
report/build/remote receiver services after an applicability audit. Publish
new immutable receipts with commands, hashes, source, comparisons, checks and
file-by-file compliance; retain old receipts unchanged. Never copy old timings
into a new native-timing acceptance result. No new dashboard, benchmark engine,
public option or generic allocator is implied by this design.
