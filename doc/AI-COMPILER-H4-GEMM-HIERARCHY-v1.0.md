# H4 GEMM memory-hierarchy implementation v1.0

H4 extends the admitted scalar F32 GEMM path using [H2 facts](AI-COMPILER-H2-OWNED-MOVEMENT-FACTS-v1.0.md), [H3 costing](AI-COMPILER-H3-MOVEMENT-COSTING-v1.0.md) and immutable H20 device/resource/execution/budget profiles. The original v1.0 roadmap called GEMM H5; v1.3/v1.4 and the current workstream call it H4. This specification uses the current name without rewriting historical milestones.

The main addition is B operand retention across each thread's output rows. Existing persistent accumulators, A reuse across output columns, cooperative shared transport, compact/XOR or padded shared layouts and exact two-slot TMA remain in their owning materializers. H4 chooses among those existing mechanisms and two new staged scalar-retention siblings. It does not implement an MMA dtype change, new hardware instruction, deeper TMA pipeline, persistent CTA scheduling, packing or a general canonical-LNO GEMM route.

## Admission and scope

`-O3 -DSL:gemm_hierarchy=on` is an explicit opt-in. It additionally requires joint GEMM search, native CUDA WHIRL output, H20 96/141 admission, an imported pinned H3 supplement and owned H2 A/B layout/unique-alias/reuse/lifetime facts. Independently generated legacy CUDA output is excluded from H4 selection; the selected WHIRL image is authoritative. Missing prerequisites retain the existing admitted planner and fallback. O0/O1/O2 do not run H4. Scope is one active PU/site, never an IPA traversal. Existing F32 numerical and source/shape/effect permissions remain mandatory.

The new runtime-only fetch flag `DSL_FETCH_PLAN_FLAG_RETAIN_B` changes no mapped-image row or runtime ABI. An owning control enables at most S1R and T2R after the historical S1/D/T2 catalog. Direct demand remains the unchanged fallback. Retention requires TM>1 and 1<=TN<=32, a complete resource ledger and a supported staged transport. Unsupported layouts/TMA tails still refuse through existing admission.

## Detached work and resource model

For one CTA, let P=ceil(K/BK)*BK and T=(BM/TM)*(BN/TN). Existing A hoisting loads T*TM*P shared F32 values. The original B consumer loads T*TM*TN*P values; retained B loads T*TN*P. Thus B shared reads fall by TM when the same ownership map is compared. Shared-copy writes are (BM+BN)*P F32 values and ordered compute remains 2*BM*BN*P scalar operations. These are padded execution/request envelopes, not actual inactive global loads or modified H2 source ledgers. Ragged cooperative copies retain their guards and shared zero fill.

Both baseline and retained staged candidates use this same H4 count adapter. H3 pays shared reads/writes and associated issue work separately from global transport and arithmetic. No global request reduction is invented for shared B retention. Direct candidates retain their existing sector/work projection. H2 useful/source bytes, cache assumptions and actual-spill unknowns stay unchanged.

The retained recipe conservatively adds TN F32 register reservations beyond the existing consumer envelope. Imported rounded RF allocation, shared allocation, visible SMs, CTA limits, coverage and finite queues can make it lose despite fewer loads. This reservation is not an actual ptxas register count or spill-free proof. H3's explicit spill scenario remains required. Physical inputs and lower/upper scenarios remain estimates; no new overlap discount or bandwidth multiplier is introduced.

## Two-phase selection and fixed application

The complete joint catalog is bounded by 96 records (at most the historical 16 tiles times five recipes). H3 site/request estimate, proposal, detached-memory and cooperative deadline limits are shared with other strategies/PUs. The reserved 8 MiB transient-work allowance and deadline are checked before expanding the H4 catalog; insufficient work allowance leaves the historical catalog in place. Missing or budget-incomplete comparison retains the historical winner; new retained siblings never enter legacy cycle profitability. Ordinal ties remain deterministic. Candidate exploration constructs no WN/ST/TY or device PU and performs no probing, compilation, reference execution, timing or profiling. Actual source facts are captured before exploration and freshly compared before application; native symbol/type counts are also checked around search.

The winner is reconstructed once in the existing disposable fetch analysis. Fresh H2 source and H3 model/profile/budget, geometry/layout/consumer identity and ns score are validated before staging. At the driver handoff the copied source proof, current device/model and fixed recipe/score are revalidated without restoring or traversing the completed source PU. Only that fixed winner enters device-WHIRL construction; revalidation performs no alternative search and spends no new search budget. Failed source/model/specification/resource checks preserve existing refusal/fallback behavior and publish no valid partial CUDA image.

The selected materializer prefixes each q step with TN loads into explicit scalar F32 symbols, then reuses those symbols across the existing ascending i/output folds. The j updates are statically expanded so a private indexed B array cannot masquerade as register retention. Each output retains ascending K multiply/add operations and the existing accumulator lifetime. Source aliases/effects must already be ruled out before hoisting. Shared publication, TMA wait, all-consumer release, refill and drain remain unchanged. Device construction occurs in the driver-owned fresh PU, so no active source analysis is reused after mutation; existing source-lowering invalidation/publication stays in its owner.

## Explanations and validation

`-DSL:cuda_tma_interleave_a_rows=on` admits a second row assignment for the
exact H20 FP32 `64×64×16` TMA tile when all H4 prerequisites hold. The
experiment defaults off. Both candidates retain B in four scalar registers
per thread, use the same compact tensor maps, and preserve the two-slot
copy sequence and each output's ascending K fold. Ragged tiles and the
synchronous fallback keep their original assignments.

For thread row group `g = tid / 16` and private row index `i = 0..7`,
the new mapping assigns row `g + 8*i` in both the shared A load and the C
store. The two half-warps therefore read adjacent rows at each step. With a
16-word row stride, their broadcasts use different banks. The existing bank
model counts the new addresses, and the sector model counts the resulting C
stores. When the existing H3 cost ties the otherwise identical compact
retained TMA candidate, selection prefers fewer modeled A-load conflicts.
Incomplete H3 estimation falls back through the existing planner.

The row assignment is a runtime-only tile flag with its own fixed-recipe
identity. The driver-owned device builder applies the selected map to three
existing I4 address expressions after B retention, then checks the pipeline
order. That builder leaves the source PU and all mapped-image formats
unchanged. `whirl2c -cuda` prints the resulting trees and the generated
ownership comment. With the hierarchy checkpoint enabled,
`PREFIX.rows.pu-N.before.B` and `PREFIX.rows.pu-N.after.B` bracket the
address-only rewrite in the same device PU. The host uses the existing TMA
ABI. Compare its source counters and unprofiled launch-to-completion wall
time against the contiguous retained TMA plan.

The selected owner builds a WHIRL COMMENT describing dimensions, ownership, persistent accumulation, retained or original B consumer, shared/TMA stage order, numerical policy, selected model and estimated cost. `whirl2c` prints that node without selecting an algorithm. The PREOPT COMMENT workaround remains unchanged. Distinct `-ft` paths protect source-interleaved native `.T` evidence during CUDA emission.

Qualification uses the actual pure production counter with an independently enumerated load/arithmetic oracle and malformed/overflow cases; native resource/ranking and source-isolation checks; both H20 identities; baseline/retained shared and TMA realizations, ragged edges and multiple slot generations; real WHIRL-derived host execution against ordered references; finite-budget, O-level, missing-proof/model, register-pressure, stale handoff and unchanged-default fallback checks. The optional `-DSL:gemm_hierarchy_checkpoint=PREFIX` retains immediate `PREFIX.pu-N.before.B` and `.after.B` around the selected retention transform in the same fresh device PU, using the existing isolated child-writer protocol. Genuine before/after `.B`, independent `-st -src` `.T`, complete raw diffs, original source inventory and producer/option hashes are retained immutably. GPU race checking, actual resource allocation, timing/profiling and model calibration remain H0/H7; no speedup or global-optimum claim follows from host checks.

Primary owner, successor, independent reviewer and approving lead remain TBD. AOT serving selection and OpenCTI remain deferred. Later GEMM slices may extend reviewed tile/depth/compute recipes under their own legality, model and materialization contracts.

Downstream CUDA/PTX compilation may already recover some operand reuse. The counted reduction describes the selected WHIRL/CUDA recipe before later optimization, not a measured reduction in hardware loads. Final ISA inspection, actual register/spill reporting and separate H20 measurements must establish the realized benefit.

## H20 BF16 Tensor Core tuning plan

December 5 integration amendment: the [target-aware precision design](AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md)
and [HBT0-HBT5 queue](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md)
now govern connecting the qualified BF16 recipes to multi-step P7/P8/P9.
Preserve source precision and explicit-request execution. Authenticate/freeze
baseline evidence before implementation; require device-image and host/launch
parity for offline closure. New ranking remains shadow-only until separate
hardware/MMA6 acceptance. The starting-point account below describes the
historical bring-up; the tracker records completed measurements.

See the [H20 GEMM tuning tracker](AI-COMPILER-H20-GEMM-TUNING-TRACKER.md) for
the NVIDIA requirements, milestone checklists, and measured results.

The first tuning milestone is a compiler-generated BF16 GEMM on H20 for
`M=128, N=128, K=144` and `M=N=K=1024`. Both take dense, row-major BF16 inputs
and accumulate in FP32. The Python result and production benchmark output are
BF16, rounded once at the store. Retain an FP32-output qualification fixture
to exercise the existing native lowering before adding the BF16 store.

### Verified starting point

PyTorch 2.4.1 captures both fixtures as one `aten.matmul.default`. Both
formals and the result are BF16. The Linux `openpy` build at `a95228bd` fails
at both `-O0` and `-O3` with `failed to intern tensor type`, before publishing
WHIRL. `Open64_DSC_Dtype_To_TY` has no BF16 mapping. The static Python and
native matmul contracts also require FP32.
[Native bridge](../osprey/torch2whirl/python/native/open64_dsc_native_bridge.cxx) ·
[Python expression contract](../osprey/torch2whirl/python/open64_dsc/tensor_contract.py) ·
[Native type verifier](../osprey/common/com/dsl_shape.cxx)

The backend already has typed SIMT, cooperative WGMMA and two-slot delivery.
The Hopper lowerers are explicit active-PU APIs exercised by native fixtures.
They use BF16 U2 input carriers, FP32 outputs and `m64n64k16` atoms on `sm_90a`.
The normal CUDA driver has no call site for these lowerers. The prior native
fixture evidence covers host behavior and assembly. GPU correctness and
timing for Open64 BF16 are open.
[MMA3 typed SIMT](AI-COMPILER-MMA3-TYPED-SIMT-BASELINE.md) ·
[MMA4-H cooperative WGMMA](AI-COMPILER-MMA4-H-HOPPER-LOWERING.md) ·
[MMA5-H two-slot delivery](AI-COMPILER-MMA5-H-HOPPER-PIPELINE.md)

An FP32 `openpy -O3` control for `h20_96gb` produced mapped CUDA WHIRL with
`sm_90`. The same command with `sm_90a` reproduced `DSL_GPU_DEVICE-003`.
[Named target resolver](../osprey/common/targ_info/access/dsl_memory_hierarchy.cxx)

### Step 1 — get the two BF16 GEMMs running

1. **Bring up the typed path.** Intern `bfloat16` using the existing U2
   storage carrier and preserve BF16 in TensorDescriptorIR. Specify a
   versioned BF16 case of the existing logical `common.matmul` operator,
   with rank two, static matching K, BF16 operands/result and FP32
   accumulation. Validate it at frontend capture, C++ construction and
   gatekeeper reopen. Reuse MMA3's BF16 widening and ordered FP32 reference
   arithmetic. Give `-O0` a serial semantic lowering. Reuse the verified
   typed SIMT kernel as the opt-out and unqualified-target path at `-O3`,
   with the same explicit BF16 store as the Tensor Core path. Preserve the
   mapped-image layout, ELF sections, opcode and type encodings and existing
   operator versions. Check backward reads of existing FP32 WHIRL.
2. **Qualify the target and hook up the existing WGMMA lowerer.** Admit
   `h20_96gb` with `sm_90a` only through a qualified device, ISA and toolchain
   binding. Reuse the architecture and compute profile tables and import a
   resource snapshot from the allocated H20. Keep the named `sm_90` target
   available for the existing path. In the normal Linux `openpy -O3`
   CUDA-WHIRL flow, propose an opt-in `-DSL:gemm_compute=hopper_wgmma`.
   VHO checks the canonical typed GEMM and its storage, alias, resource and
   numerical proofs in the active PU. Require explicit acceptance of ISA
   reduction order, contraction, rounding, subnormal and nonfinite behavior.
   Preserve the typed baseline on disabled, lower-level, unqualified or
   strict requests. Hand off immutable, owned source facts and the selected
   recipe. Revalidate them, build the typed fallback and bind the WGMMA
   request against the live symbols in the driver-owned device PU. Verify
   detached work before publication and invalidate affected analyses after
   successful mutation. `whirl2c` prints the selected WHIRL and its
   explanatory comments. The host consumes the same selected launch and
   storage contract.
3. **Qualify cooperative WGMMA before adding TMA.** Run the existing
   FP32-output fixture and then the BF16-output lane. Start with `64×64`
   output tiles, a 128-thread warpgroup and `K=16` per atom. The pilot has
   four output tiles and nine K steps. It needs no logical K padding. Its
   ninth step exercises the one-slot tail when the two-slot path is added.
   The large case has 256 output tiles and 64 K steps. Check the selected
   `.B` in a separate `ir_b2a -st -src` process, compile CUDA with
   `nvcc -arch=sm_90a`, and confirm Tensor Core instructions in the final
   device code. Run both shapes through OpenCTI. Validate every output
   against CPU references from the original BF16 operands, using exact
   dyadic fixtures plus cancellation, BF16 rounding ties, guard and tail
   cases. Use an FP64 reference and reviewed error bounds for general
   finite inputs. Qualify exceptional values against the accepted contract.
   Test wrong target, missing arithmetic permission, stale binding, resource
   refusal and `-O0`/`-O1`/`-O2` boundaries. Preserve the strict FP32 pilot.

### Steps 2 and 3 — measure the pipeline and tune selection

2. **Measure the delivery alternatives.** Compare cooperative WGMMA,
   two-slot cooperative and two-slot bulk TMA using the same BF16 output.
   Measure local-memory traffic and actual register allocation first. The
   existing WGMMA carrier can store its private fragment to local memory
   between steps or batches. If that dominates, qualify keeping accumulators
   in registers across K before increasing pipeline depth. Compare only
   implemented schedules. MMA5-H's current two-slot schedule batches work
   without cross-batch overlap.
3. **Drive tile and pipeline selection from the target description.** Reuse
   the existing occupancy and cost services. Use the exact ISA's atom
   shapes, warpgroup size, register and shared allocation granularity, TMA
   limits, and issue/throughput evidence. Bind visible SM count and accepted
   budgets to the actual H20 allocation. Job 45 observed 78 SMs. Score tile
   coverage and waves, the K tail, residency, resource use, delivery and
   epilogue cost. Use DeepGEMM's `64×16×64` pilot tile and `128×128×64`
   large tile as evidence for legal candidates to investigate. Turning
   either into an Open64 recipe requires validating its instruction shapes,
   descriptor layout, fragment mapping and launch geometry. Extend the
   existing joint ranking only after calibration and negative tests for
   incomplete target evidence.

Use a single OpenCTI run per candidate set with identical logical operands
and BF16 output. Report median warm wall time and CUDA event time over at
least 100 calls, plus Nsight kernel time, CTA geometry, register/spill counts,
Tensor Core activity and DRAM use. Measure operand repacking and host setup
separately from the resident-input comparison. In job 45, the BF16 wall-time
references were 16.95/37.45 µs for PyTorch and 21.34/43.10 µs for DeepGEMM,
in pilot/large order. DeepGEMM's BF16 kernel times were 3.04/22.66 µs. These
are comparison points for tuning. The first milestone is accepted on
correctness and confirmed WGMMA execution on H20.

Retain separate before/after `.B` images, `ir_b2a -st -src` traces and raw
diffs, the emitted CUDA, PTX/SASS, profile and option identities, OpenCTI
run results, and the checksummed review receipt. Include the source needed
for source interleave. Reuse the existing emitter and host measurement
infrastructure without adding backend shared-library dependencies.
