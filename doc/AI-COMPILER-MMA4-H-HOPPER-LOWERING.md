# MMA4-H: First Hopper WGMMA Lowering

## Bounded Contract

From merged MMA3 PR197 (`c5aec7b1`), add an explicitly requested, active-PU
VHO lowering service. The existing F32 planner and MMA3 typed SIMT remain the
default. No production option, automatic selection, target inference, timing
claim or library dependency is added. Minimum transformation level is O3;
lower levels and disabled requests preserve the caller's SIMT body/output.

Initial recipe: exact `sm_90a`, dense F16/BF16 U2 buffers, F32 output,
`m64n64k16` shared/shared WGMMA, one 128-thread warpgroup per CTA, no TMA,
swizzle, padding, split-K, fusion or epilogue conversion. M/N are multiples of
64 and K is a positive multiple of 16. Each CTA owns one 64x64 output tile.
Each K step cooperatively stages 2048 bytes per operand, makes generic writes
visible to the async proxy, synchronizes the CTA, executes one fully waited
atom, then joins all readers before shared-memory reuse. Excess X/Y blocks
return uniformly; wrong launch dimensions return uniformly before any output
or collective. Caller chooses the verified SIMT fallback before launch when
target, shape, acceptance or configured resources do not meet this recipe.

WGMMA is not equivalent to the strict MMA3 scalar rounding contract merely
because its accumulator is F32. Require the same accepted numerical ID,
F16/BF16 source/input and F32 product/partial/outer/output, reassociation
permission, and explicit acceptance of ISA reduction order, contraction,
rounding, subnormal and nonfinite behavior. No input narrowing is permitted.
These permissions are caller policy, not numerical certification. The MMA3
SIMT body implements a legal stronger ordered/separately-rounded alternative
within that accepted contract, and is verified before replacement.

## WHIRL Representation And Continuity

Reuse the standard `ASM_STMT`/`ASM_INPUT` representation, volatile and memory
clobber flags, ordinary U2 loads/stores, scalar loops, aligned shared symbols,
private F4 fragment array and explicit CTA barrier calls. No opcode, intrinsic
ID, node layout, mapped-image section or type encoding changes. The lowered
image is authoritative; `whirl2c` prints actual assembly operands and flags,
not a pattern-matched scalar-loop-to-MMA template or a new scheduling policy.
Review the specification's direct-kid/effect/continuous-lowering principles
and existing `clang2whirl` extended-assembly construction protocol. As in MMA3,
the checkout lacks `WHIRL.pdf`; the architectural baseline is the
[Open64 WHIRL specification](https://www.mcs.anl.gov/OpenAD/open64A.pdf).

A fully waited atom is one opaque *effectful assembly statement*, not an
asynchronous operation whose incomplete result escapes. Three ordinary input
kids reference the private 32-F4 fragment and the two shared allocations.
Its literal PTX loads fragment registers, constructs uniform descriptors,
executes `wgmma.fence`, `mma_async`, `commit_group`, `wait_group 0`, and only
then stores completed F32 fragments. The memory clobber protects fragment and
shared accesses at the C/WHIRL boundary; the enclosing CTA barrier joins all
asynchronous readers before slot reuse. A CTA barrier alone is not MMA done.
The constructor and postchecker validate actual instruction text, operands,
effects, packing, geometry, ownership, source positions and ordering.

No-swizzle K-major packing for each 64x16 operand, in U2 elements:
`(mn/8)*128 + (k/8)*64 + (mn%8)*8 + k%8`.
Descriptor LBO=128 bytes, SBO=256 bytes, base/swizzle/reserved bits zero;
start address is 16-byte aligned and encoded as `(shared_address >> 4)&16383`.
For B, the source row-major KxN buffer is explicitly repacked to this K-major
64x16 layout. The fragment's register `reg` in thread `tid` owns:
`row=(tid/32)*16+(tid%32)/4+((reg%4)/2)*8`,
`column=(reg/4)*8+(tid%4)*2+reg%2`.
All 4096 output coordinates have exactly one owner.

The conservative compound carrier deliberately materializes a private 128-byte
F32 fragment between atoms. NVIDIA's compiler currently places that array in
a 128-byte local stack frame; each atom's accumulator itself is 32 F32 PTX
registers. This is not a claim of register residency across K steps, absence
of local-memory traffic, or performance advantage over SIMT. Direct extended
asm copyout/tied-register fragments and pipelined scheduling are follow-on
optimization work, not inferred by the CUDA emitter.

## Target Evidence And Validation Boundary

### Register Fragment Trial for 1024³ BF16

The `gemm_compute=hopper_wgmma_register_accumulators` request uses the same
target and numerical admission as `hopper_wgmma`. The trial is scoped to
the active standalone BF16 GEMM PU at `-O3` on the exact `h20_96gb/sm_90a`
pair. It uses the verified static shape and canonical WGMMA recipe. The
ordinary `hopper_wgmma` option remains the array-fragment control.

VHO completes all three decisions before allocating the device PU and
materializing its WHIRL. Candidate selection checks the existing cooperative
plan and the exact trial shape. Profitability analysis records the number of
explicit fragment bytes the new recipe removes, the accumulator register
floor and the queried register budget. At `1024³` the recipe removes
2,097,152 bytes of explicit fragment accesses per CTA across 64 K steps.
The decision requires a legal candidate, resource evidence, and the
explicit trial request. The register floor cannot establish final occupancy
or predict latency. Automatic selection requires measured profitability.
The immutable, request-local `AI_WGMMA_DECISION 1` journal emits `CANDIDATE`,
`PROFITABILITY`, and `DECISION` rows in the backend log before materialization.
The journal is ordinary compiler state and adds no mapped-image fields.

The selected recipe uses 32 distinct F4 scalars, standard `ASM_CONSTRAINT`
outputs, numbered tied `ASM_INPUT` operands, and immediate F4 copyouts from
the ASM result pregs. Each step updates and carries the same scalars. The
verifier checks the actual ties, destinations, order, effects, and complete
body. `whirl2c -cuda` checks that each scalar input and immediate copyout
name the same destination, then emits the verified binding with `+f`. It
does not choose the binding. After the final wait, each scalar is rounded
at its original BF16 output coordinate. The tile, CTA shape, A/B packing,
proxy and register fences, commit, wait and CTA joins follow the same
cooperative plan. Launch requirements match the array recipe above.

The optional compute checkpoint saves the verified array body immediately
before the register replacement and the verified register body immediately
after it in the same device PU. A failed request publishes no final device
image. Regression checks cover rejected register bindings and changed
assembly ties and copyouts. Target evidence must show the absence of the
old fragment accesses and report any changes in physical register usage
and spills. H20 correctness and profiling qualify the trial independently.

### Spatial Locality for a K64 Panel

`gemm_compute=hopper_wgmma_spatial_locality` compares the same 1024³,
128-thread, 64×64 register kernel at K16 and K64. Its model follows LNO's
`Compute_Footprint` and `Cache_Model`: derive the address geometry and the
memory-level footprint, compare legal strip sizes and their loop overhead,
then pass the chosen size to a separate transformation. LNO's cache model
requires loop access vectors, dependence information and a cache hierarchy
owned by LNO. VHO gets the equivalent affine A, B and C access contracts
from the verified dense matmul descriptor and models explicit Hopper
shared-memory storage using the existing queried GPU resource service.

`AI_WGMMA_LOCALITY 1` records candidate eligibility, expenses and the
decision before device IR allocation. For K64 the live panel needs 16,384
bytes versus 4,096 for K16. There are 16 stage transitions versus 64. Both
request 262,144 logical operand bytes per CTA, keep 32 F4 values per thread,
and issue the same 64 BF16 atoms in ascending K order. The model requires
queried shared-memory capacity per CTA and per SM. This explicit experiment
uses this evidence as an admission gate. It makes no prediction of elapsed
time or physical occupancy. An ineligible candidate follows the preceding
admitted BF16 recipe, including the serial path below `-O3`.

Each warp reads consecutive source elements along K in A and along N in B.
The same K16 operand layout holds each disjoint slice. A single proxy fence
and CTA join publish the whole panel; four same-shape WGMMA operations in
one commit group update the tied F4 values. Wait zero completes that group,
then the CTA joins before overwriting the panel. The exact-shape restriction
removes partial panels and the existing BF16 epilogue stores each output once.
The verifier checks storage size and the actual ordered WHIRL body. This
uses the existing ASM, shared symbols and CUDA emitter. The mapped preimage
is the K16 register body in the same device PU.

For follow-on work, the prefetch successor can add an explicit startup,
steady-state producer/consumer schedule and drain to this plan. LNO groups
prefetch references by access geometry; the scheduling lineage is Monica
Lam's [1988 software-pipelining paper](https://suif.stanford.edu/papers/lam-sp.pdf).
The output-tile phase can use LNO's distinct read and write footprints as
its model while also charging CTA replication, register residency and
shared-memory limits. These decisions can compose in the same compilation
before a single rewrite. Benchmarking intermediate plans requires separate
compilations from the same input and matched H20 timing.

Pinned primary references: NVIDIA
[PTX 8.7 WGMMA](https://docs.nvidia.com/cuda/archive/12.8.1/parallel-thread-execution/index.html#asynchronous-warpgroup-level-matrix-instructions),
sections 9.7.15.5 (descriptors/fragments/arithmetic) and 9.7.15.7 (ordering),
and [CUTLASS v3.8.0 instruction bindings](https://github.com/NVIDIA/cutlass/blob/v3.8.0/include/cute/arch/mma_sm90_gmma.hpp).
These document capability; they are not evidence of Open64 GPU correctness.
Exact target compile checks, independent fragment/packing/protocol audits,
mapped before/after reopen, rejected/mutated bodies, unchanged default SIMT,
shared-consumer link checks and retained durable evidence are required.
Native GPU arithmetic, resource usage and timing remain explicit unknowns
unless actually measured on the required device. Host emulation validates
lowered geometry/packing/progress only, not ISA floating-point guarantees.

## Validated Local Boundary

| Gate | Result |
| --- | --- |
| Actual same-PU before/after artifacts | Ten F16/BF16 cases: atom, multiple output tiles, K=16/32/48/64, rectangular output, master simplifier on/off. Before is the verified MMA3 typed SIMT GRID body; after contains real volatile/memory-clobber assembly WNs, not scalar stand-ins. |
| Native target compilation | All twenty before/after CUDA sources compile to PTX and `sm_90a` cubin with NVIDIA CUDA 12.8.1, NVCC 12.8.93. Both formats reject `sm_90` in the real assembler, without publishing a partial cubin. |
| Assembler resource evidence | Ten WGMMA kernels report 58 or 64 registers, 4096 shared bytes, 128-byte local stack frame and zero spill stores/loads. These are compiler results, not measured native occupancy or performance. |
| Negative/invalidated source | 380 preflight rejections include disabled/default, O0/O1/O2, exact suffix/profile, dtype, all five ISA freedoms, acceptance identity, shape, physical alignment/storage, alias, resource and changed canonical-source checks. |
| Changed executable bodies | 160 body rejections include missing fence/commit/wait, changed descriptors/fragments/guards, removed volatile/memory effects, wrong pointer operands, changed call flags and shared WN children. Twenty stale-generation/evidence checks and ninety independent CUDA-source corruptions reject. |
| Geometry/protocol host checks | Forty final O0/O3 before/after runs compare actual emitted addressing/repacking/epilogues to independent original-buffer dense references. The test-only completed-atom substitution checks publication/completion/reuse phases, exact fragment coverage, immutable inputs, output canaries and wrong/excess launch guards. It does not simulate ISA numerical freedoms. |
| Preserved typed SIMT | All eighteen MMA3 configurations pass 88 execution runs, exhaustive 65536 encodings per format, adversarial numerical cases and existing malformed-body checks. |
| Default compatibility | Authenticate all 1790 files in the immutable MMA3 receipt. Fifteen fresh F32 and eighteen typed-SIMT configurations have 66 byte-identical full `ir_b2a -st -src` dumps, unchanged CUDA bodies except translator date, and unchanged F32 costs/selection/compute/shadow rows. Raw `.B` difference offsets are retained without normalization or byte-equality claims. |
| Reader compatibility | The MMA3 reader independently reopens four new before/after images, including the actual Hopper assembly carrier, with identical full dumps. |
| Other regressions | All 123 Python host tests pass. Existing MMA1 four-profile/276-negative inventory, MMA2 496-schedule/1488-corner oracle, scalar accumulation, syntax/operator-layout matrix and six-case miniature CKKS2C checkpoint pass. |
| Link boundary | Rebuild `be.so`, `be`, `lw_inline`, `whirl2c`, `ir_b2a` and native fixtures. Backend/shared consumer have no `DSL_Builder_*` or `Json::` symbols and no new shared-library dependencies. |

The source impact is bounded: VHO exposes the existing typed binding preflight
without changing its behavior, adds an otherwise uncalled explicit target
lowerer, and the CUDA printer fixes the existing input-only assembly protocol.
No FHE producer, transaction, image schema, generic gatekeeper or non-CUDA
assembly path changes. The conservative impact selector lists unknown MMA
paths; the focused native/syntax/link/checkpoint and immutable-default parity
evidence are the semantic resolution, not a full FHE model recertification.
The previously recorded MMA3 monolithic/isolated builder failures are not
claimed repaired or represented as passing here.

Review evidence includes actual `.B`, source-interleaved `.T`, before/after
diffs, WHIRL-derived `.cu`, native `.ptx`/`.cubin`, assembler diagnostics,
exact commands, all five phase reports, host-emulation sources/results and
the official checksummed CUDA redistribution archives. The reference diagram
was visually checked against the emitted 4096-element fragment bijection.
Only target assembly and host geometry/protocol are certified by these tests;
native GPU arithmetic, runtime launch/resource behavior and timing remain open.

## Durable Acceptance Record

Local implementation checkpoint: `4c85e0b21822c268ce256ce4d3fcd98b830b8a58`
on `codex/ai-mma4-h-wgmma`, from updated develop `c5aec7b1`. No push or PR.

Immutable primary receipt (2177 authenticated files):

`/Users/shinmingliu/open64/artifacts/review/ai-optimization/mma4-h/hopper-lowering/sha256-d38765a54c440687a17b56f8af5df968dce15ecae45c8ba61654e62fef050ac4/`

- [Acceptance summary](../artifacts/review/ai-optimization/mma4-h/hopper-lowering/sha256-d38765a54c440687a17b56f8af5df968dce15ecae45c8ba61654e62fef050ac4/summary.log)
- [F16 source-interleaved actual Hopper WHIRL](../artifacts/review/ai-optimization/mma4-h/hopper-lowering/sha256-d38765a54c440687a17b56f8af5df968dce15ecae45c8ba61654e62fef050ac4/acceptance/hopper/f16-atom/hopper.after.T)
- [BF16 multiple-tile before/after diff](../artifacts/review/ai-optimization/mma4-h/hopper-lowering/sha256-d38765a54c440687a17b56f8af5df968dce15ecae45c8ba61654e62fef050ac4/acceptance/hopper/bf16-multi/hopper.before-after.diff)
- [Actual native PTX](../artifacts/review/ai-optimization/mma4-h/hopper-lowering/sha256-d38765a54c440687a17b56f8af5df968dce15ecae45c8ba61654e62fef050ac4/acceptance/hopper/f16-atom/hopper.after.ptx)
- [Native assembler resource report](../artifacts/review/ai-optimization/mma4-h/hopper-lowering/sha256-d38765a54c440687a17b56f8af5df968dce15ecae45c8ba61654e62fef050ac4/acceptance/hopper/f16-atom/hopper.after.native-compile.log)
- [Five-phase review](../artifacts/review/ai-optimization/mma4-h/hopper-lowering/sha256-d38765a54c440687a17b56f8af5df968dce15ecae45c8ba61654e62fef050ac4/acceptance/hopper/bf16-multi/reports/optimization.log)
- [Unchanged default SIMT compatibility](../artifacts/review/ai-optimization/mma4-h/hopper-lowering/sha256-d38765a54c440687a17b56f8af5df968dce15ecae45c8ba61654e62fef050ac4/acceptance/compatibility/report.json)

Links resolve from the primary checkout. Implementation worktrees use the
absolute durable root above, never their temporary staging directory.
The actual trace shows volatile/memory-clobber `ASM_STMT`/three input kids,
`wgmma.fence`, `mma_async.m64n64k16.f32`, `commit_group`, `wait_group 0`, and
completed fragment stores before the CTA reuse join. These are executable
instructions in the lowered image, not inferred counts or comment markers.

Independent durable replay receipt:

`/Users/shinmingliu/open64/artifacts/review/ai-optimization/mma4-h/reopen/sha256-4424a2d1b17da0e861c103c49d853cbc011cea9e69b5c5591eab0d8db2110241/`

The replay authenticates all 2177 files, independently audits all ten Hopper
cases, reruns copied producers for both formats, and reopens four fresh
before/after images with identical full `-st -src` dumps and native traces.
It reconstructs CUDA offline from the three retained NVIDIA-checksummed
archives, recompiles four actual CUDA kernels to cubin, and executes four
host geometry/protocol checks. No original build directory or network is
needed. Reconstructed SDK/tool aliases are reproducible scratch state; the
small replay receipt retains its exact script, fresh images, traces, cubins,
diagnostics and numerical-model evidence. Both receipts are indexed under the
primary durable root. Native GPU arithmetic and timing remain unverified.
