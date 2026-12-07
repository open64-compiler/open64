# Open64 GEMM Tuning on H20

Updated December 3, 2026

Linux `openpy` can generate CUDA that OpenCTI compiles, runs, and profiles on
H20. Use that path to bring up compiler-generated BF16 GEMM, then improve it
with measured comparisons. The first two workloads are `128×128×144` and
`1024×1024×1024` in M/N/K order. Both use dense row-major BF16 inputs, FP32
accumulation, and BF16 output. [H4 implementation plan](AI-COMPILER-H4-GEMM-HIERARCHY-v1.0.md#h20-bf16-tensor-core-tuning-plan)

The latest 1024³ trial kept the 64×64 cooperative TMA kernel and packed adjacent BF16 outputs. In job 62, packing reduced GPU time by 9.35%. In job 70, adding a dedicated two-slot producer saved 0.15% in GPU time and added 1.77% to synchronized wall time. [Timings and roofline measurements](AI-COMPILER-MMA5-H-HOPPER-PIPELINE.md#combining-the-producer-with-packed-bf16-stores)

Receipt paths below are relative to `artifacts/review/ai/h4/` in the checkout holding the OpenCTI evidence.

## Milestones

| Milestone | Status | Evidence required to close |
| --- | --- | --- |
| Open64-to-H20 measurement path | Verified | Job 45 passed all five lanes on both shapes and retained timings and six Nsight profiles. |
| 1. Open64 BF16 Tensor Core GEMM | Verified on H20 in OpenCTI job 48 | Both shapes passed. The retained cubins and GPU profiles confirm execution of the cooperative Tensor Core kernels. [BF16 measurements](#bf16-baseline-in-job-48) |
| 2. Accumulator residency and delivery | Verified register residency, K64 spatial locality, and two-slot tensor-map delivery on `1024³`. | Jobs 50, 57 and 59 retained paired correctness, wall-time and CUDA-event results. [Measured delivery trials](#three-step-1024-cubed-tuning) |
| 3. Architecture-driven tile selection | Three opt-in candidates measured on `1024³` in job 60. | The 64×64 TMA plan has the lowest median time. Compiler trace records resource feasibility and the cost of the alternatives. Automatic selection remains open. |

## Next integration milestone, 2026-12-05

The [target-aware precision design](AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md)
and [HBT0-HBT5 implementation queue](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md)
extend milestone 3 without changing the measured results above. Preserve explicit
source precision and existing defaults/experimental options. HBT0 first recovers
and authenticates the original archives: the documented primary ai/h4 root is
absent on this development host. No recovered evidence is claimed here.

Integrate fixed recipes into the joint hierarchy with exact device-image and
host/launch parity, then evaluate new rankings in shadow mode. HBT0-HBT4 remain
open and require no local H20 execution; missing native tools/evidence blocks
their applicable gates. HBT5/automatic promotion needs separate H20 qualification
and MMA6 review. Offline identity never becomes a fresh timing result or a
performance guarantee outside the protected cases and pinned environment.

## Milestone 1 BF16 Compiler and Hardware Requirements

### Starting Point

PyTorch captures each model as one `aten.matmul.default` with two BF16
operands and a BF16 result. Openpy at `a95228bd` exits at `-O0` and `-O3`
with `failed to intern tensor type`. The native bridge lacks a mapping
for `bfloat16`. The static Python and C++ matmul verifiers require FP32.
A separate FP32 control produced CUDA WHIRL for `h20_96gb` with `sm_90`.
Changing the target to `sm_90a` triggered `DSL_GPU_DEVICE-003`.
[Reproduced blockers and source locations](AI-COMPILER-H4-GEMM-HIERARCHY-v1.0.md#verified-starting-point)

### NVIDIA Requirements for the First Kernel

| Requirement | Open64 implementation and proof |
| --- | --- |
| BF16 WGMMA uses FP32 accumulators. The existing atom is `m64n64k16.f32.bf16.bf16`. The instruction requires PTX 8.0 or later and exact target `sm_90a`. | Bind the H20 device and toolchain to the existing BF16 compute profile. Build with `nvcc -arch=sm_90a`. Save target/toolkit IDs and inspect the resulting cubin. Test rejection of generic `sm_90` for this WGMMA recipe. [PTX WGMMA](https://docs.nvidia.com/cuda/archive/13.0.0/parallel-thread-execution/index.html#asynchronous-warpgroup-level-matrix-instructions) · [CUDA target compatibility](https://docs.nvidia.com/cuda/archive/13.0.0/cuda-c-programming-guide/index.html#ptx-compatibility) |
| WGMMA operates across four contiguous warps. Each participating lane must execute the same collective and take the same guarded path. | Launch one 128-thread warpgroup per CTA. Verify the block shape, uniform guards and one-writer mapping for all 4,096 outputs in a `64×64` tile. The atom assigns 32 FP32 accumulator elements to each thread. [PTX warpgroup and matrix fragments](https://docs.nvidia.com/cuda/archive/13.0.0/parallel-thread-execution/index.html#asynchronous-warpgroup-level-matrix-instructions) |
| A and B use uniform 64-bit shared-memory descriptors in the shared/shared form. The descriptor encodes the start address and byte offsets in 16-byte units. | Reuse the existing no-swizzle K-major packing. Stage a `64×16` A tile and a `16×64` B tile, for 4,096 bytes total. Verify 16-byte alignment and the existing recipe's 128-byte leading and 256-byte stride offsets against the actual shared addresses. Check the B repack from row-major K×N with asymmetric input data. [PTX matrix descriptor format](https://docs.nvidia.com/cuda/archive/13.0.0/parallel-thread-execution/index.html#asynchronous-warpgroup-level-matrix-instructions) · [Open64 packing and fragment mapping](AI-COMPILER-MMA4-H-HOPPER-LOWERING.md#whirl-representation-and-continuity) |
| Cooperative shared writes must be visible to the async proxy. WGMMA has separate ordering for register operands and completion. | In selected WHIRL, publish shared writes with `fence.proxy.async.shared::cta` and join the CTA. Fence the registers with `wgmma.fence`, issue and commit the MMA group, then use `wgmma.wait_group 0` before reading results. Join the CTA before reusing shared storage. Test missing waits, malformed descriptors, and divergent guards in the verifier. [PTX proxy and WGMMA ordering](https://docs.nvidia.com/cuda/archive/13.0.0/parallel-thread-execution/index.html#asynchronous-warpgroup-level-matrix-instructions) |
| NVIDIA leaves the BF16 WGMMA reduction order, internal rounding, and subnormal handling unspecified. The final FP32-to-BF16 conversion supports round-to-nearest-even. | Require the existing Open64 permissions for reduction order, contraction, rounding, subnormals, and nonfinite values. Keep ordered arithmetic for strict requests. Round the completed FP32 accumulator once at the BF16 store. Use `__float2bfloat16_rn` as a conversion oracle for ties, signed zeros, infinities, and NaNs. [PTX arithmetic](https://docs.nvidia.com/cuda/archive/13.0.0/parallel-thread-execution/index.html#asynchronous-warpgroup-level-matrix-instructions) · [CUDA BF16 conversion](https://docs.nvidia.com/cuda/archive/13.0.0/cuda-math-api/cuda_math_api/group__CUDA__MATH____BFLOAT16__MISC.html) |

The first cooperative kernel uses a `64×64` output tile and one WGMMA atom
per K step. The pilot needs 9 steps, with K indices 128–143 in the last
step. It needs no logical padding. With two slots it will exercise four
full batches followed by a one-slot batch.

| M×N×K | CTA grid X×Y | K steps per CTA | Dense BF16 A/B row strides |
| --- | ---: | ---: | ---: |
| 128×128×144 | 2×2 | 9 | 288 / 256 bytes |
| 1024×1024×1024 | 16×16 | 64 | 2,048 / 2,048 bytes |

### BF16 Milestone Sequence

Complete the checkpoints in order and attach the evidence before marking
each one complete. Steps 1.1–1.3 establish BF16 semantics independently of
Hopper. Step 1.4 introduces the named H20 `sm_90a` target in openpy.

- [x] **1.1 BF16 tensor type admission.** Add the native bridge mapping from
  `bfloat16` to the existing U2 storage carrier. Record BF16 as the semantic
  dtype in TensorDescriptorIR. **Exit check.** A focused BF16 input fixture
  passes native type construction and independently reopens from `.B` with
  the BF16 descriptor and a 16-bit carrier. Existing WHIRL files still
  reopen under the same mapped-image format.
  Mapped BF16 type trace (`bf16-matmul-frontend/sha256-3bda10c726e2f19c372e4a77815267e1620de314cdd8d478a3f67a521c33c6ca/1.1/bf16.T`)
- [x] **1.2 Typed BF16 matmul contract.** Admit dense rank-two BF16 `A[M,K]`
  and `B[K,N]`, with matching K, FP32 accumulation, and BF16 `C[M,N]`, through
  the frontend, native builder, and gatekeeper. **Exit check.** Both models
  publish frontend `.B` files that reopen with `ir_b2a -st -src` and show the
  BF16 operands, result, shapes, and FP32 accumulation contract. Malformed
  descriptors, mixed types, and mismatched K fail at that boundary.
  Frontend validation receipt (`bf16-matmul-frontend/sha256-3bda10c726e2f19c372e4a77815267e1620de314cdd8d478a3f67a521c33c6ca/receipt.json`)
- [x] **1.3 Executable reference and fallback.** Reuse MMA3 widening and
  ordered FP32 arithmetic for serial `-O0` and typed SIMT at `-O3`. Add
  one round-to-nearest-even BF16 conversion after the complete FP32 sum.
  **Exit check.** Both shapes agree with the ordered CPU reference on the
  dyadic inputs, and isolated conversion tests cover ties, signed zeros,
  infinities, and NaNs. Retain the reference inputs and outputs for the H20
  correctness runs. The generated serial and SIMT paths passed host execution
  for all 16,384 pilot and 1,048,576 large-shape outputs. Each lane passed
  393,216 sampled FP32 conversion patterns against an independent BF16 oracle.
  The final Linux rebuild and existing SIMT and WGMMA pipeline regressions passed.
- [x] **1.4 H20 `sm_90a` target qualification.** Admit the named `h20_96gb`
  and `sm_90a` pairing through the compiler target resolver. Bind the exact
  target and toolchain to the actual allocation's visible SMs, shared memory,
  and registers. **Exit check.** An openpy target probe records the resolved
  binding in the driver trace. `nvcc -arch=sm_90a` builds the existing native
  WGMMA fixture with BF16 inputs and FP32 output. The fixture loads and passes
  its FP32 output check on H20, isolating WGMMA from the BF16 store. Verify
  the typed fallback on generic `sm_90`. The compiler probe and typed fallback
  passed. In job 48, the `sm_90a` fixture matched all 16,384 FP32 outputs on
  H20. The benchmark also checked the device's visible SMs, register limit,
  default shared memory per CTA, and warp size against the pinned profile.
  [NVIDIA Hopper occupancy guidance](https://docs.nvidia.com/cuda/archive/13.0.3/hopper-tuning-guide/index.html#occupancy)
- [x] **1.5 Cooperative WGMMA through openpy.** Connect the existing lowerer
  to opt-in `openpy -O3`. Check target, storage, resources, and numerical
  permission before applying the fixed recipe in the driver-owned device PU.
  Use the BF16 store from 1.3 after completed WGMMA accumulation. **Exit check.**
  Both selected `.B` images reopen and show the verified layout, fences,
  waits, and result store. `whirl2c` emits that schedule, and the native builds
  contain the intended Tensor Core instructions. Test opt-out, optimization
  levels below `-O3`, unsupported device, resource refusal, and strict policy.
  The compiler exit checks passed for both shapes. Both disassemblies contain
  `HGMMA.64x64x16.F32.BF16`. Job 48 executed and profiled both kernels on H20.
- [x] **1.6 End-to-end H20 correctness.** Submit both compiler-generated BF16
  kernels through OpenCTI. **Exit check.** Every dyadic output matches the
  independent CPU reference built from the exact BF16 inputs. The additional
  checks cover cancellation, the pilot's last K tile, input preservation,
  and output canaries. Review finite-input tolerances before the general
  corpus, record absolute and normalized error, and characterize exceptional
  values under the accepted arithmetic contract. Both paths matched all
  16,384 pilot outputs and 1,048,576 large-shape outputs on the exact checks.
  The normal-input checks passed the FP32 summation bound plus one BF16
  rounding allowance against an FP64 oracle. The largest absolute error
  normalized by the sum of absolute products was 0.00263 for the pilot and
  0.00155 for the large shape in both paths. The raw logs retain the observed
  exceptional-value bit patterns.
- [x] **1.7 BF16 performance baseline.** Run both validated kernels alongside
  PyTorch BF16 and DeepGEMM BF16 in the same allocation. **Exit check.** The
  Nsight capture identifies the executed Tensor Core kernel and records
  timing, register use, spills, shared-memory use, and traffic. The receipt
  links the raw measurements, selected `.B`, before/after `.B` and `.T`
  with their raw diff, CUDA, and PTX/SASS. Use this cooperative baseline for
  the delivery and tile experiments in milestones 2 and 3.

### Compiler Invocation and H20 Status

`common.matmul.v4` uses the existing U2 storage carrier for BF16 and a
separate dense BF16 output buffer. The native CUDA checkpoint accepts one
flat, non-IPA, verified matmul PU. The driver owns the device PU and image
publication. VHO selects the lowering and builds the device body in WHIRL.
`whirl2c -cuda` emits that body. The mapped-image format is unchanged.

Pass these backend options through Linux `openpy -O3`. Replace the profile
path and digest with those of the target allocation's queried profile.

```text
-Wb,-DSL:cuda_legacy_emit=off:cuda_whirl_output=selected.B:gpu_device=h20_96gb:gpu_arch=sm_90a:gemm_compute=hopper_wgmma:gemm_compute_checkpoint=mma
-Wb,-DSL:gpu_profile=/path/to/h20-sm90a.json:gpu_profile_sha256=DIGEST:gpu_profile_toolchain=cuda-13.0.48-ptx9.0
```

`gemm_compute=hopper_wgmma` accepts the ISA's reduction order, contraction,
intermediate rounding, subnormal handling, and nonfinite handling. Without
that option, `-O3` uses ordered typed SIMT. `-O0` through `-O2` use serial
lowering. The accelerated recipe also requires the `h20_96gb` and `sm_90a`
pair, a matching toolkit and PTX profile, queried resource bounds, and full
`64×64×16` tiles. An otherwise legal request outside those conditions uses
the typed path. `gemm_compute_checkpoint` is optional and stores the
before/after images of the device PU. For the ordered reference CUDA, build
with `--fmad=false --ftz=false` to preserve separate FP32 operations and
gradual underflow. For the cooperative kernel, link with
`--generate-code=arch=compute_90a,code=sm_90a` to select the exact target.

The recorded resource binding came from the checksummed H20 job 45 profile.
OrbStack restarted, and the Linux backend rebuild passed at `1525f38e`.
The review archive retains the rebuilt compiler digests, reopened WHIRL,
generated CUDA, PTX, and SASS for both shapes. It also contains the OpenCTI
package refreshed with those exact CUDA files and link-checked with CUDA
13.0.48.
Backend validation receipt (`bf16-matmul-backend/sha256-687ff1f9048ba68c446ec5a2d076b66079e1a26ea494ccea19dd34ec01cd7596/receipt.json`)

After SSH access recovered, the first GPU attempt reached the FP32 fixture's
output check before its process deadline. The next attempt passed both GEMM
shapes before the five-minute reservation expired during profiling. Job 48
used an eight-minute reservation within the site limit, completed both shapes
with the comparison providers on one H20, and released the node. The
checksummed archive contains the exact sources, raw logs, and four Nsight
reports.
Job 48 receipt (`bf16-h20-baseline/sha256-8f00ecd8ac71e40f494bda3926a80d6731fa64517c9000c11ead6d3fcdb9aeed/receipt.json`)

Milestone 2 starts with the existing one-dimensional bulk TMA recipe. Its
`.shared::cta` destination requires PTX 8.6 or later. For each slot, validate
copy byte count, bounds, alignment, and barrier phase.
The copy completion makes inputs ready. WGMMA completion makes the slot
safe to refill. A later tensor-map candidate also needs BF16 element type,
encodable shape, and applicable base, stride and swizzle alignment. The
strides above satisfy the basic 16-byte stride multiple for the noninterleaved
tensor-map case. [NVIDIA bulk copy instructions](https://docs.nvidia.com/cuda/archive/13.0.0/parallel-thread-execution/index.html#data-movement-and-conversion-instructions-cp-async-bulk) · [CUDA tensor-map API](https://docs.nvidia.com/cuda/archive/13.0.0/cuda-driver-api/group__CUDA__TENSOR__MEMORY.html) · [Open64 two-slot protocol](AI-COMPILER-MMA5-H-HOPPER-PIPELINE.md#actual-storage-and-protocol)

## H20 Performance Baseline

### BF16 Baseline in Job 48

All four implementations used resident BF16 inputs and BF16 output. Each
entry reports median wall-clock and CUDA-event time over 100 warm calls
measured separately for each clock domain.

| Implementation | Pilot wall (µs) | Pilot event (µs) | 1024³ wall (µs) | 1024³ event (µs) |
| --- | ---: | ---: | ---: | ---: |
| Open64 ordered SIMT | 12.10 | 8.50 | 692.59 | 688.75 |
| Open64 cooperative WGMMA | 33.70 | 30.00 | 265.14 | 261.60 |
| PyTorch BF16 | 16.54 | 17.46 | 35.28 | 31.50 |
| DeepGEMM BF16 | 21.95 | 22.53 | 41.15 | 37.49 |

By CUDA-event time, WGMMA was 3.53× slower than ordered SIMT for the pilot
and 2.63× faster for `1024³`. The WGMMA kernels used 72 and 64 registers
per thread for the pilot and large shape, respectively. Each used 4,096
bytes of static shared memory per CTA and a 128-byte per-thread stack frame.
`ptxas` reported zero spill loads and stores. The Nsight reports retain
kernel duration, launch geometry, and DRAM and Tensor Core activity.
Raw timings (`bf16-h20-baseline/sha256-8f00ecd8ac71e40f494bda3926a80d6731fa64517c9000c11ead6d3fcdb9aeed/timings.tsv`) · Job 48 receipt (`bf16-h20-baseline/sha256-8f00ecd8ac71e40f494bda3926a80d6731fa64517c9000c11ead6d3fcdb9aeed/receipt.json`)

### 1024 Cubed Register Fragment Trial in Job 50

`gemm_compute=hopper_wgmma_register_accumulators` selects the explicit
trial after VHO records candidate eligibility, the 2 MiB per CTA fragment
traffic estimate, the register floor, and the final selection in the
decision journal. The journal is finalized before device IR construction.
The tile, operand packing and loads, fences, commit, wait and CTA joins
are identical in the before and after recipes. The SASS changed from 32
loads and 32 stores around the atom to zero. The BF16 stores use the same
output coordinates and conversion after the final wait.
Decision journal (`bf16-wgmma-register-residency/sha256-f973ca1f6652403056af537f6ee1f6ea921df46010d394b9360345f3da926479/compiler/decision-journal.log`) · WHIRL diff (`bf16-wgmma-register-residency/sha256-f973ca1f6652403056af537f6ee1f6ea921df46010d394b9360345f3da926479/compiler/mma.before-after.diff`)

Job 50 reran the frozen job 48 array kernel alongside the register kernel
on one allocation. Each matched 1,048,576 exact outputs and passed the
finite-input, exceptional-value, last-K, tie, and buffer checks. Wall and
event times are medians over 100 samples. Nsight duration is from a single
profiled launch in each row.

| Kernel | Wall (µs) | CUDA event (µs) | Nsight duration (µs) | Registers/thread | Stack bytes/thread |
| --- | ---: | ---: | ---: | ---: | ---: |
| Job 48 array baseline | 265.14 | 261.60 | 265.98 | 64 | 128 |
| Job 50 array control | 265.28 | 261.79 | 265.76 | 64 | 128 |
| Job 50 register trial | 185.56 | 181.95 | 181.60 | 96 | 0 |

The paired CUDA-event speedup was 1.44×. Nsight's register-based residency
limit changed from eight to five CTAs per SM, and Tensor Core pipe activity
increased from 1.43% to 2.08%. Static shared memory remained 4,096 bytes per
CTA. Both compilations reported zero spill loads and stores. These results
qualify the explicit trial for this shape. Broader selection needs timing
and resource evidence for each candidate class.
Job 50 receipt (`bf16-wgmma-register-residency/sha256-f973ca1f6652403056af537f6ee1f6ea921df46010d394b9360345f3da926479/receipt.json`)

### Three-Step 1024 Cubed Tuning

Each experiment ran in the same H20 reservation as its named control.
Timings are medians of 100 warm calls. The speedup is control time divided
by experimental time, so a value below 1 represents a slowdown.

| Step and paired control | Job | Wall control → trial (µs) | Event control → trial (µs) | Event speedup |
| --- | ---: | ---: | ---: | ---: |
| K64 spatial locality vs K16 register kernel | 57 | 185.70 → 191.69 | 181.95 → 187.97 | 0.97× |
| Two-slot tensor-map TMA vs cooperative K64 | 59 | 191.89 → 31.82 | 188.66 → 28.13 | 6.71× |
| Output tile 128×64 vs 64×64 TMA | 60 | 31.74 → 32.32 | 28.18 → 28.59 | 0.99× |
| Output tile 128×128 vs 64×64 TMA | 60 | 31.74 → 34.15 | 28.18 → 30.40 | 0.93× |

The spatial trial grouped four K16 WGMMA atoms behind one wait, reducing
the number of stage transitions from 64 to 16. It still loaded the same
logical payload and quadrupled the shared allocation, from 4,096 to
16,384 bytes. In the paired profiles, eligible warps per active scheduler
cycle fell from 0.227 to 0.198. Long-scoreboard stalls per issued instruction
increased from 13.34 to 15.37. Coalescing and fewer waits alone did not
overcome the operand staging bottleneck.

The tensor-map trial used the same K64 geometry, replaced per-thread
operand loads and repacking with direct TMA, and issued the next panel
while WGMMA consumed the current panel. Tensor pipe activity increased
from 1.94% to 13.81%. Long-scoreboard stalls per issued instruction fell
from 15.38 to 1.44. The benchmark recorded one 83.13 µs host setup sample
including tensor-map creation, allocation, upload, and synchronization.
The warm comparison reuses those maps with the original row-major operands.
Job 57 spatial receipt (`bf16-wgmma-spatial-locality/sha256-a6aa7947fc07ace716db65840200089b8168f5fad0c9159475ed61cba2957774/receipt.json`) · Job 59 TMA receipt (`bf16-wgmma-tma-prefetch/sha256-5a5517510987d2d6d2bd780e5173b2a097ca123b8a418c5a941929fccc2bbedc/receipt.json`)

The output sweep reduced logical operand payload from 64 MiB at 64×64 to
48 MiB at 128×64 and 32 MiB at 128×128. The 128×64 event-time distributions
overlap the 64×64 control. The 128×128 variant had higher median latency and
launched only 64 CTAs for 78 SMs. Shared reservation grew from 32,784 to
50,176 and 66,560 bytes per CTA. Nsight measured Tensor Core activity of
13.85%, 13.95%, and 13.14% respectively. All variants passed the exact,
finite, cancellation, final-K, rounding, exceptional-value, canary and input
immutability checks. Keep 64×64 TMA as the measured winner for this shape.
Its job 60 event median is 6.46× faster than the job 57 register control.
DeepGEMM measured 37.49 µs in job 48 with an already-prepared B operand.
That historical reading uses a separate reservation.
Job 60 receipt (`bf16-wgmma-output-tile-sweep/sha256-47659c9688e2bc30da15283f8ece1f12d873a8a0e319dc300c92a821c5bb853d/receipt.json`) · Decision journal (`bf16-wgmma-output-tile-sweep/sha256-47659c9688e2bc30da15283f8ece1f12d873a8a0e319dc300c92a821c5bb853d/compiler/decision-journal.log`) · 128×64 WHIRL diff (`bf16-wgmma-output-tile-sweep/sha256-47659c9688e2bc30da15283f8ece1f12d873a8a0e319dc300c92a821c5bb853d/compiler/variants/128x64/mma.before-after.diff`) · 128×128 WHIRL diff (`bf16-wgmma-output-tile-sweep/sha256-47659c9688e2bc30da15283f8ece1f12d873a8a0e319dc300c92a821c5bb853d/compiler/variants/128x128/mma.before-after.diff`)

### Earlier FP32 and BF16 References in Job 45

OpenCTI job 45 used one 78-SM H20. Values are microseconds. Wall times are
medians of 100 warm calls with resident inputs and synchronization. Nsight
times are from individual profiled kernel launches. The FP32 rows establish
the strict FP32 baseline.

| Implementation | Pilot wall | Pilot kernel | 1024³ wall | 1024³ kernel |
| --- | ---: | ---: | ---: | ---: |
| Open64 H4 strict FP32 | 19.99 | 13.92 | 344.90 | 355.87 |
| PyTorch FP32, TF32 off | 20.08 | — | 124.22 | — |
| PyTorch BF16 | 16.95 | — | 37.45 | — |
| DeepGEMM native BF16 | 21.34 | 3.04 | 43.10 | 22.66 |

The Open64 pilot used a `64×64×16` two-slot TMA tile with B-register reuse.
The larger shape selected a `128×128×32` synchronous tile. DeepGEMM BF16
selected `64×16×64` and `128×128×64`, respectively. These configurations
provide candidates for the delivery and tile experiments.
Job 45 comparison (`openpy-h20-deepgemm-comparison/sha256-54e9b1489792c1eaa68888a68cbec3047622e723ef2b772144197d35c5549553/comparison.md`) · Job 45 receipt (`openpy-h20-deepgemm-comparison/sha256-54e9b1489792c1eaa68888a68cbec3047622e723ef2b772144197d35c5549553/receipt.json`)

## Experiment Log

| Experiment | Result | Evidence |
| --- | --- | --- |
| FP32 two-slot TMA and B-register reuse | Correctness and performance comparison completed on H20. | TMA receipt (`openpy-h20-gemm-tma-comparison/sha256-ee99777c55c9600e2be314031548501d7878de4d03b784ab478e1abc04e80c10/receipt.json`) |
| FP32 interleaved A rows | Correctness verified. Both row assignments showed similar wall times. | Row assignment receipt (`openpy-h20-gemm-interleaved-a-rows/sha256-dbf9ca9ff4b5c5ff589d366f5177e684dc7bed4593da20f89ddba6d93941ddde/receipt.json`) |
| FP32 pilot roofline | Job 43 profiled about 0.33 useful TFLOP/s with four CTAs on the warm path. | Roofline receipt (`openpy-h20-gemm-roofline/sha256-60632a615436f47e9b8d856009c042069e39ecbafef921c072bfba6032fdeb32/receipt.json`) |
| Two-shape DeepGEMM comparison | Job 45 established the FP32 and BF16 reference timings. | Comparison and reports (`openpy-h20-deepgemm-comparison/sha256-54e9b1489792c1eaa68888a68cbec3047622e723ef2b772144197d35c5549553/comparison.md`) |
| Open64 BF16 type admission | Both fixtures publish and reopen BF16 matmul WHIRL. | Frontend validation receipt (`bf16-matmul-frontend/sha256-3bda10c726e2f19c372e4a77815267e1620de314cdd8d478a3f67a521c33c6ca/receipt.json`) |

Add each candidate with its compiler revision and options, shape and
precision, tile and delivery plan, OpenCTI job, allocated GPU resources,
correctness result, and immutable receipt. Record warm wall and CUDA-event
timing with at least 100 calls, Nsight kernel duration, registers, spills,
Tensor Core activity, and DRAM traffic. Time setup and repacking separately.
Compare against a baseline run in the same allocation and record whether
the measured change is larger than run-to-run variation. Update the
milestone status when its acceptance evidence is retained.
[Measurement plan](AI-COMPILER-PERFORMANCE-MEASUREMENT-PLAN-v0.1.md) · [Receipt retention policy](REVIEW-ARTIFACT-RETENTION-POLICY.md)
