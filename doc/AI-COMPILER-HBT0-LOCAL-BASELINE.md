# HBT0 local offline reconstruction

December 6, 2026. A new offline baseline has been established from the exact
PR #282 merge e4f50f87c8c26331e730512e98fdafca120935cd. It is explicitly
user-authorized reconstruction, not recovery or authentication of the missing
historical H20 archives. Historical GPU authentication and timing remain
**unverified**; GPU execution and sanitizers were not run. No planner, lowerer,
emitter, driver, compiler option, dependency or .B format changed.

The [subsequent offline closure](AI-COMPILER-HBT0-OFFLINE-CLOSURE.md) completes
the remaining local gates with an additional admitted-resource baseline and a
noise-qualified compiler-cost corpus. The original receipt below stays immutable;
its noisy single-invocation observations are not relabeled as passed.

## Identity and evidence

The independently committed [local pin](../osprey/be/vho/tests/hbt0_local_baseline_pin.json)
protects baseline.json with SHA-256
`a7daf6cc9d161f11786a88be96a76278695ec7103b210621485fb1be1c049dd5`.
The immutable receipt is under the primary checkout's ignored review root:

```text
artifacts/review/ai-optimization/h20-bf16/hbt0/local/
  sha256-a7daf6cc9d161f11786a88be96a76278695ec7103b210621485fb1be1c049dd5/
```

Open baseline.json, repeatability.json, report.json, compliance-review.md and
SHA256SUMS there. repeat-a and repeat-b contain every raw selected .B/.T,
checkpoint, CUDA/PTX/whole cubin, resource/SASS report, selection diagnostic,
request and exact command. scripts retains the native BF16 source constructor,
replay/reopen/build/cost commands and toolkit extraction recipe. Full pristine
source and configured seed archives, both compiler product sets, tool package
checksums and build logs make the reconstruction reviewable without rerunning
an H20 job. Repository-relative artifact paths resolve in the primary checkout;
managed worktrees share that durable root.

## What was rebuilt

A full pristine Git archive was exported from tree
e16c37abae4d0f67783584469c64747a796cce5d. Two isolated configured build trees
rebuilt libcomutil, be/be.so, ir_b2a, dsl_wgmma_contract_test, whirl2c,
wopt.so, lno.so, lw_inline, driver, torch2whirl and the native Python bridge.
Support libraries/generated target headers came from a checksummed configured
seed. This was a relevant-product rebuild, not a clean bootstrap of every
Open64 dependency. Both seed/tool/library identities are retained; no origin
claim is made for seed support binaries beyond their observed bytes.

Linux AMD64 ran under Docker emulation on this ARM64 host using image
sha256:b18b7676ae388026312993b0a299c4ca6ca36999444f337f6826ea5ff1e8f577,
g++9.4 and Python3.8.10. Eleven of twelve captured compiler products match
byte for byte. The driver executable differs; both exact binaries are pinned.
Its embedded build host/date and resulting build ID account for the difference;
no compiler-binary exclusion is used to approve a candidate. The downstream
outputs below are identical despite that difference.

NVIDIA CUDA 13.0.48 / PTX 9.0 packages were obtained from the official CUDA
13.0.0 redistribution manifest. Every package's size/SHA-256 was verified and
nvcc --version was captured. Package bytes, flags and manifest are retained.
This authenticates the newly downloaded tool set, not the historical job's
installed toolkit. No GPU or driver was needed to compile sm_90a PTX/cubins.

## Finite coverage and repeatability

The corpus contains 33 BF16 cases: all 25 frozen explicit requests plus O0,
O1, O2 and O3 defaults for both 128x128x144 and 1024x1024x1024. The source
contract is dense BF16 A/B, FP32 accumulation and BF16 C. The native source
constructor uses existing builder APIs and a separate output formal. O0-O2
produce serial lowering; O3 without an explicit compute request retains typed
SIMT. Explicit requests preserve the baseline's actual selection/fallback;
pilot K144 does not gain K64 delivery eligibility merely from being rebuilt.

Resource inputs are deliberately synthetic test fixtures. Five required
`queried` provenance fields mock importer responses only; their evidence says
MOCK_QUERY_FOR_OFFLINE_CODEGEN_ONLY_NOT_HARDWARE_EVIDENCE. The companion
provenance document records that no allocation was queried. All other resource
facts retain synthetic provenance, and the timing/execution profile is null.
These fixtures exercise code generation; they cannot establish H20 admission,
occupancy, runtime launch legality or performance.

An initial independent input-construction experiment found unused global
symbol-slot-zero byte variation. Raw attempts and offsets are retained. The
compiler comparison therefore freezes one immutable set of actual input .B
bytes and feeds those same bytes through both independent builds. No WHIRL
bytes are masked or normalized. Separate ir_b2a -st -src processes reopen all
inputs, selected images and immediate transformation checkpoints after the
compilation/emission phases finish; this avoids phase trace files truncating
an earlier inspection that used the same .T basename.

All 33 cases reproduce exact selected/checkpoint .B and .T bytes, PTX,
whole cubins, resources, SASS, input/request bytes and selection diagnostics.
CUDA differs only in its first generated timestamp line in 32 cases; the
remaining case's raw CUDA is identical. The new local comparison recognizes
only the exact banner emitted by w2c_driver.cxx's time/ctime block. It retains
all raw source and excludes that one descriptive line only. No instructions,
constants, IDs, resources, launch attributes or mapped-image fields are
excluded. The older historical policy/comparator remains unchanged.

The existing WGMMA review suite passes ten F16/BF16 cases, twenty offline
CUDA builds, forty host numerical/geometry runs, 380 malformed preflights,
160 body mutations, twenty stale-record rejections, ninety independent source
mutations and two wrong-target negatives. Five native tensor-expression tests
also pass, including BF16 v4 dtype/shape/layout/accumulation rejection.
be.so and lw_inline have no DSL_Builder_* or Json:: symbols and resolve their
shared dependencies with the driver-equivalent backend library path.
Host emulation validates its stated numeric/protocol model, not GPU arithmetic
or asynchronous races.

The frozen one-warmup/seven-paired-sample compiler-cost protocol was run in
rotating order. B/A medians are CPU 1.0325, elapsed 0.9773 and peak RSS 1.0024.
Relative MAD exceeds 5% (A CPU 7.29%, A elapsed 5.40%, B elapsed 6.15%), so the
cost result is **inconclusive_noise**, not a passed performance gate. No
integration candidate exists, and no GPU timing was inferred or substituted.

## Reuse and remaining gates

Verify the receipt's SHA256SUMS and independently held pin first. Then compare
a fresh, identically mounted candidate corpus using:

```sh
python3 -B osprey/be/vho/tests/hbt0_local_compare.py \
  --baseline /absolute/receipt/baseline.json \
  --baseline-sha256 a7daf6cc9d161f11786a88be96a76278695ec7103b210621485fb1be1c049dd5 \
  --candidate /absolute/candidate-corpus --output /fresh/comparison.json
```

The report says offline_local_repeatability_pass for this finite corpus; it
always leaves historical authentication/timing unverified, GPU and host launch
execution not_run, and automatic promotion false. Negative tests reject changes
to all protected byte roles, CUDA body changes, missing/empty evidence,
unrecognized headers, unlisted device images, symlinks and wrong manifest pins.
Neither candidates nor this new manifest can replace original receipt pins.

The initial reconstruction left these HBT0 gates open: strict/generic-target/resource/budget/
checkpoint refusal families, packed-store misalignment fallback, representative
F32 joint-search coverage, complete executable host launch/tensor-map contracts
and a stable compiler-cost environment remain to be closed. Original H20
archive recovery/authentication remains an independent historical gap and is
not required to *name this new offline lineage*. HBT1-HBT5 are not completed or
implicitly started. Future integration may use this pinned finite corpus as
an additional regression reference; it cannot upgrade it to historical H20
qualification or universal no-regression proof.
