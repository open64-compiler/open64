# HBT0 baseline recovery and offline gate preparation

December 5, 2026 historical recovery record. Historical authentication remains
unverified. The subsequent [local offline closure](AI-COMPILER-HBT0-OFFLINE-CLOSURE.md)
completes the expressly authorized reconstructed HBT0 gate; it does not
authenticate or replace any original H20 archive.
December 6 update: a separately authorized [new local offline baseline](AI-COMPILER-HBT0-LOCAL-BASELINE.md)
now reproduces 33 cases across two rebuilds; historical authentication/timing
remain unverified. Statements below describe the December 5 recovery attempt.
No planner, lowerer, emitter, driver, option or .B format changes are included.
The [integration queue](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md)
now accepts the separately authorized local lineage for finite offline
comparisons. The later closure supplies the remaining local boundary, caller-
contract and stable cost evidence before any HBT1 work. The historical recovery requirements below retain their original scope.

## Frozen identity and comparison rules

The protected policy is
[osprey/be/vho/tests/hbt0_policy.json](../osprey/be/vho/tests/hbt0_policy.json).
Baseline: e4f50f87c8c26331e730512e98fdafca120935cd; PR #282 head:
9c3e3d80845118f0704b161d77f6258b46bfd329. Git commit/tree and head ancestry were
verified read-only. The PR description was checked against GitHub. This pins
source objects, not compiler binaries or authenticated GPU artifacts.

Policy SHA-256: 152c7f749145ea92f13d4fda86d6f5a47c0e06511b0e69741307b97fa0e04810.
Retain this caller pin independently of candidate snapshots. Policy replacement,
new exclusions and recovered baseline pins require a new reviewed revision.

The inventory protects 25 explicit requests: eleven existing compute options
on each of the two shapes, plus packed-store requests with two/three/four-slot
producers on 1024 cubed. These are requests to observe, not invented successful
recipe selections. Expected selection, refusal and unsupported combinations
must be captured from the authenticated baseline. Six boundary families also
require typed O0-O3/default/strict paths, exact/generic targets and stale
profiles, resource/budget/checkpoint refusals, alignment fallback and F32 joint
compatibility. They are mandatory pending inventory, not passed test cases.

Comparison currently permits no exclusions: require exact role bytes for
selection, B, T, CUDA, PTX, whole cubin, resource report, launch, host contract,
inputs and environment. Raw snapshots/diffs stay retained. Whole-cubin parity
protects instructions, constants and load metadata; disassembly text alone
is insufficient. Any future timestamp/debug exclusion must first be justified
by native baseline-to-baseline repeatability and a separate policy review.
The current comparator is a byte primitive; it does not yet construct or
semantically verify a complete launch/host descriptor from historical bundles.

Compiler-cost protocol is fixed before candidate changes: one warmup, seven
samples with rotating paired order, relative MAD <=5%, median CPU and elapsed
ratios <=1.10 and peak-RSS ratio <=1.05. Retain raw observations and enforce
existing hard search budgets. Noise is inconclusive, not success. These are
compiler-overhead limits, not GPU performance tolerances; measurements remain
pending the original baseline environment and workload inventory.

## Recovery and tool findings

The documented primary artifacts/review/ai/h4 directory is absent. Eleven
unique original receipt locators/digests are frozen from the baseline tracker;
all independent trusted-manifest pins remain null. Job 62, combined jobs 67-69,
job 70 and final PR282/toolchain/host inventories need additional original
archive bindings. No self-consistent hashes or folder names are accepted as
proof that arbitrary files came from those H20 runs.

Searches covered Downloads, Desktop, Documents/Codex, managed worktrees,
primary review artifacts, temporary staging, opcti, work, Linux, test, setup,
open64-old and the OpenCTI application-support state. Older MMA/H20 and CUDA
bundles were found, but were not substituted. The local regular OpenCTI store
has zero campaigns/runs/attempts. GitHub Actions lists zero downloadable
artifacts. A known original checkout/host/archive location is still needed.

Docker Desktop was started successfully. The existing Linux AMD64 image is
open64:torch2whirl-torch-test, with immutable ID
sha256:b18b7676ae388026312993b0a299c4ca6ca36999444f337f6826ea5ff1e8f577.
It has g++9.4/Python3.8.10 and no nvcc. Older Q6c/Q6d retained CUDA toolchains
exist but are not established as PR282's CUDA13.0.48/PTX9.0 environment.
No source baseline rebuild, native repeatability or H20 work was run.

## Reused tooling and verified preparation

[hbt0_baseline.py](../osprey/be/vho/tests/hbt0_baseline.py) reuses
ai_matmul_cuda.remote_generated.verify_manifest after stricter canonical-path,
symlink, complete-inventory and duplicate-key preflight. Its upstream provider
transport, archive execution and timing parser are not invoked. Changes to that
shared verifier require rerunning HBT0 tests in addition to its own consumers.
Existing H4 and WGMMA runners provide useful native producer/reopen/build and
protocol checks, but assume older F32/synthetic profiles or different typed
recipes. They cannot certify the new BF16 driver inventory unchanged without
an applicability adapter and original inputs. No parallel benchmark/transport
engine was added.

The audit command, with the independently retained policy pin, is:

```sh
python3 -B osprey/be/vho/tests/hbt0_baseline.py \
  --policy-sha256 152c7f749145ea92f13d4fda86d6f5a47c0e06511b0e69741307b97fa0e04810 \
  --output /fresh/staging/original-receipts-audit.json audit \
  --receipts-root /original/checkout/artifacts/review/ai/h4
```

Output must be a fresh path. Current real audit exits 2 and reports all eleven
missing receipts plus verified Git source identity. Even a complete pinned
manifest only authenticates its inventory: job/case/toolchain/primary-artifact
joins remain separate review. The audit intentionally cannot declare HBT0
complete. Exact snapshot equality reports artifact_bytes_equal_not_hardware_acceptance;
changed roles report hardware_requalification_required. Snapshot generation,
original pins and native build/environment capture remain unfinished.

Twenty-one independent fixture tests pass under normal and optimized host
Python and under Linux/Python3.8. Twelve impact-selector tests pass on both
hosts. Cases reject wrong pins, unlisted/modified files, traversal, symlinks,
duplicate/nonfinite JSON, missing/empty roles, changed case/source/policy,
changes to all eleven roles and attempted report overwrite. These are comparator
self-tests, not native binary repeatability, GPU arithmetic or performance.
The impact manifest selects only HBT0, selector self-test and hygiene lanes
for this preparation; unknown production changes still escalate normally.

## Retained evidence and remaining gate

The immutable [recovery report](../artifacts/review/ai-optimization/h20-bf16/hbt0/sha256-80c614f5548103c8086ced6edb06bbdf304fb1033e8d5a45f0c6046d36768482/recovery-report.json)
is under the primary checkout's ignored review root. The same receipt retains
policy, source snapshots, audit/refusal report, test logs, baseline Git tree,
commands, compliance and checksums. Resolve this repository-relative link from
the primary checkout; managed worktrees share its durable evidence root.

To close HBT0: recover and independently authenticate original PR282 receipts,
job/primary/native/compiler/profile/option/launch joins; pin applicable tools;
complete the actual coverage and host descriptors; reproduce the baseline twice
and retain all raw differences; validate full native/host parity and compiler
cost repeatability. Keep HBT1-HBT5 open. Missing evidence cannot be replaced by
older successful runs, synthetic fixtures or freshly invented timing results.
