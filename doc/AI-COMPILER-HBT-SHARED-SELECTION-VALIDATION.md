# Shared BF16 selection: develop-based PR validation

This report covers the BF16-only PR based on develop
`9ab3f80537846a7983e5a4854402f9fbaf030f26`. It supplements the original
`52db85425d7454661cb46c5356a3e92ffacb5cf1` integration receipt. That original
branch also contains unpublished Blackwell work and remains preserved locally;
this PR includes only the BF16 changes and qualification preparation.

The four BF16 C++/native-test files and five qualification Python files are
byte-identical to the reviewed original commit. The driver, common IR records,
opcodes, options and Makefiles are unchanged from develop. Documentation records
the separated provenance; the impact manifest adds only two BF16 lanes/rules.
Automatic selection remains disabled, source precision and SIMT defaults remain
unchanged, and all GPU timing stays unknown.

## Fresh checks on the PR base

The backend, reader, native contracts and shared consumer were rebuilt using the
pinned Linux amd64 environment. The unchanged frozen comparison policy permits
only the existing first generated CUDA timestamp line; it does not permit
executable, IR, native-resource or selection changes.

| Check | Coverage |
| --- | --- |
| Original and admitted BF16 | 33 cases each, exact protected artifacts and recomputed admitted caller descriptors |
| Boundary/default/fallback | 85 matrix rows from 81 compiler invocations, 328 exact protected comparisons, 23 actual refusals and two preserved outputs |
| F32 functional and shadow | 37 rows, 341 protected comparisons; nine CPU simulators with zero reference error; six untraced controls preserving all 44 paired B/T products |
| F32 native | Seven fixed contexts, independently reopened and checked against frozen CUDA/native products |
| Catalog and handoff | 15 candidates, 192 known and 192 unknown-context request combinations, 62 witness refusals, 705 structural/stale negatives; 30 live source/table-preserving refusals on each workload |
| Python contracts | 14 qualification-adapter, 65 baseline/closure and 13 impact-selector tests |
| Shared backend | Numerical/shadow/budget tests, semantic conversion, miniature checkpoint and external-symbol/shared-consumer closure |

Together, the compiler/native rows cover the same 195 named HBT4 inventory
entries. Raw debug-stack differences in three F32 negative probes retain their
pre-existing diagnostic/no-output contract and separate raw evidence. Fixture
producer metadata and original invocation recipes are labeled inherited input
provenance; fresh compiler/reader/host invocations have separate command logs.
CPU simulation and offline native assembly provide no GPU correctness evidence.

The compiler-cost gate uses the unchanged forty-invocation protocol: one
warmup, seven rotating paired observations, fixed Linux CPU, CPU/elapsed sums
and peak RSS. The authenticated HBT3 compiler at
`bf8386b9b3d2a9e113b2e83806f7aab8634e5ef0` is the baseline: the complete Git
diff from that producer to develop contains only documentation/auditor/test
policy files, with no production-source changes. Its use avoids rebuilding an
unchanged expensive producer. Both complete PR-base cost windows are **INCONCLUSIVE due to noise**. The
first window on Linux CPU 0 had maximum relative MAD 7.96%, with CPU/elapsed/RSS
median ratios 1.007/0.986/1.004. One complete repeat on fixed CPU 7 had maximum
relative MAD 27.0%, with ratios 0.778/0.746/1.004. These ratios are not accepted
performance or speedup claims: the frozen MAD limit is 5%. All observations and
all paired images are retained, with no sample exclusions or changed limits.
Compiler-cost acceptance remains open; obtain a stable complete window under
the same protocol before marking the PR ready. The original mixed-branch cost
PASS is not substituted for this develop-based comparison.

## Retained evidence

All raw artifacts remain Git-ignored under the primary
`artifacts/review/ai-optimization/h20-bf16/shared-selection/` hierarchy. The
PR-base supplement records its own source, compiler/library identities, exact
commands, input pins, failed setup attempts, comparisons, full before/after
B/T differences and per-file compliance. Preserve and transfer complete immutable
receipts, not only a `current` link, under the
[host/target protocol](HOST-TARGET-COMPILER-DEVELOPMENT-PROTOCOL.md).

The original integration receipt is
`sha256-25cfdb551b1472175c9c4c6ec3e2e4497ab7591436e4e7b6bd93fb27726f3045`,
manifest `a428ee1601c1d1455734e89bcb43e518054e35f0f0206be323003e26f473a90c`.
Its separate final-path replay is
`sha256-7e355f800b7b65f5dbe2cb61685a06dfafd24fd56f20fff1c4429a89ed6da953`,
manifest `50eae0a201e9dadbe66cc19ec8334efab15ef4ce8640ce2a3ce7bddce82731df`.
The PR description identifies the separately authenticated develop-based
supplement and its final-path replay. None of these receipts authenticates
historical PR #282 GPU jobs or a new H20 run.

## Unfinished H20 qualification

Follow the [implemented BF16 qualification handoff](AI-COMPILER-HBT5-BF16-QUALIFICATION.md)
and the [integration plan](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md).
Still required are the complete reviewed source-owned native/host/plan packet,
independent numerical references and approved policies, actual target runtime
pins, physical H20 admission, correctness/resource/descriptor checks, all four
sanitizers, paired unprofiled event and synchronized wall timing, and independent
return/provenance review. Missing hardware or unstable/missing measurements
remain incomplete. Calibration, held-out ranking/regret and separately reviewed
MMA6 controls must precede any automatic-selection promotion.
