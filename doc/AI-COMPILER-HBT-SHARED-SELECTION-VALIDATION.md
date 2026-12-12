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
unchanged expensive producer. Both initial PR-base cost windows remain
**INCONCLUSIVE due to noise**. The
first window on Linux CPU 0 had maximum relative MAD 7.96%, with CPU/elapsed/RSS
median ratios 1.007/0.986/1.004. One complete repeat on fixed CPU 7 had maximum
relative MAD 27.0%, with ratios 0.778/0.746/1.004. These ratios are not accepted
performance or speedup claims: the frozen MAD limit is 5%. All observations and
all paired images are retained, with no sample exclusions or changed limits.
Those windows left compiler-cost acceptance open. The subsequent reserved
window below closes it under the same protocol. The original mixed-branch cost
PASS is not substituted for the develop-based comparison.

## Compiler-cost noise investigation, December 12

Two additional complete windows used the same compiler binaries, forty command
vectors, input bytes, one warmup pair, seven rotating measured pairs, timer
scope and acceptance limits. Only the runner's output-directory name changed.
Both backends and the measured outputs were placed on Linux storage; the
baseline previously came from a macOS shared mount. Profiles were copied
byte-for-byte to the same absolute paths, without changing compiler options.
The runner and descendants remained pinned to Linux CPU 0, with AC power and
idle-sleep inhibition. No unrelated job was stopped or modified.

| Complete develop-based window | CPU / elapsed / peak-RSS median B/A | Maximum relative MAD | Disposition |
| --- | --- | --- | --- |
| Original CPU 0 | 1.007071 / 0.985519 / 1.003842 | 7.96% | INCONCLUSIVE_NOISE |
| Original CPU 7 repeat | 0.777977 / 0.746270 / 1.004058 | 27.00% | INCONCLUSIVE_NOISE |
| Linux-storage control, concurrent builds | 0.974035 / 1.003786 / 0.997688 | 19.68% | INCONCLUSIVE_NOISE |
| Linux-storage repeat after quiet admission | 0.999179 / 0.976561 / 0.997688 | 19.55% | INCONCLUSIVE_NOISE |

The last repeat waited until all visible containers had stayed below 2% CPU
for 69 seconds. New work started afterward: a small source-generation job was
visible in its preflight snapshot, and a separate build was active during the
measured window. This admission condition did not reserve a quiet full window.
Concurrent `make -j12` activity was directly observed during the first new
attempt. Docker CPU counts, load/pressure, cgroup throttling counters, mount
layout and exact backend/tool identities are retained alongside the samples.
Guest CPU affinity does not establish an exclusive physical host core.
In the last window, guest CPU pressure's ten-second average rose from 2.97%
to 19.49%; memory and I/O pressure remained negligible. Its cgroup had no CPU
quota and recorded no throttled periods. This supports contention as a
contributor without attributing all CPU-time variation to one mechanism.

Independent analysis of the two original windows found broad batch slowdowns,
fluctuating unchanged F32 controls and opposite apparent order effects. Pure
off-CPU waiting cannot explain the CPU-time movement. The evidence supports a
nonstationary environment; it does not uniquely identify the cause of the old
windows or exclude a smaller compiler effect. Shared-mount activity and changing
host/VM throughput remain possible contributors. Host thermal/performance
readings were unavailable, so no thermal diagnosis is claimed.

The existing `cost_gate()` recomputed both new results. The unchanged
`audit_cost()` verified all commands, observations, rotation, aggregates and
1,056 exact paired images per window before refusing cost qualification for
noise. Each window retains all 640 invocations, including warmups. Across the
four develop-based windows all 4,224 paired images match. No samples were
discarded, no threshold was relaxed, and none of the ratios above is an
accepted speedup or regression measurement. The 195 compatibility rows and
final-path reader evidence remain authenticated inherited evidence for the
unchanged production source; they were not rerun or relabeled.

At this point, a reserved full measurement interval and complete unchanged
repeat were still required. These four windows kept PR #286 draft; none met
the relative MAD <= 5% requirement. CPU/elapsed median ratios <= 1.10 and
peak-RSS ratio <= 1.05 remained necessary independent limits.
The separate `shared-selection/pr-cost-investigation/` receipt retains this
investigation without modifying any previous receipt.

## Reserved-interval compiler-cost closure, December 12

The user reserved a quiet interval. The first complete attempt was interrupted
by new build/link containers after an idle preflight; all of its observations
remain inconclusive. After those jobs exited, another full window on CPU 0
still exceeded the noise limit. A final complete window used fixed Linux CPU 4,
chosen before its measurements because it had the lowest nonbenchmark guest
utilization in the preceding counters (0.03%). Selecting a fixed guest CPU is
an environment control allowed by the unchanged protocol. All three runners
are byte-identical; only Docker container/volume identities and the CPU set
differ. No unrelated job was stopped or modified.

| Reserved-interval window | CPU / elapsed / peak-RSS median B/A | Maximum relative MAD | Disposition |
| --- | --- | --- | --- |
| CPU 0, new concurrent builds | 1.089867 / 1.059582 / 1.001891 | 37.20% | INCONCLUSIVE_NOISE |
| CPU 0, quiet-container retry | 1.062333 / 1.060989 / 0.997742 | 5.90% | INCONCLUSIVE_NOISE |
| CPU 4, predeclared full window | 0.994993 / 0.994764 / 0.997742 | 0.973% | PASS |

The accepted window retains all 640 invocations: one warmup pair and seven
rotating measured pairs of the same forty commands. Median baseline/candidate
CPU time is 9.359891/9.313030 seconds, elapsed time is 9.420774/9.371443 seconds,
and peak RSS is 74,408/74,240 KiB. Maximum relative MAD is 0.973%, below 5%;
CPU/elapsed ratios are below 1.10 and peak-RSS ratio is below 1.05. This closes
the compiler-cost no-regression gate under the frozen policy; it is not a
speedup or GPU-performance claim.

Preflight and midpoint snapshots show the other visible build containers idle.
Guest CPU-pressure avg10 is 0.54% before and 0.86% after the accepted window;
memory/I/O pressure averages are zero and cgroup CPU throttling remains zero.
The results do not establish an exclusive physical core, identify a unique
cause of CPU-0 variability, or prove that CPU placement alone caused stability.

The existing `cost_gate()` independently recomputes all three results, and
the unchanged `audit_cost()` verifies the frozen command vectors, complete
observations, rotation, aggregates and all 1,056 paired images per window.
The accepted window passes that strict auditor; the other two correctly refuse
qualification. All 3,168 new paired images match; all 7,392 paired images across
the seven develop-based windows match. No sample, window or previous receipt
was discarded, relabeled or averaged into the accepted result.

The separate `shared-selection/pr-cost-closure/` receipt retains every new
attempt, declaration, runner, binary identity, environment snapshot and review.
Its final-path audit rechecks the retained products before indexing. Production
source remains unchanged from the authenticated PR build; the 195 compatibility
rows and independent mapped-reader reopen remain inherited evidence, not fresh
reruns. With this cost gate closed, PR #286 is ready for review. Automatic
selection remains disabled, SIMT and source precision remain the defaults,
and the unfinished H20 qualification below remains required.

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
