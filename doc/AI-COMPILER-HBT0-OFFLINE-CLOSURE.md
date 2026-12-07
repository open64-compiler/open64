# HBT0 offline boundary, host-contract and compiler-cost closure

December 6, 2026. **HBT0 offline acceptance is complete for the explicitly
reconstructed local lineage and finite checkpoint/caller-contract scope.**
HBT1-HBT5 remain unimplemented by this change. Historical GPU authentication
and timing remain unverified. No GPU execution, driver descriptor-bit validation,
sanitizer/race qualification, speedup or automatic-selection acceptance is claimed.
No planner, compiler driver, lowerer, emitter, opcode/type/ELF/.B contract or
backend library dependency changed.

## Protected identities

Keep the original local baseline
`a7daf6cc9d161f11786a88be96a76278695ec7103b210621485fb1be1c049dd5`
unchanged. The extended admitted-recipe baseline is
`d3a4e0b11988cdc177cfa9a4b91f46e65f772b3ec8de19d78356c4842de12f44`.
Both use compiler source e4f50f87c8c26331e730512e98fdafca120935cd and the
previously pinned independent Linux builds/CUDA13.0.48 toolchain. The new
[offline policy](../osprey/be/vho/tests/hbt0_offline_policy.json) binds the
extended baseline, closure report, profile and measurement protocol.

The new immutable receipt resides in the primary checkout at:

```text
artifacts/review/ai-optimization/h20-bf16/hbt0/local/closure/
  sha256-d3a4e0b11988cdc177cfa9a4b91f46e65f772b3ec8de19d78356c4842de12f44/
```

It retains closure.json, extended-baseline.json, both recipes-a/recipes-b
corpora, boundaries-v3, extra-boundaries, matched-defaults, host, f32-joint,
f32-h4, pipeline-review, cost, source, scripts, failures and SHA256SUMS.
Verify the parent receipt and this receipt before reuse. Repository-relative
artifact paths resolve from the primary checkout, not a managed worktree.

## Coverage closed

| Gate | Fresh or authenticated evidence |
| --- | --- |
| Actual admitted recipes | 33 cases repeated across two pinned compiler builds. The original profile's shared-memory provenance admitted fallback for advanced requests; the extension supplies explicit mock query facts and admits large-case TMA, wide tiles/atom, producer rings and packed stores. Pilot K144 retains its actual fallback. |
| Byte parity | Selected/checkpoint B/T, PTX, whole cubins, native resources/SASS, requests/selection and host descriptors match across the two builds. Only the previously reviewed first CUDA timestamp line is incidental; no B bytes or executable/native metadata are masked. |
| BF16 boundaries | 44 native driver cases cover both shapes: strict default and explicit ISA permission, generic/exact target, no import/target, missing/wrong/stale profile, wrong device/toolchain, unsupported compute spelling, insufficient resources, malformed resource input, conflicting controls and checkpoint publication failure. Existing destination bytes survive failure. |
| Unknown/unsupported inputs | Four additional cases cover properly encoded unknown register facts on both shapes, a legal ragged contraction using typed fallback, and atomic refusal of a valid two-matmul graph outside the supported source ABI. |
| Default preservation | Twelve comparisons use identical input B bytes and reproduce exact selected B across strict/default, O0-O2 explicit/default and no-import/no-target paths. Unused slot-zero variation from independently constructed inputs is not normalized into a pass. |
| F32 compatibility and budget | Existing joint-search runner passes its normal/edge/disabled/default and refusal matrix. H4 passes twelve host references across both H20 profile names, two native budget/legacy parity pairs and two unknown-layout fallbacks. Seven representative joint/default/H4 normal/budget/legacy products also have retained PTX, whole cubins and native resources. These are synthetic model/host/offline-assembly checks, not H20 qualification. |
| Host contract | 33 descriptors cross-check actual selected WHIRL identity, CUDA formals/guards/dynamic arrays, native PTX parameter ABI and cubin resources. 66 compiled mock caller executions cover 4/2-byte output alignment, real production buffer-service calls, map/launch declaration compatibility, argument indirection, completion and ownership. Missing-event mutations reject. |
| Actual epilogues | Four selected packed-store kernels, O0/O3 host builds and both alignments give sixteen runs, checking every 1024x1024 output, special-value narrowing, canaries and branch/store counts. The real emitted guard, addresses and scalar conversions remain; completed packed PTX operations are explicitly modeled. A corrupted alignment guard rejects. |
| Existing pipeline protocol | Twenty F16/BF16 delivery cases, forty offline native kernels, eighty host runs, 1,100 preflight negatives, 2,474 mutations, 210 source mutations and 660 model corners pass. Timing and GPU arithmetic remain unknown. |
| Compiler-cost repeatability | The independently reevaluated 40-case corpus passes the original noise/ratio limits, as detailed below. |

All new resource facts are **synthetic importer test responses**. Raw `queried`
fields contain MOCK_QUERY_FOR_OFFLINE_TEST_ONLY_NO_H20_OBSERVATION. No H20 was
queried. Timing/execution data remains null. Such a profile can exercise a
compiler admission branch but cannot certify actual allocation eligibility.

## Host boundary and its limits

This baseline publishes selected kernel WHIRL/CUDA; it does not generate a
production BF16 host-launch PU. HBT0 therefore freezes the external caller
obligations and a bounded executable review adapter. It does not invent
historical host code or claim parity with a missing historical launcher.

The descriptor records entry/formal ABI, grid/block/count, dense BF16 byte
sizes, actual native static shared allocation, dynamic shared request and
required opt-in, tensor maps, no global repacking, one caller stream,
completion-before-download/release, map reuse and output alignment behavior.
Native allocation padding is included: logical `smem` metadata alone is not
the host's allocation total. The native static value plus dynamic reservation
determines the opt-in obligation for the explicitly mocked allocation.

A and B maps use BF16, rank two, row-major dimensions [K,M]/[N,K], byte strides
2*K/2*N, 64x64 boxes, unit element strides, no interleave, 128-byte swizzle,
no L2 promotion and no floating OOB fill. The CUDA13 declarations type-check
the mock encoder and launch callbacks. Descriptor uploads remain live through
the completion boundary. Stale addresses, wrong dtype/stride, bad geometry,
premature output download and premature owned-buffer release are rejected.
The actual production V1 buffer service handles binds/transfers/release retry.

Opaque tensor-map bits and actual CUDA driver execution remain unverified.
No sanitizer or GPU race result follows from these checks. Map reuse is valid
only while the encoded addresses, dimensions, strides and dtype remain equal;
in-flight descriptors must stay immutable. Real runtime qualification belongs
to HBT5; any future production host consumer must satisfy the same descriptor
and receive its own integration validation.

## Compiler-cost protocol and observations

The original single-invocation noisy result stays retained. Before new
observations, protocol v2 changed the sample unit to the complete 33-case BF16
corpus. After that passed, protocol v3 preregistered seven additional F32
joint/default/H4 normal/budget/legacy cases. The final scope is forty fixed
compiler invocations per observation. No candidate integration exists.

Both versions preserve one complete warmup per compiler, seven paired measured
observations, rotating A/B order, relative MAD <=5%, CPU/elapsed median ratio
<=1.10 and peak RSS median ratio <=1.05. The runner/descendants use fixed Linux
logical CPU 0. Each observation sums CPU/elapsed and takes maximum RSS over the
frozen corpus. All per-invocation samples, warmups and outliers are retained;
none is dropped. wait4 records CPU/RSS for the actual compiler process tree.

| Metric | B/A median ratio | Maximum relative MAD across A/B | Limit | Result |
| --- | ---: | ---: | --- | --- |
| CPU | 1.01126 | 1.590% | ratio <=1.10; MAD <=5% | Pass |
| Elapsed | 1.01070 | 2.340% | ratio <=1.10; MAD <=5% | Pass |
| Peak RSS | 1.00005 | 0.0055% | ratio <=1.05; MAD <=5% | Pass |

The separate evaluator rejects incomplete/nonfinite/nonpositive/boolean data,
each exceeded ratio, excessive noise and relaxed thresholds. These observations
establish baseline compiler-cost repeatability in the recorded emulated
Linux environment. They are not GPU timings or an integration speedup claim.
HBT4 must run the same protected protocol against an actual integration candidate.

## Replaying the affected native lane

Authenticate receipt checksums and the independent policy pins first. Reuse
existing producer B/PTX/cubins unless their producer inputs change. On the
pinned Linux surface, compile the current adapter using current source and
retained CUDA headers:

```sh
g++ -std=c++11 -O2 -I/cuda/include -I/open64/osprey/include \
  /review-source/osprey/be/vho/tests/hbt0_host_contract.cxx \
  /open64/osprey/libopen64rt/target_buffer_service.c -o /fresh/host-contract
python3 -B /review-source/osprey/be/vho/tests/hbt0_epilogue_review.py \
  --recipes /receipt/recipes-a --output /fresh/epilogues
```

Use retained scripts/run_host.py with /review-tools mounted to the current
VHO tests and /evidence pointing to a fresh staging copy of the receipt's
recipes-a/recipes-b and host directories. It audits both descriptors and runs
the freshly built executable at /evidence/host/host-contract. Keep the
immutable original mounted read-only; never run producers into it.

Normal/optimized host and Linux Python unit lanes, selector tests, native
contracts and per-file compliance accompany the receipt. The impact selector
registers a distinct native-contract lane so changing the C++ adapter cannot
silently receive only Python validation. HBT1 may be requested next; this
milestone includes no planner integration, push or PR.
