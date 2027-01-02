# DRR3 generic callable optimizer-image re-entry

Base: `17a3f4aee5`. Scope: read-only admission of the driver-selected PU when
an existing optimizer image re-enters the compiler or ordinary `whirl2c`.
Preserve legacy producer defaults, source numerical contracts and the existing
mapped `.B` layouts, ELF sections, opcode/type encodings and reader/writer ABI.
No PR or push is authorized.

## Pre-implementation rationale

The authenticated prior compiler rejects a retained O0 native callable optimizer
image with `DSL native result formal 84 is invalid` during shape admission.
The physical hidden result is a projected pointer handle; the preserved source
formal remains a tensor identity. The source-only result scan searches for a
store to that obsolete physical channel. This is a representation-state error,
not a CNN-name, target, optimization-level or descriptive-comment distinction.

The common invariant is a structurally valid result store and return using the
current physical channel, with exact owner/source/projection identity and ABI.
Source images require the original tensor formal. Generic projected images use
the existing runtime projection's handle ST/TY and must first pass the existing
runtime-interface physical verifier. Complete program-interface retirement and
threading retain their stronger existing verifier and commit protocol. An
ordinary non-DSL PU and unprojected source formal remain contrasting cases;
foreign-owner or partial/malformed projections must never grant admission.

The existing `be/com/dsl_pu_interface_verify` owns the shared active boundary;
`dsl_runtime_interface` already owns projected entry/prototype, formal/call,
source-position and source-use validation. Reuse those services and preserve the
source result suffix/store/return checks against the appropriate physical slot.
Do not mark a generic image program-committed merely to bypass source checks,
change its persistent representation, disable shape admission or restore a peer
PU. If downstream failures appear, classify their governing phase contract
before selecting the next repair.

This is required verification at every optimization level, including O0, not
an optimization. It borrows resident PU tables/maps and tree, mutates none and
adds no dependency, caching or allocation owner. Failure leaves the image and
compiler scope unchanged. The caller retains existing diagnostics/assertions.

## Mandatory compliance checklist

- [x] Read actual ancestor/root/nested instructions and relevant plans, workflow
  skills, impact and retention policies in full; preserve unrelated edits.
- [x] Reproduce with authenticated old tools/inputs; record owner/invariant and
  compare source/projected, inline/callable, native/legacy and level boundaries.
- [x] Keep `.B`, numerical contracts, default options and PU ownership intact;
  no unchecked projection/commit-state shortcut or peer activation.
- [x] Review each touched function's contract, architectural comments, names,
  spaces, inline-method rule, owning/borrowed lifetime and failure behavior.
- [x] Focused positive, malformed/partial/wrong-owner and no-mutation checks,
  repeated invocation/PU turnover, actual independent re-entry and C emission.
- [x] Preserve immediate mapped before/after boundaries, separate `-st -src`
  dumps with exact stems and raw diffs; authenticate prior-reader comparisons.
- [x] Build/link normal be/be.so, wopt.so, ipl.so, lno.so and lw_inline, inspect
  symbol/dependency closure and exercise applicable actual driver loading.
- [x] Validate representative native/legacy O0–O3 pipelines and affected existing
  consumers; reuse authenticated expensive producer evidence where unchanged.
- [x] Enumerate every changed/untracked file and record manual compliance;
  complete syntax/space checks and `git diff --check`.
- [x] Retain immutable durable receipts/checksums, independently reopen final
  paths, commit explicit coherent paths locally, no PR/push.

## Evidence and progress

Fresh staging: `/private/tmp/open64-drr3-reentry.tw7qhvc3`.
Baseline receipt: `ai-optimization/drr/drr3-fhe/sha256-d7b9d103ee0bed8f468a9c19f1a51e5820d90882f7e57308c96d3294a39466b8`.
The retained producer is unchanged; authentication and exact reproduction are
recorded before implementation. The implementation is committed locally as
`9bde878979`; local validation, immutable promotion and independent final-path
reopening passed. The final continuity-document update records that closure;
no PR or push is part of this milestone.

The first projected-slot repair still rejects the frozen image. Its final store
has the correct pointer ST/TY, but the optimizer represents the RHS in a
machine-typed U8 preg. Exact pointer TY identity on that RHS is not a WHIRL
requirement; pointer stores consume a compatible pointer-machine value. Keep
source tensor RHS identity exact, and check pointer-channel store width/type
through the existing WHIRL result/descriptor semantics. Computed preg results
and direct pass-through handle loads are representative variants of the same
physical ABI. A scalar of different width and an incorrect destination/type
remain rejecting boundary cases. No arithmetic or implicit tensor retype occurs.

## Packed initializer consumer boundary

Successful admission exposes invalid generated C: an ordinary byte-array symbol
whose INITV chain contains multiple typed fields is printed as its first scalar
(e.g. an array initialized by `1U`). The generic lowerer already preserves the
entire packed object in mapped WHIRL, and `be/cg/cgemit.cxx::Write_INITV` emits
those typed entries and repetitions as consecutive target bytes. Rewriting old
images or adding descriptor-name logic would lose that existing representation
contract. The owning `whirl2c/init2c` consumer must print the same object bytes.

Extend that existing initializer service only for a flat, one-dimensional
integer-byte array with integral ZERO/ONE/VAL and PAD entries. Preflight bounds,
chain progress, repeat/size arithmetic and target byte order before emitting
anything for the object. Use existing TCON conversion and literal printing;
stream target-order bytes without interning new types/constants or editing
INITV/INITO rows. Preserve the ordinary BLOCK, string, struct, scalar and
relocation paths. Unsupported packed entries and overlong/cyclic chains must
produce an explicit diagnostic, not a partial apparent initializer. This is
faithful source printing, not layout/optimization policy or a new binary ABI.

Validate descriptor/scalar images from unchanged old optimizer inputs, signed
and multiwidth/repeated/padded constants against compiled byte oracles, ordinary
BLOCK/string controls, malformed packed refusals and fresh source-to-optimizer
re-entry. Current qualification uses the existing X8664/n64 scaffold; target
hardware behavior and performance are not inferred from host C compilation.

## Re-entering the VHO phase

The next actual backend re-entry rejects projected call-input handle loads as
source-tensor escapes. The language VHO already honors
`PU_has_very_high_whirl`, but the DSL VHO wrapper always runs its source gate
and source candidate pipeline. The traditional flag alone does not identify a
DSL representation state, and program-commit eligibility is not proof of a
generic callable projection.

At the existing active-PU DSL driver boundary, recognize an owned runtime
projection only when no executable DSL carrier remains. Before returning the
unchanged tree to ordinary language VHO, require existing shared lowered-row,
runtime image/physical ABI, program image and active boundary checks and
mandatory entry consumption. Committed program-interface images additionally
retain their physical lowered-form check. Its null-initialized hidden-result
contract differs from the generic output-only ABI, so it is not imposed on an
old generic image. This is verification at O0 through O3, not a new
optimization or an enlarged scope. Preserve the strict source pipeline for
unprojected or still-high-level PUs; a partial projection cannot bypass it.
Explicit CUDA output/application requests on a terminal handle image must
diagnose that source semantics are required. No target/PU name or journal is
used to select this path; no commit marker, row, type, node or option is added.
Actual independent optimizer re-entry, followed by ordinary C emission, is the
positive control; source/native and legacy producer pipelines and the existing
malformed projection tests bound this generalization.

The shared result admission also treats program-commit state as eligibility:
nonempty program rows still undergo the existing physical program verifier;
an empty mapped eligibility flag cannot suppress generic/source result checks.
The focused malformed-width case explicitly exercises that contrasting state.

## Impact and validation scope

Register the exact initializer consumer and re-entry harness in the existing
impactful-test manifest; require actual mapped/compiled replay rather than an
unknown-file classification. Preserve conservative transaction escalation for
the shared verifier. For this patch, the reviewed implementation is read-only
and the actual source-to-terminal frontend/full-WOPT dumps match the prior
baseline at all 32 boundaries. The full FHE materializer/checkpoint producers
are unchanged; their checkpoint driver returns before generic DSL lowering.
Reuse their authenticated terminal images and rerun the affected reader/emitter
and host ABI consumers. A changed backend digest is retained as a new consumer
identity, not described as a fresh complete materialization producer. Numerical,
transaction, miniature publication, syntax/layout and link lanes remain required.

## Local results and reproducible commands

Run with the normal linked backend components on `LD_LIBRARY_PATH`, the native
frontend on `PYTHONPATH`, and the pinned Linux validation image:

```sh
python3 -B osprey/torch2whirl/python/tests/drr2_driver_test.py <fresh-driver> \
  --build-root <build> --full-wopt
python3 -B osprey/be/vho/tests/dsl_callable_reentry_test.py <fresh-reentry> \
  --build-root <build> --previous-receipt <authenticated-prior-receipt> \
  --optimizer-root <fresh-driver>
```

| Boundary | Observed result |
| --- | --- |
| Prior tool/input authentication and reproduction | Old ordinary emitter refuses at the original source-result admission boundary |
| Fresh source pipeline | 16 FX/callable, native/legacy, O0–O3 full-WOPT vectors; all four normal backend plugins loaded |
| Compatibility with prior source pipeline | All 32 frontend/full-WOPT full mapped dumps exactly match the prior receipt |
| Actual optimizer-image re-entry | 32 frozen/fresh vectors; ordinary C compiles both before and after independent backend re-entry |
| Executable behavior preservation | All 32 C/header pairs are exact except the existing C translation-time comment; complete raw diffs retained |
| Independent mapped readers | Previous/current readers agree on every re-entered output and focused image |
| Active boundary/PU turnover | Three PUs, computed preg and pass-through result channels, restored malformed widths/destinations/formals/positions/returns, wrong owner and empty commit eligibility |
| Read-only admission | Immediate before/after `.B` and full `-st -src` dumps byte-identical |
| Packed target bytes | Compiled oracle passes for signed/unsigned mixed-width/repeated/padded arrays plus unchanged BLOCK/string controls |
| Malformed/unsupported packed data | Oversize, cyclic, float and relocation variants explicitly refuse |
| Terminal CUDA request | Explicit source-planning request refuses without publishing a device image |
| Existing contracts | Lowering, shape, three FHE fixtures and six numerical contract families pass; nine numerical invocations preserve explicit unknown timing; eight ordinary reference-write vectors pass |
| Common and publication contracts | CKKS transaction, view retirement and miniature checkpoint publication pass |
| Syntax/layout and impact selector | Native syntax and six target-layout configurations pass; 14 selector tests pass with no unknown changed files |
| Component closure | be/be.so, wopt.so, ipl.so, lno.so, lw_inline and whirl2c link; NEEDED entries unchanged; no builder/Json symbol leakage |
| Cached FHE consumers | Native/legacy C and host traces unchanged; 147 operations each, six representative failure positions each, and unguarded terminal refusal preserved |

Re-optimization legitimately adds/rebuilds traditional stack-segment, base and
preg bookkeeping. Its full raw `.T` differences are retained rather than erased;
the read-only admission pair is the exact image no-op, and the independently
emitted C/header comparisons establish unchanged executable spelling across the
optimizer re-entry. No mapped dump is normalized.

At the re-entry milestone, the broad default `dsl_builder_contract_test`
retained a pre-existing failure:
`admission accepted an unsealed legacy fixture`. The authenticated old and new
executables both return 1 with byte-identical full output. Its focused callable,
CKKS and view modes pass independently. This work neither repairs that unrelated
fixture expectation nor claims a clean broad-builder suite. The subsequent
[fixture-only sealing repair](AI-COMPILER-BUILDER-SEALING-EXPECTATIONS.md)
resolves it and qualifies the full builder suite; the historical receipt remains
immutable. Intermediate
invocation/setup attempts, the original phase failures, and the initial blank
legacy diagnostic are retained; new packed refusals use the normal compiler
user-error service so they remain explicit.

Qualification is Linux amd64 emulation with the existing X8664/n64 scaffold.
The inherited `.B` ELF machine placeholder does not establish MIPS qualification.
There is no ciphertext inference, GPU correctness, target hardware or performance
claim. Legacy producers/defaults and both-owner retirement review remain separate
gates.

## Durable evidence and final review

The primary immutable receipt retains both tool versions, source snapshots,
before/after images and full dumps, raw differences, all accepted and failed
attempts, byte-oracle sources/executables, commands and the nine-file code
review. The supplemental receipt retains the independent offline proof and
the final eleven-file compliance review, including the two continuity documents.

- [Primary receipt](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-reentry/sha256-5ab89dbebe43c52fe716565677f0792938cafe6af0b5dcc33cf8de0e41d80668/receipt.json)
- [Actual re-entry mapped before/after diff](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-reentry/sha256-5ab89dbebe43c52fe716565677f0792938cafe6af0b5dcc33cf8de0e41d80668/traces/callable.optimizer-reentry.before-after.raw.diff)
- [Read-only admission no-op diff](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-reentry/sha256-5ab89dbebe43c52fe716565677f0792938cafe6af0b5dcc33cf8de0e41d80668/reentry-qualified/focused/callable.reentry.before-after.raw.diff)
- [Source-pipeline compatibility](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-reentry/sha256-5ab89dbebe43c52fe716565677f0792938cafe6af0b5dcc33cf8de0e41d80668/reports/source-driver-baseline-parity.json)
- [Independent final-path proof](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-reentry-final-path/sha256-ff2eb30a92fc3c757a791ff46df7c05b9e1bbe037aa9efc802c60143c2519bb4/reopen/verification.json)
- [Final file-by-file compliance](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-reentry-final-path/sha256-ff2eb30a92fc3c757a791ff46df7c05b9e1bbe037aa9efc802c60143c2519bb4/final-compliance.json)

The independent replay used the pinned image with networking disabled and only
retained tools, sources and inputs mounted. It authenticated 3,354 files and
reopened 87 unique mapped images, reran four native/legacy O0/O3 optimizer
re-entry cases, checked prior-reader agreement and compiled-source parity,
executed the packed byte oracle, repeated all four packed refusals and the old
admission refusal, and regenerated/executed both 147-operation cached host traces.
No live checkout or build cache was mounted.

The first two replay attempts caught a source-availability mismatch in early
cached FHE dumps: `/out/capture/secure_resnet20.py` and
`/evidence/native/secure_resnet20.py` were absent when those early dumps were
made. With authenticated sources at the recorded paths, both complete dumps
match the prior immutable receipt exactly. The accepted replay authenticates
those complete reference traces through the inherited manifest and uses exact
input-stem output names in separate trace directories. The incomplete early
dumps, complete source-interleaved dumps, raw differences and failed harness
attempts remain retained. No `.B`, dump or generated source is normalized.
