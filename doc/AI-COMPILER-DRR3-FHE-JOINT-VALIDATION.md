# DRR3 joint FHE validation

This milestone continues the DSL REGION retirement plan in
`AI-COMPILER-DSL-REGION-COMPAT-CLEANUP-v0.1.md` from local commit
`80a434e38defaae692299adae3550b6b5728dc42`. It checks compiler conversion,
materialization and publication. It does not qualify encrypted execution,
hardware performance, or a change to producer defaults.

## Pre-implementation rationale

The invariant is executable, owner-qualified value identity across source
conversion, formal retirement, specialization, expansion and public handle
publication. A descriptive COMMENT or managed REGION wrapper cannot substitute
for that identity. Legacy wrappers and native typed declarations differ in
their structural admission evidence, while tensor operands, call ABI roles,
source contexts and final result obligations remain shared. Unsupported escapes
and inconsistent owner/value joins must refuse before publication.

The existing frontend owns capture declarations; VHO owns PU-local conversion
and lowering; driver-owned whole-file checkpoint services own traversal and
publication. Existing common transactions own reviewed atomic mutations.
No new cross-PU authority, persisted layout, opcode, type encoding, numerical
policy, provider contract or library dependency is introduced. Any failure will
first be classified against these owners and a representative contrasting case.

Validation starts with linked conversion/materialization/runtime fixtures and
publication failure tests, then authenticates historical inputs and checks
legacy and native full-model boundaries. A frozen historical terminal image is
a compatibility input, not proof of fresh native materialization.

### Control-only link repair rationale

The selected standalone simplifier-control fixture reproduces undefined
`PU_INFO_STORAGE` constructor/`Release` references. The file-scope builder owner
creates static initialization/destruction roots even when the linker discards
every program-construction function. Governing invariant: querying or setting a
construction control must not require activating native PU storage. Real
program construction, replacement and abort must retain the existing owner,
pool/WN-frame protocol and destruction responsibilities. These are different
lifetime needs within one builder service, not separate owner implementations.

Defer construction of the same static owner to first program-storage use through
a private accessor. Its constructor remains allocation-free; only the existing
`Begin` opens a real pool, and existing reset/abort still calls `Release` before
ending the WN frame. Do not stub storage cleanup, ignore unresolved symbols,
add backend linkage to the control fixture, or broaden a pool audit. Validate
the original control-only link, full native capture, repeated begin/abort/PU
turnover, and exact old/new image/payload parity. The compiler-only materializer
does not link frontend builders; its existing input/binary fingerprints remain
authoritative rather than rerunning it because a frontend test changed.

## Mandatory compliance checklist

| Requirement | Completion evidence |
| --- | --- |
| Read applicable root and nested instructions in full | Root AGENTS.md, frontend AGENTS.md and workflow instructions read before editing their scope |
| Semantic family and owner rationale before repair | Above; refine here before each implementation repair |
| Preserve mapped `.B`, ELF, opcode, type and row contracts | No representation/reader/writer changes; old complete image passes current collection/audit/C compilation |
| Preserve legacy behavior and producer defaults | Four paired variants pass; legacy assertions/defaults unchanged |
| Preserve phase, optimization-level and PU/pool boundaries | Existing owner/protocol retained; test audit is read-only within driver-selected PU; no optimization added |
| Accurate function and architectural comments, naming, spaces and inline methods | Review includes shared guard declarations/definitions and test functions; no new member methods; narrow legacy-file scope retained |
| No new backend dependencies; normal components link and load | Initial six-component baseline exact; repaired components rebuilt with link/symbol/load evidence; no new library dependency |
| Immediate before/after `.B`, separate `-st -src` `.T`, raw diffs and sources | All matrix boundaries retained; 16 owner before/after dumps exact, raw-byte differences classified |
| Focused positive, refusal and rollback/publication tests | Boundary matrix, six interface-plan negatives, single/group lowering and six publication cases pass |
| Immutable evidence, receipts, checksums and final-path reopen | Immutable primary receipt and independent final-path proof passed: 3,256 files, 70 unique mapped images, fresh emitted-C execution and all 294 failure positions |
| Enumerate every tracked/untracked milestone file, review and diff-check | Fifteen files manually reviewed; `reports/compliance-final.json`, syntax/space checks and diff-check |
| Explicit-path coherent local commit, no PR | Implementation commit `9a42f7d897`; separate final documentation/evidence closure; no PR |

## Evidence and status

Accepted durable evidence and proof are linked below. The original staging
directory is `/private/tmp/open64-drr3-fhe.a_n324kf`; it is not the sole accepted
copy. Historical S6-0c and
S6-0d/D4 inputs are read only and remain unchanged. Joint DRR3 acceptance
and both-owner default-switch approval remain separate gates. This milestone
can complete the joint compiler checks without changing those defaults.

## Reproducible focused boundary protocol

The existing production FHE capture certification retains its legacy REGION
assertions. A separate test producer accepts an explicit legacy/native mode and
normal/absent/misleading descriptive notes. It authenticates the retained model
source and safetensors, restores every exported parameter and inference running
statistic, and requires byte-identical regenerated payloads. PyTorch's unused
inference batch counters are explicitly zero and recorded; this is not a claim
to recover an original trained checkpoint. Each process loads the same pinned
source pathname, rather than normalizing source-path differences out of reports.
The capture binary becomes visible only after payload and report checks.

Run in the pinned Linux environment with the native frontend on `PYTHONPATH`
and the normal backend components on `LD_LIBRARY_PATH`:

```sh
python3 osprey/torch2whirl/python/tests/drr3_fhe_joint_test.py <fresh-output> \
  --source <authenticated-secure_resnet20.py> \
  --payload <authenticated-secure_resnet20.safetensors> \
  --ranges <authenticated-range-manifest.json> \
  --backend <build>/osprey/targdir/be/be \
  --reader <build>/osprey/targdir/ir_tools/ir_b2a \
  --interface-test <build>/osprey/targdir/ir_tools/fhe_runtime_lower_contract_test \
  --auditor <build>/osprey/targdir/ir_tools/dsl_executable_interface_audit
```

The four variants each pass source integrity, six-PU/nine-call/129-argument
capture, conversion, projection and ten-PU complete-signature specialization.
Conversion preserves the historical folded-payload digest
`045a3bf1ac9967bcc8e962ec198179549e6a8beba91ba96195bae1a0452d8ffe`:
13 physical Conv/BN definitions, 21 contextual folds, 42 converted tensors
and 19 calibrated ReLU contexts. Projection retires 48 physical formals and
80 call actuals. Source structure and conversion reports agree exactly across
all four variants. Separate `traces` directories prevent case-insensitive
`.T`/`.t` collisions. Every immediate image and raw before/after dump diff stays
available; a normalized or comment-stripped dump is not the retained evidence.

The additive `projected` mode of `dsl_executable_interface_audit` collects all
134 physical call operands before reading source projection rows. It then
matches 49 source inputs and nine hidden results by exact caller/callsite,
handle, type and direction. The remaining 76 operands are threaded resource
inputs. Existing `DSL_Program_Interface_Validate_PU` owns final ordinal and
retirement/binding checks. The source-row ordinal is deliberately not a final
physical argument ordinal after retirement. No new ordinal policy is added to
the auditor. Repeated ambiguous handle actuals, unprojected source operands,
scalar specialization arguments, indirect calls and control flow refuse this
bounded mode; this is not a general terminal CFG verifier.

Audit scratch is a bounded invocation-owned vector, destroyed before the reader
releases the selected PU. The driver continues to own symtab/map/pool turnover;
no production pass gains cross-PU traversal. Existing source/region audit modes
remain distinct. The audit changes no production lowering or persistent IR.
The separate builder repair above only defers construction of its existing owner.

The matrix also checks missing calibration, a wrong calibration digest, stale
conversion output, late interface failure at PU five, unauthenticated capture,
and rejection of a source image by the projected-only audit. Failed conversion
or interface attempts publish no final/temporary binary; a stale conversion
preserves the existing binary, folded payload and report checksums.

The owner repair passes the original control-only link and all 364 native
frontend unit tests (seven optional skips: six unconfigured tensor-source
tests and one absent ACE source checkout). Existing structure/region audit
reports remain byte-identical for all 30 retained CNN captures (60 comparisons).
The real builder's three begin/begin/abort, two-PU lifetime images are also
byte-identical before/after the repair.

All 16 capture/conversion/projection/specialization full dumps are identical
before/after the owner change. Raw binaries are retained separately: they are
not universally byte-identical. Every differing byte is classified as an unused
index-zero ST/INITO/ST_ATTR row or current-ABI alignment padding, not an IR
field. A native layout probe verifies TY size 40, flags_ext ending at byte 36,
and PU lexical level at byte 12 with misc at byte 16. An unchanged old builder
repeat exhibits the same classified variation. No binary is normalized and no
reader/writer or table layout is changed. The full materializer consumed its
original frozen input with the authenticated pre-guard-repair compiler. The
subsequent guard repair is a downstream terminal consumer of that exact
materialized image. Preserve both tool versions and their producer/input joins;
this does not claim that the new backend reran full materialization or that a
regenerated capture is byte-identical.

The legacy six-PU runtime path requires its already-materialized 114 operation
rows. A pre-materialization native input must not be treated as that checkpoint;
the production finalizer correctly rejects it. Likewise, the operation-apply
fixture's simplified failure callback is not a publication guard, and ordinary
`whirl2c` correctly refuses its intermediate image. These refusals are retained
as phase-boundary evidence; neither verifier is weakened.

The legacy production certification script pinned the superseded provider
digest `5c7c072b...`. The authoritative current C++ provider contract and the
authenticated S6-0c package both require `48617ea1...`. The test now aligns its exact
pin with that approved package, preserving its bad-digest, stale-output and
auxiliary-publication refusals. This repairs a stale test prerequisite; it does
not alter provider approval, numerical policy, or accepted mapped layouts.

## Full acceptance lane

The source-to-specialization matrix does not imply complete materialization.
The fresh native production tail uses the same authenticated provider manifest:

```sh
be -FHE:materialization_checkpoint=secure_resnet20.ckks_ops.B \
  -FHE:materialize=on:bootstrap=manual:provider_manifest=ace-ant-subset-capability.json:provider_sha256=48617ea13ac68540f8bc9a2c179811951e5c48a1d252386e38ef4980c3a948a6 \
  secure_resnet20.specialized.B
ir_b2a -st -src secure_resnet20.ckks_ops.B traces/secure_resnet20.ckks_ops.T
python3 osprey/be/vho/tests/fhe_ckks_complete_checkpoint_audit.py \
  traces/secure_resnet20.ckks_ops.T <native-output>
be -FHE:checkpoint=secure_resnet20.public.B \
  -FHE:convert=on:strict_o0=on secure_resnet20.ckks_ops.B
```

The full lane must reopen the terminal image, check complete source consumption,
emit ordinary C through unchanged `whirl2c`, and compile/run that source with
the existing trace and standalone ABI mock. Retain selector/evaluator failure
paths and wrong ordinal/resource/coefficient/handle refusals. Such execution
qualifies compiler/public ABI behavior, not ciphertext inference or hardware.
The retained `finish-native.py` records exact commands and diagnostics for this
lane. A historical complete CKKS image is separately consumed by the rebuilt
collector, strict C11 compiler and complete-image auditor as compatibility
evidence; it does not replace the fresh native producer.

## Callee failure propagation repair rationale

The fresh grouped checkpoint completes 147 operations on success but fails the
selector-74 injection: a callee returns a null hidden result and its caller
continues, eventually publishing a non-null entry result. S5 already installs
null-result call guards; S6 grouped lowering omits them. Runtime status-returning
operations and void source callees differ in their failure channels, but both
must stop before consuming a failed result. Reuse the existing S5 physical
null-initializer/guard protocol in the shared FHE standard-WHIRL service. Keep
S5's nine-call policy in its adapter; S6 derives the selected owner's call census
from managed call identities. Validate guards again at the final standard-WHIRL
boundary, independently of producer callback state. No emitter repair, new ABI,
image field or cross-PU mutation is needed. Retain the failing output and rerun
terminal lowering from the frozen accepted CKKS image, all failure injections,
legacy publication, normal component linkage and final-path inspection.

Terminal canonicalization removes managed callsite rows. Independent reopening
therefore needs the surviving physical ABI witness as well: a void call's
pointer-to-ciphertext output parameter identifies the same null-slot protocol.
The standard-WHIRL service owns this check, using ABI type identity and PARM
attributes rather than source names or descriptive comments. Managed producer
checks still require exact callsite/owner/callee coverage; terminal checks need
no retired rows. Ordinary void calls without the FHE output type are a
contrasting case and receive no extra failure semantics. Keep this bounded to
the current straight-line callable ABI, and reject its malformed physical
slots/guards rather than repairing them in the source emitter.

The final legacy certification also exposed a harness-only refusal: normal
`whirl2c` emission leaves an empty phase `.t`, so removing the staging directory
after moving the C/header fails. Preserve and checksum the phase trace instead.
The existing atomic C publication behavior remains intact; rerun only the
generated-C certification against its already accepted publication input.

The guard repair is required semantic lowering at `-O0`, within the active PU,
under the existing FHE checkpoint/strict-O0 controls. It follows complete handle
projection and the grouped/constant transactions; it introduces no optimization
or profitability choice. New guard WNs borrow the existing active WN pool and
copy the call's full source position. A late refusal invalidates the owning
checkpoint; this does not promise whole-PU rollback across separate commits.
The independent final gate is read-only and applies the guard obligation only
to the public ciphertext output ABI, without expanding compilation scope.

The ordinary non-FHE emitter contrast retains one successful FX case. Directly
re-entering generic callable optimizer images at source-shape admission refuses
before this final gate in both old and repaired tools (native O0/O2 and legacy
O2). Those images retain projected handles with source-interface rows. This is
an existing, separate generic re-entry limitation; it is not counted as a new
successful callable source-emission lane or repaired by disabling admission.
Raw diagnostics are retained in `generic-emission-parity-reviewed` and its
report. This describes the historical joint-FHE receipt; the subsequent
[generic re-entry repair](AI-COMPILER-DSL-REGION-DRR3-REENTRY.md) resolves that
boundary locally without weakening source admission or changing mapped layouts.
Ordinary `whirl2c` also writes its wall-clock translation time into one
header-comment line. Source comparisons retain the raw diff and permit only
that exact comment-line difference; they do not rewrite generated C or
normalize any WHIRL dump.

## Accepted compiler and host results

The final frozen backend consumes the exact fresh native CKKS checkpoint
`747db1205a1c45013543a33659c1680571012f291660129e667c20cdb1842752`
and publishes
`d7b9d103ee0bed8f468a9c19f1a51e5820d90882f7e57308c96d3294a39466b8`.
Both preliminary and final repaired outputs are byte-identical. The selected
plan still contains 146 groups, 33,367 retired events, 51 replacement blocks,
87 descriptors and 147 dynamic bindings. The terminal image contains nine
source-call null guards, no executable DSL computations and no REGION wrappers.

Ordinary generated C completes 147 selectors/evaluations with the exact old
success trace. All 147 selector and 147 evaluator failure positions stop at
the injected operation and leave the caller-initialized entry output null.
Wrong ordinal, missing resource, missing coefficient and wrong handle also
refuse under the standalone host ABI mock. The original unguarded terminal
image now refuses independently with `CFHELOWER-CALL-005`, even though its
managed callsite rows have been retired.

The legacy S5 path passes production publication, bad-provider, stale-binary
and blocked-auxiliary checks, all 294 generated failure injections and the
four mock contract refusals. Its lowered binary and complete dump are both
byte-identical to the pre-repair baseline. Dynamic operation kinds and input/
output dataflow match native execution; S6 static ordinals differ legitimately
with context specialization.

All 16 actual driver vectors (FX/callable, native/legacy, O0 through O3) pass
with full WOPT and the normal be/wopt/ipl/lno components loaded. The normal
backend/inliner dependency set closes, its NEEDED entries are unchanged, and
no frontend builder or Json library symbols leak into either product. The
frozen final `be.so` identity is
`a402387d92b642aa69b691b08c46d9a0717ae1571876a67ea5caa5953a038b7b`.

`guard-review` retains explicit `.before.B`/`.after.B`, full separate-reader
`.T` and unnormalized diffs for terminal lowering, the callee guard repair and
legacy parity. Failed/development attempts remain separately identified by
`reports/failed-artifact-map.json`. These results qualify compiler conversion,
materialization/publication and host ABI behavior. Ciphertext inference,
provider hardware, performance and a producer-default switch remain unqualified.

## Durable evidence and independent verification

Implementation is committed locally as `9a42f7d897`. The primary receipt
retains both compiler versions, authenticated source/payloads, all failed and
accepted attempts, exact before/after images, raw dumps/diffs, generated C,
component identities, commands, manual fifteen-file compliance review and
checksums. The final-path receipt joins the implementation and documentation
commits; no PR or push is part of this milestone.

- [Primary receipt](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-fhe/sha256-d7b9d103ee0bed8f468a9c19f1a51e5820d90882f7e57308c96d3294a39466b8/receipt.json)
- [Terminal mapped trace](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-fhe/sha256-d7b9d103ee0bed8f468a9c19f1a51e5820d90882f7e57308c96d3294a39466b8/native/traces/secure_resnet20.public-final.T)
- [Callee guard before/after diff](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-fhe/sha256-d7b9d103ee0bed8f468a9c19f1a51e5820d90882f7e57308c96d3294a39466b8/guard-review/callee-publication.before-after.raw.diff)
- [Independent final-path verification](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-fhe-final-path/sha256-8ccdd0def5b62ca1151dc9a49eb00d700cfd37da3fd484a7002c95ea15972114/verification.json)
- [Final file-by-file compliance](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr3-fhe-final-path/sha256-8ccdd0def5b62ca1151dc9a49eb00d700cfd37da3fd484a7002c95ea15972114/final-compliance.json)

Two isolated offline containers used only this retained receipt's tools, data
and replay sources, with no active checkout or build-cache mount. They
authenticated all 3,256 files, checked 70 unique mapped images (102 entries
including exact aliases), replayed four projected audits and the standalone
control fixture, regenerated/compiled C, executed all 147 operations and all
294 failure positions, reran mock contracts and rejected the original unguarded
terminal image. The emitted header is exact; C differs only in the existing
translation-time comment, with the complete raw diff retained.

The first final-path harness attempt selected a driver's `.t` phase trace as a
`.T` dump on a case-insensitive host. Its successful mapped-reader commands and
raw traces were preserved. The resumed harness selects only explicitly produced
`frontend.B`/`frontend.T` and `terminal.B`/`terminal.T` driver pairs. It reuses
a trace only when the exact successful independent reader command, input/output
paths and full expected checksum match. Both attempts and the correction remain
in the supplemental receipt; no dump is normalized and the primary receipt
remains immutable.

This closes the requested joint compiler/host checks. DRR3's producer-default
switch and both-owner review remain open. The separately recorded generic
callable optimizer-image re-entry limitation is resolved by the linked follow-up,
which rechecks these unchanged native/legacy terminal images, emitted C and host
traces. The original receipt and its historical failures remain immutable.
No ciphertext inference, provider hardware or performance qualification is claimed.
