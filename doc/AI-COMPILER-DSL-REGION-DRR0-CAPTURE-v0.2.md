# DRR0 reproducible capture and decision review v0.2

This follow-up implements the remaining reference work under PR 329's
[retirement plan](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#dsl-region-retirement),
starting from `7c47bb00deb356f56b7848f2bc284a53169a600a`.
It authorizes neither producer migration nor deletion of legacy validation.

## Pre-implementation rationale and checklist

The common invariant is a baseline produced by unchanged frontend/compiler
sources with authenticated inputs, options, target and tools. Historical image
acceptance does not establish a reproducible producer. Add a small Bottleneck
fixture with reduction/spatial/expansion convolutions and both identity and
projection shortcuts; compare the existing BasicBlock and prefill/decode
fixtures through their actual native producer. Cached decode differs by its
explicit mutable state/effects. Neither a source class name, tensor shape nor
an observed writer establishes an independent semantic profile or permission.

- [x] Reconfirm unchanged root instructions and read the applicable
  `osprey/torch2whirl/AGENTS.md` fully; use the impact and artifact policies.
- [x] Keep production capture, native construction, `.B` encoding and compiler
  behavior unchanged; authenticate any build-only overrides explicitly.
- [x] Pin deterministic model weights and sample inputs, complete command and
  environment, source revision/hashes, native bridge/reader and container.
- [x] Reopen every capture in a separate `ir_b2a -st -src` process; retain
  source, mapped image, payloads, raw diagnostics and repeated-run differences.
- [x] Distinguish historical provenance that can be recovered from facts
  established only by a fresh capture; do not invent missing original options.
- [x] Identify required profile/result and K/V state-authority decisions,
  existing owners, recommended contracts, limitations and negative tests.
- [x] Review every touched file, accurate comments, spaces, isolation, focused
  validation, immutable publication and final-path verification.
- [x] Commit coherent local work only; no push or PR.

## Results and remaining decisions

The native producer is unchanged. A fresh corpus covers all six contract forms,
plus the supported callable CNN route. The v0.1 freeze and compatibility cleanup
receipts remain immutable. DRR0 still needs the owner decisions below; this
capture does not authorize DRR1 or close DRR1-7/C1.

## Captured corpus and provenance

| Case | Fresh mapped evidence | Comparison with the historical input |
| --- | --- | --- |
| Bottleneck | Two `cnn.bottleneck.v1` rows; seven Conv/BN pairs cover two reduction/spatial/expansion paths and one stride-two projection. The first shortcut is identity. | Newly captured missing form; CPU FP32 fixture with seed 329, explicit nonuniform input and retained weights. |
| LocalResNet | Two inline `cnn.basic_block.v1` rows, identity and projection; input `[1,3,64,64]`. | Generated source is byte-identical to the frozen source. Original random initialization seed/invocation cannot be recovered; the new seed-329 payload is a separate baseline. |
| Prefill | One `transformer.prefill.v1`, two `transformer.decoder_layer.v1`; input provider supplies int64 `[1,8]`. | Source and complete safetensors payload match the historical bytes. Current producer, options and tool identities are authenticated; the original invocation remains unknown. |
| Decode | One `transformer.decode.v1`, two `transformer.decoder_layer.v2`; six source inputs, four declared cache objects and four MODIFY effects. | Source and complete safetensors payload match the historical bytes. This reproduces declared state/effects, not independently authorized layer ownership. |
| Callable ResNet20 | Six PUs, nine calls, five specialized BasicBlock definitions with declared REGION rows. Plaintext source capture only. | Uses the existing supported multi-PU source path. LocalResNet explicitly refuses multi-PU capture; its failed attempt is retained and publishes no `.B`. No encrypted execution or FHE conversion is claimed. |

The new comparison authority is the fresh corpus, with raw images and hashes
in [the v0.2 reference manifest](AI-COMPILER-DSL-REGION-DRR0-REFERENCES-v0.2.json).
Historical files remain historical-input-only references. Identical model source
or payload cannot identify an original compiler revision or option vector.
The original three sources were matched exactly; deterministic Llama parameter
initialization explains the two matching payloads. The old ResNet source did
not seed its weights. No historical producer fields have been filled by inference.

The current producer starts at `7c47bb00deb356f56b7848f2bc284a53169a600a`, with
new test sources identified separately by digest. Common producer objects and
`libcomutil` were forcibly recompiled, then the Python bridge was relinked.
The copied Python package was checked byte-for-byte against this checkout.
The existing JsonCpp archive is a pinned binary dependency, not claimed as a
fresh build. Exact commands and source/header, object, tool and configuration
hashes are retained in `logs/` and `reports/build-inputs.json`.

The offline Linux amd64 environment uses Python 3.8.10, PyTorch 2.4.1+cpu and
the pinned image `b18b7676ae388026312993b0a299c4ca6ca36999444f337f6826ea5ff1e8f577`.
The configured build target is X8664; the unchanged bridge initializes `n64`.
Its legacy mapped carrier is ELF64, `EI_DATA=1`, `e_machine=10`, `e_flags=0x10`.
These actual identities are frozen, not represented as a newly qualified x86,
RISC-V or GPU code-generation target. Capture options are native backend,
`forward`, verification enabled, source precision, explicit single/multiple PU
mode, seed 329 and one CPU thread. Source input providers override CLI-style
sample shapes where present. Eager outputs are PyTorch CPU reference data;
generated-code correctness, device timing and performance remain unverified.

## Repeatability and compatibility rules

Each of five cases was produced twice in a fresh process and reopened by a
separate `ir_b2a -st -src`. Complete dumps, side payloads, inputs, weights and
eager outputs agree exactly. The pinned pre-cleanup matching-ABI reader accepts
all five images and produces byte-identical dumps to the rebuilt reader.
The reader identity is `62e8a91a592d763e0ab41bb211ec9b338f016da40fc271c1b813074309773e73`.

Raw `.B` repeat equality is **false for four single-PU cases** and true for
callable ResNet20. Do not substitute dump equality for that fact. A compiled
probe and the current writer/record definitions account for every differing byte:

- `TY` has size 40 and named fields end at byte 36; only tail padding differs.
- `PU` has size 32; only alignment bytes 13-15 and 23 differ.
- Global `ST`, `INITO` and `ST_ATTR` index-zero rows are reserved by
  `New_Scope(..., reserve_index_zero=TRUE)` and are not live entries.

`ir_bcom.cxx` writes entire table records, including those bytes. The audit
requires identical table directories, measured row sizes, every other image
byte, complete dumps and payloads. It rejects unknown differences and has
negative tests for a changed ELF header and a live TY field. The complete raw
byte list is retained in `reports/repeat-audit.json`; no image was normalized or
rewritten. This narrow ABI-specific comparison rule is not a writer repair or
permission to ignore arbitrary table members. A new layout requires new review.

Raw manifest diffs are also retained: manifests contain opaque process-local
handles, so whole-manifest byte equality is not the repeatability oracle.
Historical-to-current raw dump diffs remain visible. They include changed source
paths, payload filenames, current entry naming and type numbering/alignment;
no historical/current whole-image equivalence is asserted.

Validation passed: 13 linked native API tests, 56 FX/prefill/decode tests with
PyTorch present, ten captures and independent reopens, five previous-reader
reopens, topology/state-row and live-byte audits, two audit mutation negatives,
and refusal of nonempty capture output without modifying any existing file.
The source-level backend isolation scan finds documentation only. Existing
compiler warnings and the emulated CPU's NNPACK fallback warning are retained;
no invalid-target diagnostic was emitted by the capture lanes.

## Decisions required before DRR1

The subsequent [v0.3 contract review](AI-COMPILER-DSL-REGION-CONTRACT-REVIEW-v0.3.md)
provides concrete recommendations for these decisions and the DRR1-A through
DRR1-D gates. It proposes native entry declarations and explicit state/value
joins, and records the functional-append operand/result gaps that the existing
capture does not prove away. Owner acceptance and implementation remain open;
this link changes neither the frozen corpus nor its qualification claims.

These are recommendations and review questions, not approved new encodings.
The [v0.17 design](AI_compiler_optimization_design_v0.17.md) forbids replacing
REGIONs with another permanent source-group registry. Retain the old producer
and verification until the independent contract is reviewed and proved.

| Decision | Evidence and recommended boundary | Review owners / required negative |
| --- | --- | --- |
| P1: How is a required profile selected? | Python currently selects tiny prefill/decode by object/config attributes. Native named checks dispatch from REGION contract rows. A durable admitted entry/operator contract must select mandatory checks before optional PREOPT at `-O0`; a successful pattern match, name, shape, comment or missing REGION table cannot select it. Ordinary legal CNNs remain generic when no optional pattern matches. | Frontend/DSL and native WHIRL owners: select the smallest existing typed entry/call/operator attachment that carries profile ID/version and required roles. If none suffices, review a minimal versioned extension without changing existing `.B` layout casually. Missing/disconnected layer must fail a declared strict profile; renamed valid CNN must remain legal. |
| P2: What identifies required inputs and results? | Derive first uses, definitions, all real escapes, aliases, source positions and designated result from executable WHIRL and independently admitted bindings before comparing old rows. Prefill's single no-alias final result differs from cached decode's source tuple and state-update protocol. Callable CNNs retain actual/formal/return or hidden-result ABI. Existing PU-source identity is provenance, not profile authority; program-interface plans are transient runtime ABI work. | VHO/PU-interface and frontend owners: define result/role binding and supported control-flow proof. Reject detached/foreign symbols, same-shaped substitutions, ambiguous or conditional definitions, hidden escapes and absent no-alias evidence. Do not generalize v1 RESULT ordinal zero to every contract. |
| S1: Who may access K and V? | Persistent state rows carry `(id, kind, owner_pu_st, st, name, flags)`; effect rows describe actual users and order. They do not carry a layer owner or authorized access set. Existing Attention operand roles can join actual K/V bindings but observed effects cannot grant permission. Define independent PU-qualified profile/layer-to-state role and authorized operation/access bindings, with explicit unique/shared policy. | DSL/WHIRL, VHO and state/runtime owners, with FHE owner review at the shared retirement boundary: choose representation after auditing existing call/operand contracts. Do not repurpose reserved row fields without compatibility review. Reject swapped K/V, unauthorized cross-layer access and same-shaped aliases; admit legitimate independent caches and explicitly authorized sharing. |
| S2: What transition is mandatory? | Distinguish functional append, required MODIFY versus READ, valid length/capacity, execution-path order and required result publication. Source decode is functional append, while native declarations currently model MODIFY. The scalar `DSL_TRANSFORMER_DECODE_PROFILE` query checks geometry/lengths, but repository call sites are contract tests only; ordinary program gatekeeping does not invoke it automatically. | VHO and runtime/state owners: define mandatory dispatch and binding to actual entry inputs and Attention nodes. Reject missing/duplicate/reordered updates, wrong position, omitted result, stale length, wrong access kind and cross-path order. Keep runtime lease/epoch/publication checks. |
| L1: Where do proofs live and when do they expire? | Use existing PU-local common services for facts; VHO owns required checks/discovery and WOPT supplies CFG/SSA facts when needed. Recompute after cloning, redirection, re-emission or lowering. New cross-PU inference belongs to IPA under `-ipa`. Keep matches transient in owning pools; comments never define their lifetime. | VHO/WOPT/IPA owners: define the straight-line proof subset and refusal/diagnostic behavior for unsupported control flow. Verify rollback, no stale bindings and level/scope boundaries. |
| C1: What authorizes a producer switch? | DRR1 needs same-PU independently derived interfaces and old/new comparison; DRR2/3 need joint CNN/FHE acceptance before production assertion changes. All legacy rows, including declaration-only escapes, remain obligations on old images. Native EH/MP/unmanaged REGIONs retain driver/RID lifetime. | DSL and FHE owners must approve the shared-boundary comparison. Exercise comment removal/renaming, bad mapped rows, clone refusal, deferred output and independent PU retirement; keep DRR7/C1 open. |

The next action is review of P1/P2 and S1/S2 representation and authority choices.
This task identifies them; it does not silently approve an attachment, invent
layer ownership or remove a semantic check. The remaining review gates are
architectural decisions, not sandbox or security-tool rejections.

## Evidence and compliance

The immutable receipt is under
`/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr0-capture-v0.2/sha256-d031d7317761a1bc067c2f5177825508e5c3938afa4ac3415b15f72e85a1a9c1/`.
The primary trace is `qualified/bottleneck/bottleneck.T`; raw `.B`, matching
payloads, source snapshots, CPU reference tensors, commands, failed attempts,
ABI probe, repeat/previous-reader reports and checksums are retained together.

| Changed file | Manual compliance review |
| --- | --- |
| `python/tests/models/drr0_bottleneck_model.py` | Deterministic CPU FP32 source only; accurate architecture/class/function docstrings, ordinary tensor storage and both shortcut cases. No compiler policy or new dependencies. |
| `python/tests/drr0_native_capture.py` | Accurate helper contracts, fresh-directory refusal, explicit options/seeds, model/input mutation checks and truthful eager-only qualification. Uses existing native verifier/writer and abort ownership. |
| `python/tests/drr0_reference_audit.py` | Bounded current-ABI inspection, precise unused-byte allowlist with measured guards, raw differences and live-field negatives. No production image rewriting or independent-authority claim. |
| This report and v0.2 reference manifest | Exact identities, new-versus-historical provenance, repeatability limits, pending owner decisions and immutable receipt pins. |
| AI implementation plan | Updates the DRR0 evidence status and preserves all open retirement gates. |

No new/modified C++ production file, class method, mapped schema, backend
library dependency, phase option or allocation owner is introduced. The inline
method and C++ contract-comment rules therefore require no production edits.
