# DRR2: staged CNN producer migration

Base: `c94327250b`. This implements the v0.17 retirement plan in staged local
commits. DRR3 joint FHE qualification still gates changing the legacy producer
default. No PR is authorized.

Current local status: the PU ownership defect is fixed by native publication
`c29ce57300`, and the existing callable CNN producer now supports the explicit
native selection. See [ownership and callable continuation](AI-COMPILER-DSL-METADATA-PU-OWNERSHIP.md).
The Batch B refusal and blocker narrative below records the historical boundary;
it is superseded by the completed construction slice in that continuation.

## Pre-implementation rationale

The shared invariant is ordered native executable CNN operations and their
actual typed operands/results, with descriptive source notes carrying no
semantic authority. BasicBlock identity and projection shortcuts differ in
shape/stride; Bottleneck adds reduction/spatial/expansion operations. A second
consumer remains a real use, and a nonmatching legal CNN remains ordinary
WHIRL. Neither names nor source note pairing grants a contract or private value
retirement. Keep existing callable PUs, typed formals, actual/result channels,
parameter-role strings, callsite context and value metadata. Never manufacture
a callable for inline grouping or infer FHE policy from a comment.

Batch A publishes a narrow native ordinary-comment constructor and mapped
compatibility tests. It uses WN_CreateComment and the existing selected PU/body,
sets both WN and CLASS_NAME ST source positions, rejects semantic marker
namespaces and caller errors before allocation, and creates no group handle,
registry, interface row, classifier pragma, operation or image section.

Batch B binds the committed API through opaque native/mock frontends, adds an
explicit CNN construction selection, and migrates FX CNN bodies to ordered
statements with source-positioned BEGIN/END notes. The attempted callable
migration exposed the owner-scoping blocker documented below and is withheld.
Native callable CNN requests refuse before image publication. The legacy
selection/default stays available pending DRR3; it is independent of -O level.
Transformer wrappers and existing legacy reader/teardown paths remain unchanged.

The native owner is common/com's frontend builder. Python supplies strings and
source locations only. Existing selected-PU executable-interface services and
native operation gatekeepers provide independent inspection. No new discovery
optimizer, numeric rule or alias claim is introduced.

## Compliance checklist

- [x] Read root and torch2whirl instructions in full and applicable skills,
  impact/retention policy and staged API publication protocol. No nested test
  instruction applies. Reuse the previously reviewed WHIRL extraction for
  BLOCK, COMMENT, source position and symbol semantics; verify current WN code.
  The absent original PDF binary was not reauthenticated.
- [x] Record batch-specific changed files, naming, comments, spaces, explicit
  inline-method applicability, ownership, scope and refusal behavior.
- [x] Publish and validate native construction before frontend consumption.
- [x] Preserve .B layouts, IDs, operation semantics, precision, real uses,
  source positions, existing callable identity and structured role metadata.
- [x] Validate mapped old/new inspection and intentional raw B/T differences;
  test comment removal/rename/unpairing, malformed input and negative scope.
- [x] Exercise affected Python/native capture and applicable openpy lowering;
  keep FHE switching behind DRR3 and state unsupported gates explicitly.
- [x] Review every changed/new file manually; retain complete command/source,
  binary/trace/payload and raw diff evidence in immutable receipts with final
  path replay. Commit coherent batches locally; no push/PR.

## Batch A: native API publication

Native construction passes 29 checks across two builder-owned PUs and five
mapped images. Matching and authenticated pre-change readers produce identical
raw `-st -src` dumps. Before/refused images match byte for byte. The intentional
before/after diff adds only two ordinary COMMENT WNs and their two local
CLASS_NAME symbols; the existing input definition, types and logical tables
remain unchanged. Both WNs and name STs retain file/line/column. Removing or
unpairing notes does not change native integrity admission or semantic count.
This is source-note construction evidence, not CNN or generated-code execution.

Manual review for this batch:

| File | Review result |
| --- | --- |
| `osprey/common/com/dsl_builder.h` | Added architectural description and explicit borrowed text/source, exact selected-owner, no group/value, allocation and refusal contract. New API follows subsystem/PU naming. Existing unrelated declaration-comment debt is not certified. |
| `osprey/common/com/dsl_builder.cxx` | Preflight precedes WN/name ST allocation; no scope activation or pending-value materialization. Source positions match and reserved semantic/provenance prefixes refuse. Existing builder lifetimes and other constructors unchanged. |
| `osprey/common/com/tests/dsl_source_comment_contract_test.cxx` | Every helper/main documented, real builder/writer/target configuration, forked snapshots and source-positioned semantic input. Two-PU, invalid context/position, no-mutation and teardown oracles. No new method/inline migration applies. |
| `osprey/common/com/tests/dsl_source_comment_test.py` | Fresh output and tool preflight; exact command/status/time/environment logs, old/new mapped inspection and raw diffs. No textual IR fabrication or normalization. |
| `osprey/ir_tools/Makefile.gbase` | Fixture dependency/cleanup registration and existing builder/backend linkage; only required single make recipe tab prefixes added. |
| `doc/TORCH2WHIRL-WHIRL-DSL-API-CONTRACT.md` | Documents ordinary note API, source-order obligation and clean native publication before opaque binding; no backend optimizer or image ABI extension. |
| `doc/AI-COMPILER-DSL-REGION-DRR2.md` | Records pre-implementation rationale, staged scope, actual native validation and remaining producer/FHE gates. |

The existing DRR1-D native/mapped protocol is rerun against the rebuilt builder.
No backend source, phase option, arithmetic contract, layout or external library
changes in Batch A. Its clean local publication is `93fb1bb660`.

## Batch B: initial FX construction and callable gate (historical)

The new `WhirlExportOptions(cnn_region_mode="native")` and frontend
`--cnn-region-mode native` construct inline BasicBlock and Bottleneck work as
ordinary ordered tensor WHIRL. Class/module spellings supply optional source
notes only. Existing typed operands, numeric versions, attributes, results,
external tensor payloads and real extra consumers remain authoritative. The
default is `legacy`; no optimization level implicitly selects the migration.
There is no new operation, pragma, group handle, interface row or image format.

The Python bridge forwards the already committed native API. Its extension
link also needs the existing `dsl_entry_declarations.o`: DRR1-D's gatekeeper
references that implementation, and the previous frontend link omitted it.
The first rebuilt import failed with the unresolved declaration-validation
symbol; the corrected link imports and executes the native captures. This
does not add a backend optimizer or external dependency to the frontend.

Validation for this bounded batch:

- The native-enabled frontend suite runs 364 tests, with seven explicit skips.
- Twenty-seven mapped captures cover identity and projection shortcuts,
  Bottleneck, renamed instances, ordinary CNNs, an extra consumer and a legal
  nonmatching class with a familiar spelling. Five families have paired legacy
  and native artifacts; native variants also omit or mislead source notes.
- Independent native integrity, complete tensor/symbol metadata and flags,
  actual definition/use order, attributes and result transport agree exactly
  across the accepted variants. Native images have zero REGION WNs, zero
  persisted region subsection bytes and zero region-interface rows.
- A legacy callable capture preserves six PUs, nine calls and 129 structured
  argument bindings. A native callable request refuses before writing `.B`.
- Every accepted capture reopens with current and authenticated pre-change,
  matching-target readers with identical raw source-interleaved dumps. Raw
  before/after B/T pairs and diffs retain the intentional representation change.
- Actual `openpy` source forwarding and post-LNO mapped reopen pass at O0, O1,
  O2 and O3 for both selections. The phase vector is
  `-PHASE:l=on:w=off:c=off`, ending at WHIRL. Dynamic-loader evidence confirms
  `be.so`, `wopt.so`, `ipl.so` and `lno.so` initialization. Normal backend and
  standalone-inliner products build; their symbol/dependency reports are kept.
- Five authenticated historical images give identical current/prior results
  for all 15 default, entry and cache audit queries. Unsupported legacy
  contracts retain their explicit dispositions.

Frontend captures use the existing X8664/n64 scaffold. Its ELF machine-10
writer placeholder is not MIPS or hardware qualification. Batch A uses the
separate RV64 fixture/reader configuration. The eager CPU outputs are reference
bytes, not compiler-generated execution. GPU authentication, target execution,
timing and DRR3 FHE acceptance are unqualified by this batch.

## Callable metadata blocker resolved by the continuation

The stronger audit rejects the attempted native multi-PU migration. The
program-global `St_tensor_metadata` table uses `ST_TENSOR_METADATA_STORE.st`
as its only lookup key. A local `ST_IDX` encodes scope level and local index,
not owning PU; different PUs reuse those indices. `Find_Tensor_Metadata` in
`symtab.cxx` therefore merges unrelated local symbols' metadata. Ordinary
COMMENTs allocate local CLASS_NAME symbols. Changing their placement/count
shifts later local indices and changes which tensor symbols collide.

The retained failing callable captures demonstrate drift in `context_identity`,
`instance_path`, `tensor_role`, `lowering_hint`, `semantic_name` and lineage.
Omitting notes changes the contamination again. The first definition/use-only
audit passed; adding full persisted symbol metadata exposed this failure. The
failed artifacts and experimental patch remain evidence, not accepted output.
No expected value was relaxed to make the migration pass.

The safe next batch must establish owner-scoped metadata identity before
enabling native callable CNN construction:

1. Inventory all symbol-metadata producers, queries, writer/reader paths,
   cloning and symbol remapping. Reuse exact native PU/symbol ownership; avoid
   source-name or grouping-note identity and implicit scope activation.
2. Specify a compatibility-preserving representation and legacy ambiguity
   handling. Preserve existing row layouts and old-image readability; do not
   silently assign an ambiguous historical row to a new owner.
3. Test two PUs with equal local ST indices and different metadata, interleaved
   owner selection, note insertion/removal, mapped reopen, clone/remapping and
   teardown. Include old/new reader and unchanged legacy-producer checks.
4. Reapply the retained callable migration and require complete metadata,
   flags, typed definitions/uses, six-PU identity, nine calls and 129 argument
   bindings to agree across normal, absent and misleading notes.
5. Continue DRR3 joint FHE qualification before changing any producer default.

That batch completed the native API and FX slice. The continuation now fixes
ownership and completes existing callable construction with 30 native captures,
six PUs, nine calls and 129 argument bindings. Production-default switching and
joint FHE acceptance remain gated by DRR3. No artificial Bottleneck callable is
introduced: Bottleneck is covered in the existing FX producer, and the existing
multi-PU producer is the ResNet-20 BasicBlock family.

## Batch B file-by-file compliance review

Each row covers the changed functions/contracts, not unrelated legacy debt.
All new C++ helpers and changed function heads have contract comments; new
architecture comments link this plan. New free functions follow the existing
subsystem/PU spelling. No new one-statement C++ member definition requires an
inline-header move. Added source uses spaces; Make recipe prefixes are the
only added tabs in Batch A. Real reader pools own native state and new audit
refusal paths return through ordinary pool cleanup.

| File | Reviewed contract |
| --- | --- |
| `osprey/be/com/tests/dsl_executable_interface_audit.cxx` | Selected-PU read-only structure/metadata census; bounded traversal; unmanaged REGION explicitly unsupported; separate persisted-row census. Integrity failure returns nonzero. Existing B/entry/cache dispositions unchanged. |
| `osprey/torch2whirl/Makefile.gbase` | Link the existing declaration-validation object required by the gatekeeper; preserve frontend/common boundary. |
| `osprey/torch2whirl/python/native/open64_dsc_native_bridge.h` | Borrowed text/source and opaque owner; no exposed WN, group/value allocation or scope activation. |
| `osprey/torch2whirl/python/native/open64_dsc_native_bridge.cxx` | Translate source scalars and delegate exact-owner validation to the published API. |
| `osprey/torch2whirl/python/native/_whirl_module.cxx` | Typed opaque-handle parsing, reject column narrowing and propagate native refusal through existing Python errors. |
| `osprey/torch2whirl/python/open64_dsc/backend.py` | Add the facade protocol method without a semantic group/result handle. |
| `osprey/torch2whirl/python/open64_dsc/builder.py` | Forward borrowed source scalars and raise on refusal; caller explicitly selects its PU. |
| `osprey/torch2whirl/python/open64_dsc/_mock_whirl.py` | Keep notes separate from semantic values; validate the mock's existing per-PU source-file identities. Mock serialization is explicitly not native WHIRL. |
| `osprey/torch2whirl/python/open64_dsc/options.py` | Add validated explicit selection after existing fields; legacy default and numerical options preserved. |
| `osprey/torch2whirl/python/open64_dsc/cli.py` | Parse and forward construction selection without optimization-level policy. |
| `osprey/torch2whirl/python/open64_dsc/interpreter.py` | Emit FX operations in their existing order; notes optional and nonsemantic. Driver owns explicit PU selection. Existing callable producer unchanged apart from documented opt-in refusal. |
| `osprey/torch2whirl/torch2whirl_driver.h` | Document modified parser/forwarder/usage declarations and retain option ownership. |
| `osprey/torch2whirl/torch2whirl_driver.cxx` | Validate selection and forward it to Python; preserve process error handling and existing compiler-option boundaries. |
| `osprey/torch2whirl/python/tests/models/drr2_cnn.py` | Real deterministic Torch source, identity/projection/Bottleneck/extra-use/negative cases; every helper documented; no fabricated IR. |
| `osprey/torch2whirl/python/tests/test_drr2_cnn_migration.py` | Production mock traversal plus semantic facts; legacy callable census and explicit unsafe-native refusal. Native qualification is separate. |
| `osprey/torch2whirl/python/tests/drr2_native_capture.py` | Fresh native process, complete source/input/weight/eager/payload identities; clearly distinguish reference output from compiled execution. |
| `osprey/torch2whirl/python/tests/drr2_migration_test.py` | Separate producer/readers/auditor, exact complete semantic facts, physical/persisted region census, raw pairs and refusal-before-publication oracle. |
| `osprey/torch2whirl/README.md` | Validated standalone/Python/openpy syntax, legacy default and callable restriction. |
| `doc/AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md` | Record bounded DRR2 progress and metadata prerequisite; retain unchecked retirement/default gates. |
| `doc/AI-COMPILER-DSL-REGION-DRR2.md` | Actual scope, stronger-audit discovery, staged corrective plan, review and evidence limits. |

Validation logs, complete source snapshots, tools, mapped artifacts, payloads,
raw differences and failed attempts are promoted under the durable
`artifacts/review/ai-optimization/drr/drr2-fx` receipt family. Its receipt records
both staged commits and source hashes. A separate final-path proof authenticates
the receipt and replays the matrix using retained tools/package/source before
the review index is updated. The receipt identity is the full digest, not a
mutable `current` link.
