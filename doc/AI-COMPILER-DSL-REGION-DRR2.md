# DRR2: staged CNN producer migration

Base: `c94327250b`. This implements the v0.17 retirement plan in staged local
commits. DRR3 joint FHE qualification still gates changing the legacy producer
default. No PR is authorized.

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
explicit CNN construction selection, and migrates FX and existing multi-PU CNN
bodies to ordered statements with source-positioned BEGIN/END notes. The legacy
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
- [ ] Record batch-specific changed files, naming, comments, spaces, explicit
  inline-method applicability, ownership, scope and refusal behavior.
- [ ] Publish and validate native construction before frontend consumption.
- [ ] Preserve .B layouts, IDs, operation semantics, precision, real uses,
  source positions, existing callable identity and structured role metadata.
- [ ] Validate mapped old/new inspection and intentional raw B/T differences;
  test comment removal/rename/unpairing, malformed input and negative scope.
- [ ] Exercise affected Python/native capture and applicable openpy lowering;
  keep FHE switching behind DRR3 and state unsupported gates explicitly.
- [ ] Review every changed/new file manually; retain complete command/source,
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
changes in Batch A. Frontend binding and CNN migration remain Batch B work.
