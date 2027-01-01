# PU ownership for symbol metadata and DRR2 callable continuation

Base: `a26c4d1f20`. Local implementation and validation; no PR authorized.

## Pre-implementation contract

A local `ST_IDX` is meaningful only with its owning procedure. Nested lexical scopes require the same rule; unlike a
local function ST, the existing PU-table index is file-wide. Two different
PUs can have equal local indices and different compiler metadata. Global symbols
already have file-wide identity. The shared invariant belongs to the existing
symbol-metadata service in `common/com`, independently of CNN names, comments,
target or optimization level. Drivers continue to select scope; the service
does not activate or traverse another PU.

Reuse existing `ST_TENSOR_METADATA_STORE` and `TY_DSL_KV` rows. New local rows
carry a reserved `__open64.tensor_metadata.owner` binding containing the decimal
global PU-table index. Keep all row sizes, section headers, IDs and versions
unchanged. Global-symbol rows remain unqualified. Queries use the selected
scope's function symbol and its global PU-table identity, not source names or a process-local pointer registry.
The internal owner binding is omitted from public metadata enumeration.

Historical unqualified rows remain a shared legacy view: no reader invents a
missing owner or claims to recover information already overwritten by old
producers. Exact qualified bindings override legacy keys; remaining legacy
bindings stay visible without acquiring an ownership claim. New writes create
qualified rows and leave historical rows intact. Newly constructed programs
have no unqualified local rows, so neither absent keys nor new PUs can inherit
another PU's bindings. The old reader can still map and print every existing
row and key. Old compiler code does not gain the corrected ownership query by
reading a new file; old-image behavior is preserved by the new implementation.

Structural copying uses explicit source/destination owner and ST identities.
Copy only qualified local bindings (including pending declarations); do not
silently turn historical shared rows into owned evidence. Same-PU copies,
PU cloning and inlining retain their existing symbol maps and scope owners.
Any heap scratch is bounded by the source metadata count and destroyed before
return; stored rows/strings retain their existing compiler-table lifetime.

After native validation and a clean local commit, restore the previously
withheld callable CNN construction. Preserve callable identity, typed formals,
actual/result transport, specialization and structured argument roles. Only
wrappers/interface rows change to ordinary statements and descriptive notes.
Keep the legacy default and DRR3 FHE acceptance gate.

## Required checks

- [x] Read all applicable instructions in full; review native symbol, scope,
  mapped-row and clone mechanisms and the previous failing artifacts.
- [ ] Review new/changed contracts, naming, comments, spaces, member-inline
  applicability, allocation, exact scope, failure and compatibility per file.
- [ ] Test equal local indices in two PUs, disjoint/overlapping and pending
  keys, global metadata, absent foreign bindings, note shifts and owner turnover.
- [ ] Test selected-scope reads, copied/remapped metadata, clone independence,
  mapped reopen and historical unqualified rows without false ownership.
- [ ] Validate old/new readers and retained legacy inputs; review actual B/T
  pairs and raw differences. Do not claim raw binary determinism.
- [ ] Rebuild normal backend components, readers, focused fixtures and native
  frontend; inspect exports/dependencies and exercise driver/phase handoffs.
- [ ] Restore callable migration only after the native commit; compare complete
  metadata, flags, typed uses, six PUs, nine calls and 129 argument bindings
  across legacy and native normal/absent/misleading notes.
- [ ] Retain complete source, tools, payloads, before/after traces, raw diffs,
  command logs and failed attempts in immutable receipts, independently reopen
  from final paths, and commit locally. No push or PR.

## Native publication batch

The native repair passes 66 focused checks and two independently reopened
before/after images. Equal local indices retain distinct roles and disjoint
keys, pending declarations override bound legacy keys, public enumeration hides
owner transport, same-PU copies remain independent, real PU cloning copies and
separates metadata, and a new owner after builder turnover inherits no qualified
binding. Historical unqualified keys remain visibly shared legacy data.
Current and authenticated pre-change readers produce identical raw dumps of
both new images. The existing 486-check/21-image cache regression, source-note
protocol, lowering contract and physical/logical clone fixture pass.

The normal backend builds, and a real post-LNO run initializes be.so, wopt.so,
ipl.so and lno.so on the new clone image. The owner token uses the existing
global PU-table index rather than a local function-symbol index, so nested
lexical scope identity does not depend on a globally declared function symbol.
No mapped row size, header, opcode or version changes. Generic cross-file IPA
merging of tensor side tables is not newly certified by this slice.

Native file review (narrow changed contracts; unrelated legacy debt excluded):

| File | Reviewed result |
| --- | --- |
| `osprey/common/com/symtab.h` | Document selected-owner/legacy lookup, reserved transport and explicit structural copy API. Existing persisted structures unchanged; no new member method/inline obligation. |
| `osprey/common/com/symtab.cxx` | Reuse existing KV/table storage; borrow resident scope only; snapshot strings before append/interning; pending override and ordinal contracts; explicit copy owners and bounded scratch destructors. No pointer registry or foreign activation. |
| `osprey/be/com/clone.cxx` | Clone/inliner owns both existing ST maps and supplies exact PU indices. Qualified bindings follow the existing index map; legacy rows remain unclaimed. Internal mapping contradictions use existing assertion paths. |
| `osprey/common/com/tests/dsl_metadata_owner_contract_test.cxx` | Architecture and every helper/main documented. Real pools/scopes, native rows, copy/clone, source positions and forked writer boundaries. Failure cleanup preserves owner lifetimes. Historical row construction explicitly tests the unchanged native schema. |
| `osprey/common/com/tests/dsl_metadata_owner_test.py` | Fresh outputs, separate producer/reopen processes, current/prior reader equality, exact commands and raw before/after diff retained. No textual IR fabrication. |
| `osprey/ir_tools/Makefile.gbase` | Register fixture/object dependencies and existing backend/common linkage; only required recipe tabs added. |
| `doc/AI-COMPILER-DSL-METADATA-PU-OWNERSHIP.md` | Pre-implementation rationale, explicit legacy ambiguity, staged validation and remaining frontend/default gates. |
