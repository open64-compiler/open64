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
- [x] Review new/changed contracts, naming, comments, spaces, member-inline
  applicability, allocation, exact scope, failure and compatibility per file.
- [x] Test equal local indices in two PUs, disjoint/overlapping and pending
  keys, global metadata, absent foreign bindings, note shifts and owner turnover.
- [x] Test selected-scope reads, copied/remapped metadata, clone independence,
  mapped reopen and historical unqualified rows without false ownership.
- [x] Validate old/new readers and retained legacy inputs; review actual B/T
  pairs and raw differences. Do not claim raw binary determinism.
- [x] Rebuild normal backend components, readers, focused fixtures and native
  frontend; inspect exports/dependencies and exercise driver/phase handoffs.
- [x] Restore callable migration only after the native commit; compare complete
  metadata, flags, typed uses, six PUs, nine calls and 129 argument bindings
  across legacy and native normal/absent/misleading notes.
- [x] Retain complete source, tools, payloads, before/after traces, raw diffs,
  command logs and failed attempts in immutable receipts, independently reopen
  from final paths, and commit locally. No push or PR.

## Native publication batch

The native repair passes 66 focused checks and two independently reopened
before/after images. Equal local indices retain distinct roles and disjoint
keys, pending declarations override bound legacy keys, public enumeration hides
owner transport, same-PU copies remain independent, real PU cloning copies and
separates metadata, and a new owner after builder turnover inherits no qualified
binding. Historical unqualified keys remain visibly shared legacy data.
The native copy follow-up adds an explicit unqualified-to-unqualified transport
check (67 total). External-tensor materialization uses that mode for historical
context instead of turning a shared legacy row into a qualified ownership claim.
Both the four-argument shared-component interface and the explicit legacy-copy
overload remain available; no existing component symbol is removed.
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
| `osprey/be/com/dsl_external_tensor.cxx` | Reuse the common copy service for qualified facts and explicit unqualified legacy transport. Preserve historical context without claiming a missing owner; global metadata remains authoritative. Native materialization/lowering regression passes. |
| `osprey/common/com/tests/dsl_metadata_owner_contract_test.cxx` | Architecture and every helper/main documented. Real pools/scopes, native rows, copy/clone, source positions and forked writer boundaries. Failure cleanup preserves owner lifetimes. Historical row construction explicitly tests the unchanged native schema. |
| `osprey/common/com/tests/dsl_metadata_owner_test.py` | Fresh outputs, separate producer/reopen processes, current/prior reader equality, exact commands and raw before/after diff retained. No textual IR fabrication. |
| `osprey/ir_tools/Makefile.gbase` | Register fixture/object dependencies and existing backend/common linkage; only required recipe tabs added. |
| `doc/AI-COMPILER-DSL-METADATA-PU-OWNERSHIP.md` | Pre-implementation rationale, explicit legacy ambiguity, staged validation and remaining frontend/default gates. |

## Callable continuation and driver qualification

The restored ResNet-20 callable construction uses the same specialization
cache, six PUs, nine calls, 129 structured argument bindings, formals, result
transport and operation metadata. Only the five callee wrappers and their
interface declarations are replaced by ordinary ordered statements and optional
definition notes. The existing FX producer continues to cover BasicBlock and
Bottleneck families; no new callable is invented for inline source grouping.
Source precision and the legacy default remain unchanged.

Thirty real native captures pass independent integrity and complete symbol
metadata/flags, type attributes, definition/use, operation-attribute and call-ABI
comparisons. Normal, absent and misleading notes produce identical semantic
facts. Native images contain zero managed wrappers and interface rows. The
native-enabled Python suite passes 364 tests with seven explicit skips.

The pre-fix/fixed legacy callable pair preserves the source, options, target,
eager reference, side payload, typed symbols/flags, executable definitions/uses
and call ABI. Its full symbol-metadata diff records the intended correction,
including class/context, role, lineage and lowering-hint contamination removed
from unrelated symbols. No old corrupted metadata is reconstructed or relabeled
as trustworthy.

### Reader compatibility versus corrected displays

Row layouts, section contracts, IDs and versions are unchanged. Both readers
map and print the new images. The old reader's unqualified query still prints
foreign `storage_file` and `no_alias=true` annotations for some callee formals;
the corrected reader omits those false derived claims. The old reader cannot
gain the new ownership query simply by reading the new optional KV binding.

The compatibility oracle retains both complete raw dumps and their unified
diff. It accepts only those two removals for symbols independently identified
as actual formals by the native ABI audit. All WN, type, symbol flags, complete
metadata rows and other text must agree. Callable variants have 45 corrected
storage-file displays and 12 no-alias displays, except the absent-note variant
has 15 no-alias corrections because local indices shift. The other 26 captures
have exact old/new raw dump equality. Historical unqualified inputs retain
exact prior/current query results across all 15 frozen corpus queries.

### Actual driver controls and the remaining lowering gate

Artifact inspection found an existing driver defect: `run_compiler` skipped
phase-option copying for torch2whirl, discarding `-Wf` controls. Restore normal
phase-option propagation. The C++ frontend selects its own controls and ignores
foreign compiler switches, including conventional separate operands. Invalid
owned construction values still refuse before publication.

The checked-in driver regression validates actual frontend arguments and the
emitted PU/REGION/call census at O0, O1, O2 and O3. Frontend dumps agree exactly
across optimization levels. Eight FX selections traverse post-LNO; eight
callable selections use the established `openpy -fe` frontend-stop boundary and
independently reopen with six PUs, nine calls and 129 arguments. Native callable
capture has zero wrappers, legacy has five. A foreign-option/operand probe and
invalid-owned-control refusal exercise the frontend selector separately.

Unconverted callable input still fails generic VHO lowering because its native
formal and call-result handles have no established lowered-preg ingress. The
first failure is the caller Conv input, followed by its dependent operations.
The identical failure is reproduced with authenticated pre-fix be/plugins and
the pre-fix legacy callable artifact. This is a pre-existing DRR3 acceptance
boundary, not a successful post-LNO callable run. Failed outputs are retained
as `.partial.N`; the valid frontend `.B` remains available. The earlier driver
attempts that silently selected inline legacy construction are retained but
are not accepted evidence for callable/native forwarding.

No target execution, GPU performance, full FHE conversion or production-default
switch is certified. Raw `.B` bytes can vary in existing reserved/padding
storage; semantic/dump/payload repeatability is checked without rewriting files.

Additional file review:

| File | Reviewed result |
| --- | --- |
| `osprey/torch2whirl/python/open64_dsc/interpreter.py` | Remove the temporary refusal only after native publication; preserve signature-qualified callees, roles, formals, results and source order. Notes describe the shared definition, not a caller. |
| `osprey/torch2whirl/python/tests/test_drr2_cnn_migration.py` | Restore direct legacy/native callable identity, role, return and wrapper comparison. |
| `osprey/torch2whirl/python/tests/drr2_migration_test.py` | Full 30-capture semantic parity; narrowly classify old-reader false formal annotations using independent ABI evidence and keep raw dumps/diffs. No relaxation of current metadata or executable comparisons. |
| `osprey/driver/phases.c` | Restore existing phase-option mechanism for the Python frontend; retain other phase ordering and backend behavior. Updated function-head contract. |
| `osprey/torch2whirl/torch2whirl_driver.cxx` | Ignore foreign compiler controls and their separate operands; validate native/legacy owned controls, including joined spelling. New free helper is private and documented; no member-inline relocation applies. |
| `osprey/torch2whirl/torch2whirl_driver.h` | Update parser contract to match phase-local option selection. |
| `osprey/torch2whirl/python/tests/drr2_driver_test.py` | Actual driver arguments plus mapped PU/REGION/call facts prevent false forwarding passes; retain complete commands, traces and explicit frontend/lowering boundary. |
| `osprey/torch2whirl/README.md` | Document supported callable native construction and keep FHE/default gates explicit. |
| `doc/AI-COMPILER-DSL-REGION-DRR2.md` | Mark the earlier refusal as historical and link the implemented ownership/callable continuation. |
| `doc/AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md` | Record validated construction progress without closing DRR3 or changing the legacy default. |
| `doc/AI-COMPILER-DSL-METADATA-PU-OWNERSHIP.md` | Record native and driver contracts, actual accepted checks, exact compatibility exceptions, retained pre-existing failure and per-file review. |

Evidence is promoted under `artifacts/review/ai-optimization/drr/drr2-callable`
with source/tool/command hashes, old/fixed and legacy/native B/T pairs, raw
diffs, side payloads and failed attempts. The final-path proof authenticates the
immutable receipt and repeats native, capture, driver and Python checks using
only retained tools/package/source before index publication. No PR is created.
