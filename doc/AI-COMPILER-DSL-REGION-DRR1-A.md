# DRR1-A: typed native entry declarations

The user approved the [v0.3 recommendations](AI-COMPILER-DSL-REGION-CONTRACT-REVIEW-v0.3.md)
and authorized this implementation from `d6af5278c7`. Legacy producers remain
unchanged. This milestone implements declaration construction, structural
validation and native mapped/clone transport, not independent graph/result
proofs, mandatory profile dispatch or cache authority (DRR1-B/C/D).

## Pre-implementation contract and checklist

The invariant is that declarations belong to the selected real PU entry and
refer to its resident typed symbols. Legacy absence is valid unless the caller
requires a declaration. Unknown schema/profile, bad owner, duplicate roles or
bindings, malformed placement and mismatched value references must fail without
silently treating a strict entry as generic. Construction preflights before
mutating the entry; allocation failures follow normal compiler behavior.

Use six appended pragma kinds: profile, layer count, input role, result role,
input value and result value. Scalar role declarations carry ordinal/role;
XPRAGMA carries exactly one fresh zero-offset LDID and never stores arg1,
which overlaps the kid pointer. Schema version 1 supports prefill/decode entry
and real decoder-callee profiles. It does not prove their executable topology
or infer exact source inputs from the declaration.

Standard native cloning remaps local ST references. Explicitly rebind owner
declarations to the cloned entry and validate before allocation/after clone
construction through the existing clone transaction. Keep proof state transient;
no new mapped table or grouping identity is introduced.

- [x] Root instructions are unchanged and were read fully; no nested guide
  applies to the implementation/test directories. Normative WHIRL entry,
  pragma, reference and mapping definitions reviewed in v0.3 remain applicable.
- [x] Follow existing native WN/ST construction and PU scope; no implicit
  traversal or switching to a foreign PU.
- [x] Preserve all existing pragma IDs, WN/opcode layouts, `.B` row/section
  contracts and legacy operator versions. New private declarations require
  matching readers; bound-check unknown pragma printing.
- [x] Provide accurate architectural and function contracts, spaces and DSL
  naming. No new one-statement class method is defined out of line.
- [x] Validate source/version/owner/placement/ordinal/reference constraints;
  reject malformed requests before entry mutation and clone allocation.
- [x] Test actual native clone remapping, mapped reopening, ASCII tools,
  malformed input and legacy/previous-reader boundaries; retain before/after
  images, raw dumps/diffs and source/tool identities.
- [x] Rebuild/link affected backend components plus wopt/ipl/lno and lw_inline,
  inspect symbol/dependency boundaries, and exercise applicable load/call paths.
- [x] Review every changed/new file and complete focused tests, whitespace and
  no-new-tab checks before immutable evidence publication and local commit.
- [x] No producer switch, semantic graph proof, cache mutation, push or PR.

## Version-one physical schema

The schema uses ordinary native WNs. No WN/opcode/TY layout, mapped row,
`WT_REGIONS` ID, ELF section or existing operation version is changed.

| Directive | Carrier | Fields |
| --- | --- | --- |
| `DSL_ENTRY_PROFILE` | PRAGMA | `st_idx=actual PU`, `arg1=1`, `arg2=profile` |
| `DSL_ENTRY_LAYERS` | PRAGMA | `st_idx=actual PU`, `arg1=positive layer count`, `arg2=0` |
| `DSL_ENTRY_INPUT` / `DSL_ENTRY_RESULT` | PRAGMA | `st_idx=interface symbol`, `arg1=dense direction-local ordinal`, `arg2=role` |
| `DSL_ENTRY_INPUT_VALUE` / `DSL_ENTRY_RESULT_VALUE` | XPRAGMA | `st_idx=interface symbol`, one fresh direct typed LDID, `arg2=0`; never use arg1 |

All declarations are direct children of the actual FUNC_ENTRY pragma BLOCK,
with zero flags and nonzero source file/line. There is exactly one profile and
layer parameter. The four profile values are prefill, decode, prefill callee
and decode callee; callee layer count is one. Roles distinguish tokens,
position, activation, key cache, value cache, parameter and logits, with
input/result direction domains. Each direction requires unique interface
symbols, unique dense ordinals and one-to-one role/value pairs, independent of
list order. Different bindings may alias: these declarations grant no no-alias
or state-access authority.

Version one supports resident local CLASS_VAR symbols, including formals and
local results, in the selected PU. Global/foreign bindings diagnose. Interface
and bound value must have exactly the same valid TY and machine type; LDID
must have zero offset/field ID, matching rtype/desc and a unique physical kid.
WNs use caller-established pools; request arrays are borrowed for one call.
The service neither creates symbols/types nor switches scope. Construction
preflights all caller errors before allocating WNs and splices one prepared
block; its internal postcondition uses a side-effect-free development assert
and a release failure return. There is no claim of allocation-failure recovery.

`IPO_CLONE` keeps existing local ST remapping and explicitly rebinds the two
owner PRAGMAs to the new function. The clone transaction validates optional
declarations before allocation and after remapping. Post-allocation failure
retains its established terminal checkpoint contract. Tests compare distinct
physical scope/symbol/WN identities: local numeric ST_IDX equality alone does
not prove or disprove correct cloning.

## Validation and compatibility results

Validated in an isolated linux/amd64 RV64 component build using the pinned
`open64:mp01-components-cache` image, digest
`e88a22598a90828de949da17707b429b209fe68197e9dcdb945e86327f9c15c7`.
There is no target execution or fresh whole-model certification claim.

| Gate | Result |
| --- | --- |
| Native declaration/clone matrix | 71 successful checks, including construction refusals without entry/native-table mutation, malformed version/owner/placement/ordinal/type/reference/duplicates, both unknown-pragma printers, clone preallocation refusal and actual clone remapping with distinct interface and bound-value symbols. |
| Separate mapped processes | Legacy, declared, cloned and mapped-clone checkpoints pass. The mapped clone run has 126 checks; final mapped reopening has 118. Negative structural checks rerun on mapped entries. |
| Repeatability | All four `.B` images and five `.T` dumps byte-identical across two reviewed runs. |
| Pragma ABI | Every pre-existing numeric ID and descriptor name is unchanged: 183 with KEY, 182 without KEY. Only the six new IDs are appended. |
| Legacy compatibility | Unchanged REGION builder/lowering, full lowering fixture, 16-cycle PU storage and native/mapped clone fixtures pass. Previous and matching readers produce identical legacy REGION input, mixed before/after terminal dumps and the entry legacy dump. |
| Components | Fresh `be.so`, `be`, `wopt.so`, `ipl.so`, `lno.so`, `lw_inline` build/link. Export/dependency checks pass; no `DSL_Builder_*` or JsonCpp symbols in be.so/lw_inline and no new external library. Actual backend phase loading of all four shared components, output reopening and lightweight inliner execution/reopening pass. |
| Syntax/layout/services | All 133 translation units in the expanded syntax matrix compile; both final new units also pass the configured KEY syntax check. Non-KEY pragma ABI/layout checks pass; whole non-KEY WN compilation is unqualified because of the existing header errors below. Six existing operator-layout configurations, canonicalization, tensor folding and WOPT semantic-info checks pass separately. The wrapper limitation below remains explicit. |

Run the focused matrix with a **new** evidence directory and real built tools:

```sh
python3 osprey/be/com/tests/dsl_entry_declarations_test.py /tmp/drr1a-new \
  --test /absolute/build/ir_tools/dsl_entry_declarations_contract_test \
  --reader /absolute/build/ir_tools/ir_b2a \
  --previous-reader /absolute/authenticated/ir_b2a
```

The previous reader must retain the basename `ir_b2a` because dispatch depends
on argv[0]. The script compares ASCII with it on legacy input only. New private
declarations require matching readers; no old-reader acceptance is claimed.
The existing `ir_a2b` explicitly does not support native symbol tables, so
ASCII validation is inspection, not an invented round-trip capability.
Declaration consumption and mandatory production verification remain DRR1-C.

Inherited limitations are retained, without claiming a green full suite:

- The broad `dsl_builder_contract_test` exits 1 with three messages: unsealed
  legacy fixture admission, valid mapped-image output blocked by gatekeeper,
  and checksum-free external reference changed. Its entire output is
  byte-identical with the authenticated pre-change binary
  `caca604fa0b9fa8b5c167c708b3c6104e504b4fe81e071fd08e14b255a9c1579`.
- After its 133 successful syntax compiles, `dsl_native_syntax_test.sh` reaches
  the unchanged standalone builder-control recipe, which omits PU_INFO_STORAGE
  constructor/Release definitions from its link. The exact producer/control/
  storage inputs are unchanged at the task base. The DRR1-A and legacy native
  fixtures link the real backend implementation and pass. Remaining syntax
  wrapper service/layout checks were run separately and pass.

- A supplemental unconfigured non-KEY full-WN syntax probe fails in unchanged
  native headers (`cmplr_segmented_array.h` unqualified pair and
  `symtab_access.h` KEY-only flags). A minimal `wn.h` probe reproduces those
  errors. This does not qualify a complete non-KEY compiler build; the compiled
  pragma ID/name ABI comparison and six-layout matrix still pass.

The raw impact selector and an exact-source semantic impact review are retained.
The review resolves unknown paths for this change only: legacy producer paths
emit none of the appended directives, clone behavior changes only for the new
owner IDs, and no materializer, graph, state-transfer or publication algorithm
changes. The real multi-PU mapped clone fixture supplies the affected ownership
checkpoint evidence. No global selector weakening or fresh full-model receipt
is introduced.

## File-by-file compliance review

| File | Reviewed contract |
| --- | --- |
| `common/com/dsl_entry_declarations.h` | Architectural and all API comments; borrowed arrays, active ownership, persistent domains, refusal/mutation and later-proof boundaries. |
| `common/com/dsl_entry_declarations.cxx` | Every helper and API has a code-reviewed contract; scalar preflight, reference identity, zero flags/fields, caller pool lifetime and side-effect-free assert. |
| `be/com/tests/dsl_entry_declarations_contract_test.cxx` | Every helper/ABI callback/main has a contract; separate mapped initialization, real clone scope identity, independent images, source positions including the new cache symbol, terminal fixture cleanup. |
| `be/com/tests/dsl_entry_declarations_test.py` | Real API orchestration, fresh output refusal, exact command/tool identities, separate process checks, census and raw diffs; no duplicate structural verifier. |
| `be/com/clone.cxx` | Updated Clone_Tree head comment; guarded owner rebinding only; existing reference remapping stays authoritative. |
| `be/com/dsl_pu_transaction.cxx` | Preflight and clone comments describe optional declarations, allocation boundary, postcheck and terminal failure handling. Unrelated legacy functions are outside this narrow comment pass. |
| `be/com/dsl_pu_transaction.h` | Clone API contract updated without signature/ABI change; source/frame lifetime retained. |
| `common/com/ir_reader.cxx` | New helper and modified printer comments match bounded lookups and diagnostic names. |
| `common/com/wn_pragmas.h` | Append-only vocabulary and controlling design documented; no existing allocation changes. |
| `common/com/wn_pragmas.cxx` | Names/scopes align in KEY and non-KEY builds; PUSER_NONE is transport only, not mandatory admission. |
| `be/be/Makefile.gbase` | Existing common source group owns the service; no new library dependency. |
| `ir_tools/Makefile.gbase` | Reader source wiring and real backend test target; no frontend dependency added to be.so. |
| `common/com/tests/dsl_native_syntax_test.sh` | New units registered; inherited standalone link gap recorded separately from successful syntax compiles. |
| v0.3 contract review | Owner approval and implemented reader/schema status distinguish original recommendations from later open gates. |
| Implementation plan | DRR1-A local result linked; DRR1-B/C/D and producer migration remain open. |
| This document | Exact schema, compatibility boundary, evidence, test limits and compliance reviewed against source. |

All newly added source uses spaces. No added tabs occur outside required make
recipe indentation. No new class/struct method triggers the one-statement rule.
No changes to legacy producers, unrelated executable bodies or operation versions.

## Retained evidence and next gate

The immutable receipt is under the primary checkout's review root:

```text
artifacts/review/ai-optimization/drr/drr1-a/
  sha256-faa6d152956a5dd7925d04b5d2198be26d2c21411d4f3a8ef4d95aa03f1dcc17/
```

`binary/entry.before.B`, `entry.declared.B`, `entry.after.B` and
`entry.mapped.B` preserve legacy, attached, native-cloned and mapped-cloned
boundaries. Matching-stem dumps are in `traces/`, including the complete raw
`entry.before-declared.diff`, `entry.declared-after.diff` and
`entry.before-after.diff`. The attachment diff adds only the eight directives
and three reference kids; the source body, ST/TY and managed records are
unchanged. The clone diff adds the intended callable/scope, local references
and owner binding. Legacy REGION before/after artifacts remain separate.

`reports/validation.json`, `reports/review.md`, the raw/reviewed impact plans,
complete logs (including failed attempts and inherited failures), source
snapshots/patch, tools/components, `SHA256SUMS` and `receipt.json` retain the
validation and provenance. Final-path reopening is recorded independently
before updating the review index.

Next is DRR1-B: independently derive executable inputs/results/escapes on the
same PU and compare with legacy rows. DRR1-C mandatory dispatch/consumption,
DRR1-D state-to-tensor/grantee preflight and all producer migration gates remain
open. This local implementation does not authorize a producer switch or PR.
