# DRR1-D: cache value bindings and independent access grants

Implemented locally from `dc6e53e346`, under the approved v0.3 S1/S2 contract. Preserve
all existing .B layouts, operation versions, legacy producers and legacy
Attention v2 meanings. This is a binding/access preflight, not functional append,
complete decoder admission, directive consumption or producer migration.

## Pre-implementation rationale and checklist

The invariant is independently declared authority on a PU-owned state handle,
joined to actual typed tensor values and actual executable accesses. Observed
effect rows, unique-ownership flags, source names and grouping comments cannot
grant permission. Reuse ordinary entry PRAGMA/XPRAGMA WNs, existing state/value/
effect IDs, actual formal/definition/operand/result references and the existing
strict gatekeeper. Keep derived access facts in VHO's selected-PU invocation
pool; the driver retains scope, traversal and lifetime ownership.

Append four private pragma IDs after the existing six, without renumbering any
old ID. They inherit the enclosing entry schema version one:

| Directive | Physical fields |
| --- | --- |
| `DSL_CACHE_OWNER` | PRAGMA: state ST, arg1 layer slot, arg2 K/V role. |
| `DSL_CACHE_INPUT` / `DSL_CACHE_RESULT` | XPRAGMA: state ST, one fresh typed direct LDID, arg2 zero; never read/write arg1. |
| `DSL_CACHE_GRANT` | PRAGMA: state ST, arg1 existing READ/MODIFY mode, arg2 typed grantee role: Attention, append or result transport. |

Require complete ordered K/V ownership for each declared decode layer, paired
input/result references and exact joins to the corresponding entry roles. State
handles must resolve uniquely to local U8 mutable-buffer records owned by this
PU. Input/output types may differ; their own typed references must remain true.
Duplicate/foreign/orphan/unknown/misplaced directives fail structurally.
Construction preflights before allocating/splicing any WN. There is no new
mapped table, grouping identity, JSON permission or symbol/type construction.

The semantic checker independently visits executable uses, not declaration
kids. Its bounded positive lane is one-layer read-only native Attention v1:
prove actual typed formal inputs/result value identities, actual K/V operand
roles, a unique role-specific grantee, and explicit READ grants. Read-only
sharing is safe without inventing disjointness. Result identity checks do not
certify the full entry's publication/append protocol. All matching current
accesses, including extra uses outside that grantee, must be audited. Native
result transport must be an actual return or verified existing result channel.

Control-flow/reaching-definition ambiguity, opaque calls/addresses, multi-layer
stage identity and writable freshness/alias proof remain explicit refusals.
Matching MODIFY grants never complete legacy Attention v2: its current-K/V,
position, append computation and updated-cache result edges are still absent.
Do not reinterpret it, substitute scatter, infer append from effects or add an
unreviewed operation version. Complete functional append remains DRR5.

Retain cache obligations in the DRR1-C guard as well as the original six entry
bindings. Revalidation must catch removed/changed owners, typed bindings and
grants. Since native PU value cloning explicitly does not clone state/effect
images, reject new cache-declared clones before allocation rather than produce
misleading remapped directives. Legacy cloning stays unchanged. Direct native
copies do not constitute semantic state cloning or authority.

- [x] Read applicable root instructions in full, identify scope and reconfirm
  unchanged impact/retention policies already read in this conversation. No
  nested guide applies to these implementation/test paths. Review normative
  entry/pragma/reference/scope definitions using the retained WHIRL extraction.
- [x] Record every changed file; review architecture/function comments, DSL
  names, spaces, inline methods, real-pool ownership and release/assert paths.
- [x] Preserve old IDs, WN/ST/TY/ELF/row layouts, v2 operands/effects, producer
  behavior, compiler options, numerical contracts and legacy REGION lifetime.
- [x] Preflight typed declaration construction and validate mapped versions,
  placement/ownership/cardinality/references/grants; preserve IR on refusal.
- [x] Audit actual accesses independently; test swapped roles, missing/extra
  grants, cross-layer/foreign accesses, second consumers, aliases, effect
  tampering, unsupported v2 and result/operand gaps without fabricated proof.
- [x] Test admission lifetime, mapped inspection, repeated PU turnover and
  clone preallocation refusal; retain genuine before/after B/T and raw diffs.
- [x] Rebuild affected common/VHO/readers and backend components, link normal
  WOPT/IPL/LNO/lw_inline consumers sequentially where dependent, inspect exports,
  forbidden symbols/dependencies and actual component loads/calls.
- [x] Validate legacy A/B/C/lowering/state/ownership/layout behavior and reuse
  authenticated frozen captures for inspection; no new GPU or timing claim.
- [x] Complete exact-source impact and file review, immutable retention and
  a prepared independent final-path replay procedure. The immutable receipt
  and final-path proof record publication/commit closure; no push or PR.


## Implemented boundary and compatibility

`DSL_cache_declarations_attach`, `validate` and `read` provide structural
transport in common/com. `VHO_DSL_cache_access_check` owns the independent
selected-PU proof and borrows the existing executable-interface derivation
engine. Its successful arrays belong to a real caller pool and become stale
on any IR/table change. Neither query changes WNs, ST/TY or image records.
The DRR1-C guard snapshots declarations and independently rechecks them; deleting
all cache obligations cannot turn a captured decode into an unprofiled PU.

The native gatekeeper validates private entry references before inspecting
locals, then distinguishes their non-executable LDIDs from real uses. A typed
native RETURN_VAL must match the actual function return TY. This is structural
transport only: VHO separately checks its RESULT READ grant, and full entry
publication/topology/append proof remains required. Whole-program checking
refuses foreign private declarations without switching scopes.

Existing pragma numbers/names remain identical in both KEY configurations:
188 old named IDs without KEY, 189 with KEY. New OWNER/INPUT/RESULT/GRANT IDs
are respectively 188–191 without KEY and 189–192 with KEY. The enclosing entry
schema remains version one. No WN/ST/TY/ELF or mapped row layout, operation ID,
operation version, WT_REGIONS convention, producer, precision or default
execution changed. Matching readers understand the new private vocabulary;
old readers are qualified on legacy images, not promised semantic forward
support for the new declarations. ASCII inspection is not an ASCII round trip.

Legacy Attention v2 still has three operands and its two existing MODIFY
effects. Matching MODIFY permissions do not invent current-K/V, position,
append computation or updated-cache results. DRR5 must supply and qualify that
complete functional contract. No scatter substitution or legacy fallback is
introduced. Multi-layer stage identity, general writes/freshness, opaque calls,
indirect addresses and CFG/reaching-definition proof remain unsupported.
An ordinary read-only return is not complete decoder publication. No strict
profile is authorized to execute or consume directives by this milestone.

Cache-declared native clones explicitly refuse before clone allocation, because
the existing logical-value clone does not remap state/effect images. This is a
visible unsupported contract; legacy cloning and mapped loading remain usable.
No compiler option, dependency or environment-controlled production bypass was
added. The offline auditor's explicit `cache` mode is a test-driver query.

## Validation and reviewable evidence

The focused runner is `osprey/be/vho/tests/dsl_cache_access_test.py`:

```sh
python3 osprey/be/vho/tests/dsl_cache_access_test.py FRESH_OUTPUT \
  --test BUILD/ir_tools/dsl_cache_access_contract_test \
  --reader BUILD/ir_tools/ir_b2a \
  --backend BUILD/be/be \
  --libraries BUILD/be:BUILD/wopt:BUILD/ipl:BUILD/lno
```

Use absolute BUILD/FRESH_OUTPUT paths, matching configured tools and original source paths
for DST reopening. The explicit driver phase vector in this fixture is for
the retained RV64 LP64D/RV64GC scaffold, not a portable target qualification.
The runner retains exact commands, environment, process output, genuine .B
files, matching-stem source-interleaved .T files and unnormalized raw diffs.

- 486 native checks and 21 separately reopened images cover typed bindings,
  constructor refusal, malformed schema/type/owner/placement/orphan/duplicate
  fields, independent grants, extra consumers, result transport, cross-layer
  operands, missing stage proof, effects without grants, unbound state effects,
  alias/CFG limits, real-pool/budget limits, lifetime removal and clone refusal.
- Four query/refusal before/after pairs have byte-identical B/T and empty raw
  diffs. Attachment adds only the four private kinds and fresh reference kids;
  its raw diff retains all table/type/effect invariants. Independent repeated
  runs reproduce 95 image, trace, diff and aborted-output files exactly.
- 24 new mandatory driver refusals span O0–O3 and optional DSL WOPT off/on:
  read-only component success never admits the incomplete decode, missing
  READ grants fail, and legacy v2 remains explicitly unsupported. Driver N
  reservations are named partial and independently rejected by the reader.
- The prior DRR1-C protocol passes: 75 native checks, seven mapped images,
  24 prior driver refusals and eight raw previous/current ordinary-driver
  parity pairs. A/B declaration/interface, storage turnover, native cloning,
  mixed managed/unmanaged REGION and lowering regressions pass.
- Six operator layouts and both pragma ABI variants pass. Fresh backend,
  WOPT, IPL, LNO and lw_inline links and real phase/inliner calls pass; exports,
  forbidden Builder/JSON symbols and unchanged external dependencies are
  checked. WOPT/IPL link before LNO. Independent cache/interface objects have
  no undefined legacy REGION-store service dependency.
- Existing FP32 accumulation, F16/BF16 SIMT, WGMMA, pipeline and six physical
  provider/fallback/rejection/rollback/generated-tile host contracts pass.
  Two-PU checkpoint publication tests pass. These are compiler/host checks;
  no GPU execution, timing or new full-model producer certification is claimed.
- The 923-file pinned DRR0 corpus and 2061-file prior DRR1-C receipt authenticate.
  Ten legacy PUs still admit as unprofiled, and the unchanged interface oracle
  remains eleven matches, one prefill publication mismatch and three unsupported
  decode boundaries. The frozen decode contains one PU with three boundaries;
  its cache preflight refuses missing authority. The X8664/n64 frontend fixture's
  ELF-machine-10 placeholder is not MIPS or hardware codegen evidence.

The existing broad builder and standalone syntax-wrapper gaps recorded by
DRR1-A remain outside this qualification. Historical GPU authentication and
performance are not advanced. Failed development attempts and incorrect fixture
invocations/oracles are retained separately; none is substituted for a passing
native protocol. Source changes are reviewed against an exact SHA-bound impact
report; the repository's conservative unknown-file escalation is unchanged.

Durable evidence is published under the primary checkout's
`artifacts/review/ai-optimization/drr/drr1-d/sha256-<primary-B-digest>/` and the
separate `drr1-d-final-path` family. The review index identifies the actual
receipt and local commit. Publication authenticates every file and uses atomic
no-replace promotion; independent replay uses retained tools/components/source
in network-disabled containers with no host build cache. Final-path status is
recorded in that separate proof, before updating the review index/current link.

## File-by-file compliance review

| File | Contract review |
| --- | --- |
| `common/com/dsl_entry_declarations.h` | Borrowed construction inputs, scalar grant encoding, structural-only promises, output atomicity and allocation/lifetime documented; explicit inline bit helper. |
| `common/com/dsl_entry_declarations.cxx` | Every new helper reviewed against scalar/type/state/entry joins; preflight before WN construction, fresh kids, XPRAGMA pointer union respected, no scope activation, assertions separate from release diagnostics. |
| `common/com/wn_pragmas.h` | Four append-only IDs, unchanged old meanings; schema/design comment matches native transport. |
| `common/com/wn_pragmas.cxx` | Matching names/users/scope and sentinel; compiled old ID/name matrix. |
| `common/com/dsl_gatekeeper.cxx` | Architectural and changed-function comments describe structural metadata/return distinction, early malformed/foreign refusal and separate VHO authority; no whole-file legacy comment-cleanup claim. |
| `be/vho/dsl_cache_access.h` | Transient proof ownership/invalidation, bounded positive lane, unsupported results, untouched refusal output and no full admission claim. |
| `be/vho/dsl_cache_access.cxx` | All helpers/constructor/API contracts checked against actual actor/use/effect visitors; existing independent source derivation reused, no REGION seeding or inferred grants; pool containers destruct before pop. |
| `be/vho/dsl_entry_admission.h` | Cache snapshots are private invocation-owned obligations; revalidation contract includes grants. |
| `be/vho/dsl_entry_admission.cxx` | Capture/revalidation and architecture comments updated; no proof recursion, missing obligations cannot downgrade, unsupported strict execution/consumption retained. |
| `be/com/dsl_pu_transaction.h` | Public clone contract exposes new cache/state remapping refusal before allocation. |
| `be/com/dsl_pu_transaction.cxx` | Preflight comment matches the existing non-cloning state/effect boundary; legacy absence behavior retained. |
| `be/com/tests/dsl_executable_interface_audit.cxx` | Explicit driver-owned scopes/pools; cache mode reports dispositions without altering old B/entry modes or producers. |
| `be/vho/tests/dsl_cache_access_contract_test.cxx` | Every helper/main documented; actual native formals/operators/state/effects/return ABI and mapped writer/reader, source positions after formal expansion, explicit poison/count/refusal/lifetime oracles. No invented logical graph or append proof. |
| `be/vho/tests/dsl_cache_access_test.py` | Functions documented; fresh directories, exact process/status oracles, raw images/diffs, expected driver failures and partial-output naming. |
| `be/be/Makefile.gbase` | VHO owner registration for the new implementation; no new library. |
| `ir_tools/Makefile.gbase` | New fixture/object/dependencies/cleanup and all direct standalone admission consumers linked; new tabs only required single recipe prefixes. |
| `doc/AI-COMPILER-DSL-REGION-DRR1-D.md` | Rationale, schema, boundaries, actual validation scope, staged publication and manual file review kept explicit. |
| `doc/AI-COMPILER-DSL-REGION-CONTRACT-REVIEW-v0.3.md` | Implementation status links to bounded D preflight; functional authority/append still open. |
| `doc/AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md` | DRR1-D progress recorded; DRR1, DRR5 and producer migration remain unchecked. |

Paths in the table are relative to `osprey/` except `doc/`. Review covers all
changed/new files, naming, whitespace, architectural/function contracts,
ownership, compatibility, dependencies/options, validation, documentation and
retention. Unrelated existing comment/inline debt is not certified or repaired.
