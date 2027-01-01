# DRR1-B: independent executable interfaces

Authorized from `6823a116af`, following approved v0.3 P2 and DRR1-A. This
milestone adds an explicitly invoked read-only same-PU query and legacy
comparison. It changes no producer, mapped schema, execution or phase default.
Mandatory profile dispatch/consumption and state authority remain DRR1-C/D.

## Pre-implementation rationale and checklist

The invariant is executable definition-before-use and observable boundary
crossing, independent of entry declaration kids, descriptive comments and
legacy interface rows. The existing REGION verifier collects all definitions
before uses and checks a last stored result; that mechanism cannot establish
ordering or find an omitted second consumer. Reuse native WHIRL, resident
symbols, logical opcode/value/operand joins, physical formal/result ABI and
runtime projection records. Do not duplicate CFG/SSA or alias analysis: reject
unsupported joins or memory ambiguity explicitly until the owning optimizer
can supply a proof. Legacy rows are only the comparison oracle after analysis.

A caller supplies an actual attached executable BLOCK boundary and selected PU.
Walk the entire executable body in order, flattening lexical BLOCKs and
pragma-REGION bodies with no exits; never consult REGION rows while deriving.
Analyze unique direct definitions, typed loads/addresses, calls, return/result
stores, logical operands and representation bindings. Keep all scratch and
returned facts in real caller/analysis pools. No WN, symbol, type, table or
scope mutation, even on refusal. Publish facts only on complete supported
analysis; comparison recomputes facts to avoid stale-proof reuse.

- [x] Applicable root instructions read fully earlier in this conversation and
  reconfirmed byte-unchanged; no nested guide applies. Workflow, test impact and
  artifact policies reviewed. Native WHIRL reference sections used by v0.3/A
  remain applicable; no representation/encoding change is proposed.
- [x] Keep the analysis in be/com and legacy comparison in a separate unit;
  mechanically verify derivation has no legacy REGION-store dependency.
- [x] Require resident driver-selected ownership and a unique attached boundary;
  never activate another PU or use another PU's local table.
- [x] Distinguish first-use inputs, actual exported results and all escapes;
  declarations, hints, last stores and no-alias flags provide no proofs.
- [x] Reject ambiguous/late definitions, invalid/foreign references, unsupported
  control flow/alias/state proof and malformed logical/projection joins.
- [x] Compare legacy rows afterward, including extra/missing inputs/results,
  duplicated rows, actual order and nonzero legacy result ordinals; never infer
  ownership/permission from their flags.
- [x] Test same-PU nested boundaries, native and logical operations, real result
  ABI, addresses/calls, projection and state limits, comment independence,
  changed old rows and executable second consumers, mapped images and clones.
- [x] Rebuild/link backend components/readers and applicable native tests;
  inspect symbols/dependencies and real phase/component loading.
- [x] Review every new/modified file for comments, naming, pool lifetime,
  single-statement methods, no-new-tabs and compatibility; retain commands,
  genuine .B/.T inspection, unchanged-image evidence and explicit limits.
- [x] Commit locally; no push, PR, producer switch or later-gate completion.

## Implementation contract

`be/com/dsl_executable_interface.{h,cxx}` derives transient typed facts using
native WHIRL and existing image queries. `dsl_legacy_interface_compare.cxx`
reads legacy stores **after** derivation. The derivation object's undefined
symbols contain no `DSL_Region_*` reference. No common/com record, WN/opcode/TY
encoding, ELF section, existing pragma/operation version, producer or driver
pipeline is changed. No new external library is linked into be.so.

Each query requires the exact selected resident PU, scope and map and an
actual executable BLOCK. It checks unique physical attachment and bounded,
strict tree traversal. Only executable bodies are visited: entry pragmas,
REGION pragmas and declaration kids are excluded. Descriptive comments are
ignored; old semantic opcode carriers explicitly need native lowering rather
than silently becoming hints. Transparent pragma REGIONs must have BLOCK
bodies/exits and no exits. Other control flow, EH/MP and indirect memory need
the owning CFG/alias proof and return UNSUPPORTED.

The scan records ordered uses and definitions before resolving dataflow.
A later definition cannot justify an earlier read. Reassignments/multiple
definitions need reaching-definition proof. Native logical expressions must
join their actual definition, value, typed direct operands and owner-qualified
rows. Model inputs remain SYMBOL values, constants remain CONSTANT values,
and operator results reuse the existing definition query. Model-input ordinals
come from their existing typed schema attribute, never old REGION ordinals.

Facts retain source and physical ST/TY, an available logical value ID (zero
when only native identity is resolved), actual definition/use witnesses and
escape reasons. They distinguish first-use inputs, exported results and
escapes through outside consumers, addresses, scalar call actuals, explicit
RETURN_VAL and real result-formal stores. A last unused STID or OutputLogits
definition supplies no publication proof. Native return/prototype types and
terminal result stores are checked. Multiple writable results, result-formal
reads and work after publication need alias/disjointness proof; ST no-alias
metadata is never that proof. Fixed scalar by-value calls are checked against
actual prototype slots; opaque/tensor/by-reference calls require a summary.

Input-formal ordinals are derived from actual FUNC_ENTRY IDNAMEs. Facts keep
executable first-use order. Comparison can also prove the established callable
ABI ordering by those physical formal ordinals and exact symbols/types. This
matters for captured projection blocks: downsample arguments execute first,
while their real function formals retain the canonical ABI order. The old
rows cannot choose or supply that independent ordinal. Legacy result ordinals
are ordered without inventing a universal ordinal-zero rule.

Runtime projection rows map a physical handle to its exact owned source value
and type; the existing active-PU runtime ABI validator is reused, followed by
independent handle initialization/use ordering. Ambiguous or mixed source/
handle definitions refuse. Stateful operations need independent state-to-value/
access proof (DRR1-D); observed effect rows and old flags grant no authority.
No partial fact set is published on derivation failure. Comparison publishes
completed facts even when its row oracle mismatches. All scratch is scoped to
one real MEM_POOL and destroyed before its pop; completed arrays belong to
the caller's real pool. Queries neither switch scope nor mutate program state.
Every IR edit invalidates old facts; comparison always recomputes them.

## Validation results and qualification limits

Native linked tests run in the RV64 linux/amd64 component configuration using
image `e88a22598a90828de949da17707b429b209fe68197e9dcdb945e86327f9c15c7`.
Frozen corpus replay uses its authenticated frontend configuration in image
`b18b7676ae388026312993b0a299c4ca6ca36999444f337f6826ea5ff1e8f577`.

The frozen producer is **configured X8664**, with the bridge's existing `n64`
fixture initialization and 64-bit pointer/scalar sizes. Its
`common/com/x8664/config_elf_targ.cxx` deliberately returns ELF machine 10 as a
legacy `.B` placeholder. That header is not evidence of a MIPS compilation.
The auditor prints its compile-time X8664 identity; the runner authenticates
all 923 receipt manifest files, checks the frozen configuration and each ELF
identity, and refuses a differently configured tool. Early staging names/logs
called this cache MIPS based on that placeholder; the target assertion caught
and corrected the qualification label. No frozen receipt or producer changed.
No hardware execution or target code-generation qualification is claimed.

| Gate | Result |
| --- | --- |
| Native semantic fixture | 91 checks pass: actual first uses/live-outs, a dead last definition, changed old rows, omitted second consumer, nested same-PU boundaries, declaration/comment independence, native call/address escapes, return/prototype/result bindings, runtime projection, logical source/constant/operand joins, owner/type/detached/shared-tree/budget/REGION failures and explicit alias/state/carrier refusals. |
| Mapped and previous readers | All 11 emitted images reopen in separate processes and rerun the production query; immediate previous DRR1-A reader dumps match exactly. Native cloning retains valid independent source/clone facts. |
| Read-only proof | Five genuine before/after pairs (basic, result-formal, RETURN_VAL, logical and projection) have identical `.B` bytes and empty raw `.T` diffs. All 11 images and matching dumps repeat exactly in a separate run. |
| Frozen corpus | All explicit disposition/count oracles pass across five captures covering all six contracts and callable CNNs; details below. Inputs remain hash-identical. |
| Components | Affected query units compile in RV64 and the frozen X8664 frontend configuration; be.so/be rebuild, and wopt.so/ipl.so/lno.so/lw_inline relink from compatible unchanged cached objects. No clean full-compiler build is claimed. Export/dependency/forbidden-symbol checks pass. Actual backend phase loads all four shared components; its output and lightweight inliner output independently reopen. |
| Existing regressions | DRR1-A full focused matrix, legacy REGION construction/lowering, lowering fixture, 16-cycle storage and native clone fixture, plus six operator-layout configurations pass. |

Mapped fixture setup follows the real backend: load globals, call
`Initialize_Special_Global_Symbols()`, then establish PU-local frames. The
projection test exposed the missing special-global initialization in the first
fixture reader; correcting that driver setup fixed it without changing the
production runtime validator or binary layout. All failed build/fixture and
target-label attempts remain in the retained logs.

### Frozen same-PU comparison

The independently reviewed oracle is checked in as
`be/com/tests/dsl_executable_interface_oracles.json` and the reproducible driver
as `dsl_executable_interface_test.py`. Unsupported queries publish no empty
"proof"; reports distinguish absent facts from a derived zero count.

| Capture | Legacy boundaries | Result |
| --- | ---: | --- |
| Inline BasicBlock | 2 | Both match: one incoming value and one actual live-out each. |
| Bottleneck | 2 | Both match; existing result ordinal one is preserved. |
| Prefill | 3 | Both decoder boundaries match (12 inputs, one result each). Outer prefill has 26 derived inputs but **no proven publication/result channel**; its one old declared output mismatches. |
| Decode | 3 | Unsupported: stateful operations still need state/value/access and alias proof; no partial fact set is published. |
| Callable CNN | 5 | All five callee boundaries match physical formal identities and actual result stores/RETURN (13/19/13/19/13 inputs). The top caller's opaque tensor call interface remains unsupported. |

That is **11 matching boundaries, one demonstrated mismatch and three explicit
unsupported boundaries**. These are comparison outcomes, not permission to
migrate producers. Prefill output publication, decode state binding/authority
and opaque caller summaries remain gates; no result ABI, grouping identity or
no-alias assumption is fabricated to make the comparison green.

Run the native matrix with a fresh output directory and built/authenticated
tools:

```sh
python3 osprey/be/com/tests/dsl_executable_interface_test.py native /tmp/drr1b-new \
  --test /absolute/build/ir_tools/dsl_executable_interface_contract_test \
  --reader /absolute/build/ir_tools/ir_b2a \
  --previous-reader /absolute/authenticated/ir_b2a
```

For the cached corpus, pass `corpus`, its exact receipt, the checked-in DRR0
v0.2 pins, a matching frontend-scaffold auditor and matching reader. The audit
executable's exit zero means execution completed; the Python runner separately
checks every disposition/count against the oracle. A mismatch is not hidden
by treating audit process success as proof success.

The raw impact-selector escalation and an exact-source semantic review are
retained. Only new explicitly invoked analysis/inspection code is added; no
production pass calls it. There is no materializer, numeric, mapped-layout,
checkpoint publication or default execution change. Focused/mapped, cached
corpus, component and layout evidence cross the affected boundaries; no new
full-model producer certification is claimed. The broader pre-existing builder
and standalone syntax-wrapper limitations recorded by DRR1-A are not presented
as new passes or silently repaired in this milestone.

## File-by-file compliance review

| File | Review result |
| --- | --- |
| `be/com/dsl_executable_interface.h` | Architectural/API/type contracts describe active ownership, borrowed WNs, pool lifetime, flags/ordinals, publication and refusal/invalidation. All exported functions have contract comments. |
| `be/com/dsl_executable_interface.cxx` | Every helper/constructor/API has a contract; ordered executable facts, bounds/purity/ABI checks, explicit unsupported cases, pool-aware containers and final publication manually reviewed. No legacy-store dependency or PU activation. The sole constructor has an empty body with substantive initializer work; no one-statement method is defined out of line. |
| `be/com/dsl_legacy_interface_compare.cxx` | Every helper/API commented; independently derived first-use/formal identities precede oracle access. Nonzero result ordinals, omitted escapes and authority flags handled without live writes. |
| `be/com/tests/dsl_executable_interface_contract_test.cxx` | All callbacks/helpers/main commented. Tests use public native mechanisms, real cloning/projector and genuine mapped writer; newly created symbols get source positions. Temporary malformed IR is restored before accepted image publication. |
| `be/com/tests/dsl_executable_interface_audit.cxx` | All callbacks/helpers/main commented. Driver owns global/scope/map/pool traversal and reports actual compile-time target and every disposition; no matching claims inferred from exit status. |
| `be/com/tests/dsl_executable_interface_test.py` | Fresh destinations, complete command/status logs, separate readers, exact/no-op diffs, receipt/config authentication and independent oracle checks. Does not reimplement the native analysis. |
| `be/com/tests/dsl_executable_interface_oracles.json` | Counts, unsupported-null facts and reasons reviewed against actual captured source/ABI and native observations; no invented result/authority. |
| `be/be/Makefile.gbase` | Two owner-local query objects; no library/dependency or default driver hook. |
| `ir_tools/Makefile.gbase` | Explicit native-test and standalone audit targets use existing native support; no frontend dependency enters be.so. |
| v0.3 contract review | Links actual DRR1-B scope and remaining dispatch/authority gates without rewriting historical capture claims. |
| Implementation plan | Records comparison results and unresolved publication/state/caller qualifications; no producer switch or overall DRR1 completion. |
| This document | Pre-implementation rationale/checklist, supported/unsupported contracts, actual target provenance, results, artifact scope and file review agree with source. |

All new source uses spaces; added tabs are only required make recipe prefixes.
Public legacy fixture ABI callbacks retain their established names. No new
one-statement class/struct method requires inline relocation. Instructions were
reconfirmed unchanged and all applicable milestone checks are complete.

## Retained evidence and next work

The durable receipt is under the primary checkout:

```text
artifacts/review/ai-optimization/drr/drr1-b/
  sha256-0f723268c80c0185165c59899fef97c3c775089f55f55b8545a547eae565dfa2/
```

`binary/basic.before.B` and `basic.after.B`, their matching `traces/*.T` and
`basic.before-after.diff` show a byte-identical read-only query, including all
ST/TY/managed/REGION and declaration data. The other four paired families are
retained likewise. `basic.clone.B` and `basic.clone.diff` show the inherited
native clone's intended extra callable/owned local identities; query facts
remain source/clone qualified. Frozen input hashes and separate matching
reader dumps join to the immutable DRR0 receipt; neither producer nor side
payload is regenerated. Source snapshots, patch, component/tool identities,
raw/reviewed impact plans, complete logs, validation and file review are
retained with SHA256SUMS/receipt metadata. Final-path replay is retained
separately before updating reviewer indexes.

Next is DRR1-C mandatory admission/revalidation/consumption. Its integration
must retain these explicit publication/state/alias refusals and satisfy the
actual producer-boundary certification gates before any migration. DRR1-D and
all producer switches remain open. No PR is authorized by this local milestone.
