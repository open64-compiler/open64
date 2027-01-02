# Builder fixture descriptor-sealing expectations

Base: `f60da70dbd`. This is a test-contract repair; preserve production builder,
admission, descriptor interning/sealing, legacy defaults and mapped `.B` layouts.
No PR or push is authorized.

## Pre-implementation rationale

The authenticated broad suite, production-native lane and registry lane fail
with `admission accepted an unsealed legacy fixture`. The native fixture
explicitly calls `DSL_Builder_Intern_Tensor_Type` and supplies that canonical
type to its constants/results. Its earlier production gatekeeper check already
accepts this program. Its shared publication-preparation helper nevertheless
demands admission rejection and at least one newly sealed type.

Canonical construction and legacy mutable construction share the invariant
that mapped publication requires canonical tensor descriptors and a valid
program. Their starting states differ: an already canonical fixture must admit
before preparation and sealing must be a no-op; a restored mutable fixture
must refuse admission, require actual sealing, then admit. Other malformed
contracts must still reject even when types are canonical. This distinction
comes from the constructor contract, not fixture names, target, optimization
level or order-dependent global interning.

The test driver owns this distinction. Give its existing helper an explicit
expected-mutable-state argument, supplied by each caller; verify both initial
admission and the number of newly sealed descriptors against that expectation.
Keep the existing seal service, final admission and negative mutation checks.
Do not remove the unsealed negative, weaken production admission or unseal an
interned type. The existing builder driver retains program verification and
PU selection; the sealing walk borrows that PU's tree and changes only its
mutable descriptors through the existing service. The helper does not publish
an image or grant backend passes a wider scope. No new pool, record, library
dependency, optimization or production option is introduced.

## Mandatory compliance checklist

- [x] Read actual scoped instructions, relevant contracts and impact/retention
  policies; start with a clean worktree and preserve unrelated work.
- [x] Authenticate prior source/tools and reproduce the broad/native/registry
  failures with independently successful mutable controls before editing.
- [x] Make caller expectations explicit; preserve all malformed/legacy tests,
  source positions, `.B` and production behavior.
- [x] Review each changed function-head/architectural comment, naming, spaces,
  ownership, mutation/failure behavior and inline/pool applicability.
- [x] Rebuild and run the full builder suite plus focused canonical/mutable
  and mapped/previous-reader controls. Prove legacy image/dump parity.
- [x] Classify source impact; reuse authenticated unchanged production-component
  identities instead of presenting a fixture rebuild as a backend change.
- [x] Enumerate every modified/new file, review compliance and run diff checks.
- [x] Retain immutable evidence/checksums, reopen final paths, and commit
  coherent verified work locally; no PR/push.

## Validation and evidence plan

Staging: `/private/tmp/open64-builder-sealing.N0CLOU`.
Baseline: `ai-optimization/drr/drr3-reentry/sha256-5ab89dbebe43c52fe716565677f0792938cafe6af0b5dcc33cf8de0e41d80668`.

Run the entire default fixture, existing production-native and registry lanes,
and all three mutable common/transformer/REGION lanes. Retain their mapped
outputs under fresh per-lane directories. Use separate exact-stem `-st -src`
dumps and prior readers; retain unnormalized raw legacy before/after diffs.
Existing canonical malformed ownership, operand/type, version, attributes and
address-escape checks remain enabled. Native canonical publication is the
positive contrast. Review normal component hashes and link closure to establish
that production bits are unchanged; no target/hardware/performance claim follows.
The existing conservative impact selector may select full materialization for
the broad test file; test-only changes do not invalidate production receipts.

## Local results

The only executable edit is the private fixture helper and its four callers.
The native caller declares canonical input; the common, transformer-expression
and transformer-REGION callers declare mutable input. Expectations are supplied
by the caller, never inferred from observed admission, so constructor regressions
cannot silently turn a negative test into an optional check. Existing canonical
malformed-input checks and all mutable rejection-before-sealing checks remain.

| Check | Result |
| --- | --- |
| Authenticated baseline | Full, production-native and registry lanes each reproduce the old failure; three mutable controls pass |
| Repaired fixture | Full default suite and all five focused lanes pass |
| Canonical path | Admission succeeds before preparation; newly sealed descriptor count is zero |
| Mutable paths | Admission first refuses, then succeeds after sealing 8, 12 and 28 descriptors |
| Mapped outputs | Nine images reopen with current and previous readers; complete dumps agree |
| Legacy compatibility | Six old/new pairs, across combined and isolated lanes, have byte-identical `.B` and full `.T` files; raw diffs are empty |
| Selected consumers | CKKS expansion transactions, view retirement and miniature publication pass |
| Normal compiler components | Eight binaries/shared components are byte-identical to the authenticated baseline, link-closed and retain their forbidden-symbol checks |
| Final comment review | Ownership wording corrected; rebuilding produces the exact same validated fixture executable |

The retained native trace contains two tensor constants, ADD and MATMUL, with
direct LDID operands and four tensor result stores sharing the canonical
`production_native_tensor` type. It is newly publishable because the stale test
expectation is fixed; the production builder/admission/reader/writer are untouched.
Legacy source positions remain unchanged, and source-interleaved dumps retain
their exact input stems in separate trace directories.

No backend implementation changed, so normal component build/load evidence is
inherited only through verified identical component hashes; the fixture itself
was rebuilt and linked here. No full materialization is rerun or claimed. The
platform remains the Linux amd64/X8664 n64 scaffold, not target hardware or
performance qualification. Existing unrelated comment debt in untouched portions
of the long fixture is outside this narrow repair; every touched function's
contract and the file's architectural comment are reviewed.

## Durable evidence and completion

The implementation and continuity documents are committed locally as
`d84223a36e`. The immutable primary receipt retains both fixture versions and
readers, exact source snapshots, all baseline failures, fresh successes,
before/after legacy binaries/full dumps, raw empty differences, selected test
artifacts, component identities and the scoped five-file review. The final-path
receipt joins the implementation and evidence-closure commits.

- [Primary receipt](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/builder-sealing/sha256-ecf4bc2d8e6f03f2ef1bcd2e7897e98be44748bc9fdd2dde51af83b07d1b014c/receipt.json)
- [Canonical native mapped trace](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/builder-sealing/sha256-ecf4bc2d8e6f03f2ef1bcd2e7897e98be44748bc9fdd2dde51af83b07d1b014c/qualified/native/traces/native.T)
- [Legacy mutable raw no-op diff](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/builder-sealing/sha256-ecf4bc2d8e6f03f2ef1bcd2e7897e98be44748bc9fdd2dde51af83b07d1b014c/qualified/common/common.before-after.raw.diff)
- [Independent final-path verification](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/builder-sealing-final-path/sha256-f37c181c86cdc32269815d0e4c040e00f90b11ab4f19b0c1d3fa0bf0085db5e3/reopen/verification.json)
- [Final scoped file review](/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/builder-sealing-final-path/sha256-f37c181c86cdc32269815d0e4c040e00f90b11ab4f19b0c1d3fa0bf0085db5e3/final-compliance.json)

Independent replay used only frozen tools, inputs and sources from the durable
receipt, with networking disabled and no active checkout or build-cache mount.
It authenticated 256 retained files, reproduced all three prior failures, passed
all six repaired lanes and checked 15 freshly produced old/new mapped image
records against their complete retained dumps. Every new image also agreed
with the previous reader. No IR or dump was normalized. All mandatory scoped
checks are complete; no PR or push is part of this milestone.
