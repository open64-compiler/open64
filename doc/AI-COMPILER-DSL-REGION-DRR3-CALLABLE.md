# DRR3 callable handle lowering

Base: `0ca01da3ca`. Scope: mandatory semantic lowering within the active PU,
including at O0. No producer-default switch, IPA inference, arithmetic change,
new runtime library or mapped format change is authorized by this slice.

## Pre-implementation rationale

The generic VHO lowerer tracks only results of earlier DSL definitions. Native
callable formals and caller result slots are different sources of the same
runtime tensor handle. Merely accepting their source LDIDs would leave caller
addresses and hidden return stores referring to tensor carriers that were never
initialized after lowering. The complete invariant is initialized handle flow
through entry, DSL computations, actuals, result slots and return stores.

Reuse `be/com/dsl_runtime_interface` for pointer-handle projection, physical
entry/prototype, call flags, source locations and hidden stores. Its established
complete-plan interface remains unchanged. Add a scoped entry point that checks
only the active owner's complete local plan and its declared call boundaries.
The generic runtime has one fixed pointer handle ABI; a per-PU phase may apply
that declared ABI independently without reading or modifying a foreign PU.
No callee body discovery, signature inference, optimization or private-retirement
policy is introduced. Existing complete-program plans keep their stronger
cross-plan checks. All schema records, row layouts, versions, subsection IDs,
opcodes and writer/reader contracts remain unchanged.

VHO constructs the complete local request from resident symbols and canonical
rows, proves straight-line definition/use order before projection, then lowers
definitions into the same runtime calls and captures. Mirror those captures into
projected local slots so existing call and return rewrites read the actual
handle. Resolve input formals and call results via existing projection rows.
Do not treat a hidden output as initialized on entry. Reject control-flow,
unknown calls/escapes and unsupported stores rather than invent dominance or
alias proofs. Inline PUs without callable boundaries retain the original path.
Preflight refusal must preserve code and projection rows; existing direct commit
may partially mutate on a later failure and is not advertised as rollback.
Copied-tree specialized GEMM APIs must refuse callable projection before mutation.

## Compliance checklist

- [x] Read actual root and frontend instructions in full, both relevant skills,
  impact/retention policy, current DRR2 and DRR3 boundaries, shared ABI services,
  and retained normative WHIRL extraction (original PDF not reauthenticated).
- [x] Review every changed file: scope/ownership, naming, contract/architectural
  comments, space indentation, member-inline rule and pool/scratch lifetimes.
- [x] Preserve legacy default, old complete-plan ABI, original tensor types and
  logical rows, binary layout and numerical/runtime operator contracts.
- [x] Focused formal, call-result, multiple-result/pass-through and malformed
  use/owner/type/order/control-flow checks; preflight no-mutation evidence.
- [x] Mapped before/after images, source-interleaved current/prior-reader dumps,
  exact raw diffs and legacy comparisons.
- [x] Build be/be.so, wopt.so, ipl.so, lno.so and lw_inline; retain symbol,
  dependency and actual component-call evidence.
- [x] Exercise source-to-post-LNO native/legacy callable O0–O3 and inline controls;
  qualify observed phase boundaries separately from runtime execution.
- [x] Retain commands, source/tool identities, failed attempts and immutable
  durable receipts; independently reopen final paths and commit locally.
- [x] Run focused suites, exact-file review and git diff --check. No push/PR.

DRR3 joint FHE conversion/expansion/publication remains a separate open gate.
This generic runtime fix does not certify encrypted execution or performance.

## Downstream identity boundary found during validation

The first repaired frozen callable lowers all six PUs through VHO. Enabling
LNO's PREOPT then fails output finalization because CALL re-emission leaves the
managed callsite association on the old WN. Preserve that existing identity in
nonpersistent STMTREP state while source WNs are available; rebind through the
existing compare/replace service when the common emitter creates the replacement.
This is shared PREOPT/full-WOPT identity transport, not source-name or COMMENT
matching. No table row or mapped size changes. Do not certify call duplication,
merging, IPA cloning or arbitrary control-flow support from straight-line cases.

Re-emission also compares the captured source pointer and callee before rebinding.
A duplicated annotated statement cannot silently steal an already rebound row;
such a transformation needs a separately established callsite identity. Source
pointers remain phase-local comparison tokens, never persistent identities.

The existing LP64 layout guard rejected storing an extra source pointer directly
in STMTREP. The implementation keeps only a four-byte invocation token in the
record's existing padding. A stack-owned WOPT callsite scope retains ID/source/
consumption state and restores any enclosing scope on every return. Its bounded
vector scratch is destroyed at invocation exit; source borrows are released on
successful emission. Existing 112-byte STMTREP and 88-byte CODEREP guards remain
unchanged. No new backend library dependency or persistent field is introduced.

Mapped post-LNO reopening also exposed loss of the declared direct handle-slot
operand through copy propagation. Preserve represented by-value direct operands
at CODEMAP import using the existing temporary COPYPROP disable/restore protocol
and `CF_DONT_PROP` on the actual variable. Capture the callsite token before
Enter_rhs. Unannotated calls and operands remain on their established path.
Do not insert unmodeled stores during emission or relax the mapped ABI verifier:
SSA, DU, DSE and ordinary emission must all see the same required source slot.

The shared projection constructor now explicitly records `ST_addr_passed` for
output-slot LDA/PARMs. This is required standalone symbol evidence, but is not
the downstream miscompilation's root cause: the full driver's address analysis
already establishes those facts. The retained points-to trace proves this.

The root cause is `OPT_STAB::Compute_FSA_call`: its by-reference branch collected
the CALL occurrence's AUX_ID instead of the argument's referenced storage.
It then removed the real output slot's chi node and propagated its initial null
value past the call. Reuse the existing direct-LDA collector, including the
whole ST alias group. If a reference is not a direct LDA, retain the existing
conservative lists instead of claiming a complete reachability proof. Ordinary
by-value pointer handling is unchanged. This shared repair applies to ordinary
scalar reference arguments and projected tensor outputs, independently of CNN,
FHE, target, source spelling and optimization level.

## Remaining full-WOPT boundary

The historical failure and unsuccessful attempts below are retained as the
baseline for [the full-WOPT identity repair](AI-COMPILER-DSL-REGION-DRR3-WOPT.md).
That continuation qualifies full WOPT without changing these original receipts;
joint FHE acceptance and producer-default switching remain open.

The qualified production matrix ends at post-LNO (`w=off`), including PREOPT,
at O0–O3. An additional full-WOPT O2 probe still substitutes a preg for the
first declared input handle slot. The current projection row records ST/TY
identity, without a preg offset or expression provenance. Independent reopening
correctly rejects that output. This is not accepted evidence or a relaxed ABI.

Temporary attempts to retain the slot through rename/propagation/register
admission did not close that boundary and are excluded from this commit. Their
patches, commands, source diagnostics and failed outputs remain retained for
review. Follow up by reviewing how the existing projection/call contracts track
optimized physical values while preserving source identity, verifier strength,
SSA/DU consistency and old-image behavior; do not inject unmodeled emitter stores,
fabricate escape facts or change the binary schema without a reviewed contract.
Full WOPT, joint FHE terminal qualification and producer-default switching remain
open. The present slice fixes the original generic callable lowering failure
and qualifies its complete handle flow through post-LNO, not all of DRR3.

## Validation and retained evidence

The validation configuration is the existing X8664/n64 frontend scaffold in
pinned Linux amd64 image
`sha256:b18b7676ae388026312993b0a299c4ca6ca36999444f337f6826ea5ff1e8f577`.
Its historical ELF machine-10 placeholder does not establish MIPS or hardware
qualification. Arithmetic lowering, source precision and runtime operator ABI
are unchanged. No execution, encrypted-runtime, GPU correctness or timing claim
is made.

| Check | Observed result |
| --- | --- |
| Focused native protocol | Three PUs, two results per call, pass-through and call-result reuse; 14 value and six call projections; entry lowered before its callees without foreign entry mutation |
| Negative boundaries | Six preflight refusals preserve entry/projection state; two publication refusals preserve existing images |
| Ordinary reference family | Eight PREOPT/full-WOPT O0–O3 vectors preserve potentially written direct/indirect-reference values and still fold the unrelated by-value local to nine |
| Original compiler control | The authenticated previous compiler incorrectly folds the direct reference-written value to its initial seven on the same input |
| Actual driver | Sixteen FX/callable × native/legacy × O0–O3 source-to-post-LNO vectors reopen; callable images retain six PUs, nine calls and 129 argument bindings |
| Existing behavior | All 16 frontend dumps and eight inline terminal dumps match the authenticated DRR2 receipt exactly |
| Mapped compatibility | Current and previous readers produce identical source-interleaved dumps of all three focused images; 15 paired semantic queries on five authenticated legacy inputs are unchanged |
| Components | Rebuilt and linked be/be.so, wopt.so, ipl.so, lno.so, lw_inline, reader and native fixtures; unchanged dependency sets; no builder/JsonCpp leakage into be.so or lw_inline; actual driver loads all four backend plugins |
| Existing suites | Default lowering, complete-plan runtime projection and WOPT semantic-info suites pass; all six numerical/SIMT/shadow/WGMMA producers pass across 22 compiler-contract invocations |
| Additional compatibility | Cross-type view retirement and grouped expansion/rollback/mapped-reopen protocols pass |

The full default builder fixture reports `admission accepted an unsealed legacy
fixture`. Relinking that same fixture with the original runtime-interface service
reproduces the failure. This isolates the observation from this service change;
it is not a reconstruction or certification of the complete old compiler.
The focused complete-plan and grouped transaction lanes pass. The failed broad
fixture, original-runtime control and setup/experimental failures are retained.
The standalone syntax script compiles its production translation units, then
fails linking its helper because its unchanged recipe omits the established
`PU_INFO_STORAGE` constructor and `Release()` implementation. The script,
builder and storage implementation are unchanged from this slice's base.
This infrastructure failure is retained; the production linked components and
native fixtures are separately validated. It is not reported as a passing
complete syntax/layout matrix.

The conservative impact selector also requests full FHE certification for the
shared optimizer files. That certification, semantic-conversion terminal gate
and miniature checkpoint are still open under DRR3. Focused results do not waive
them or authorize producer-default switching. The full-WOPT tensor probe is
retained as failed evidence, even though ordinary scalar full-WOPT checks pass.

Durable evidence family:
`artifacts/review/ai-optimization/drr/drr3-callable/sha256-228fa06090ff1d06ad45099772e3bc31e8ed746dd3e2526927eadfdb8c7f579f`.
The digest identifies `native-final/callable/callable.after.B`. Inspect its
paired `.T` and `callable.before-after.diff` without filtering or normalizing the
raw dumps. The receipt retains commands, identities, sources, tools, all failed
attempts and the original compiler control. A separate final-path verification
receipt records reopening and replay using retained tools and source.

## Exact-file compliance review

Each row was manually checked for the applicable contracts, scope, mutation and
failure behavior, comments, naming, spaces, method placement, ownership,
compatibility and validation. No new C++ files or shared-library dependencies
were introduced. New one-statement methods are explicitly inline in headers.
Bounded journal/plan scratch is invocation-owned and automatically destroyed;
WNs and symbols use the established caller/PU pools. Fixture lanes abort builder
state on both success and refusal. This does not certify a directory-wide pool
audit or unrelated historical comment debt.

| File | Review result |
| --- | --- |
| `doc/AI-COMPILER-DSL-REGION-DRR3-CALLABLE.md` | Pass: invariant, scope, evidence and unfinished gates explicit |
| `doc/AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md` | Pass: DRR3 acceptance remains unchecked; bounded progress linked |
| `osprey/be/com/dsl_runtime_interface.h` | Pass: fixed local ABI, residency, preflight and late-failure caller contracts |
| `osprey/be/com/dsl_runtime_interface.cxx` | Pass: shared validator/commit, complete-plan preservation, no peer scope activation |
| `osprey/be/com/dsl_pu_interface_verify.cxx` | Pass: initialized diagnostic evidence; unchanged rejection semantics |
| `osprey/be/opt/opt_alias_analysis.cxx` | Pass: existing storage collector owns the shared reference invariant; unresolved references conservative |
| `osprey/be/opt/opt_dsl.h` | Pass: scoped ownership, noncopyable journal and inline trivial methods documented |
| `osprey/be/opt/opt_dsl.cxx` | Pass: exact-once compare/rebind, active owner checks, no persistent pointer |
| `osprey/be/opt/opt_emit_template.h` | Pass: emitter transports existing identity, rejects theft/duplication, introduces no policy |
| `osprey/be/opt/opt_htable.h` | Pass: initialized transient token; existing LP64 guards unchanged |
| `osprey/be/opt/opt_htable.cxx` | Pass: existing propagation controls restored; ordinary operands retain prior path |
| `osprey/be/opt/opt_main.cxx` | Pass: journal lifetime matches actual optimizer invocation and pool teardown |
| `osprey/be/opt/opt_ssa.cxx` | Pass: import precedes operand propagation/source release; shared engine preserved |
| `osprey/be/vho/dsl_lower.h` | Pass: direct-entry replacement and failure limitations exposed |
| `osprey/be/vho/dsl_lower.cxx` | Pass: typed straight-line flow, unknown control flow refused, shared ABI service reused |
| `osprey/be/vho/tests/dsl_lower_contract_test.cxx` | Pass: driver-owned PU turnover, independent flow oracle, source positions, refusal cleanup and no-replace publication |
| `osprey/be/vho/tests/dsl_callable_lower_test.py` | Pass: authenticates prior tools, retains raw maps/diffs, asserts scalar semantics and refuses existing publication |
| `osprey/torch2whirl/python/tests/drr2_driver_test.py` | Pass: opt-in lowering coverage, unchanged default test mode, actual argv/plugins/mapped boundaries |
| `osprey/torch2whirl/README.md` | Pass: working boundary options, legacy default and unqualified full-WOPT/runtime gates explicit |
