# DRR1-C: mandatory entry admission and lifetime checks

Authorized from `5fa0753220`, after the approved v0.3 review and DRR1-A/B.
Legacy producers and mapped layouts remain unchanged. This gate enforces the
lifetime of declared obligations; it does not qualify transformer producer
migration or manufacture the topology/alias/state proofs still missing in B.

## Pre-implementation rationale

The common invariant is that a required entry obligation cannot disappear or
change meaning across an optional pass or be silently ignored by lowering.
Snapshot its native schema, profile, layer parameter and typed role/value
identities in a driver-owned invocation pool before optional PREOPT. Recheck
the current declarations and independently recompute executable interfaces.
Never seed analysis from declaration kids, legacy rows, names or comments.
Normal unprofiled inputs, including ordinary CNNs and legacy REGION producers,
continue through their existing gatekeeper/lowering paths.

Structural capture is not semantic admission. A valid role table alone cannot
prove the decoder chain, strict numerical semantics, writable-result
independence or decode state authority. Reuse DRR1-A structural validation and
DRR1-B executable facts. Diagnose mismatched bindings; return UNSUPPORTED for
unproved contracts. In particular, all four initial strict profile kinds
remain unsupported for execution until their complete owning domain proof is
implemented. Do not create a permissive fallback, fake proof callback or
caller-supplied success token to make a positive strict test pass.

VHO owns this mandatory domain gate; the backend driver owns selected PU,
map/scope and guard lifetime. It runs at every optimization level, independently
of optional recognition/options. Revalidation compares current obligations,
not an original statement count or descriptive grouping. Binding substitution
without a reviewed semantic correspondence is refused. No cached graph or raw
WN pointer is retained across edits. Each executable query has fresh scratch.

Consumption checks run before semantic lowering mutation and after its existing
canonical postcondition. Unsupported declarations remain attached on refusal;
there is no unconditional pragma deletion. Since no current strict profile has
a complete proof, none can be consumed yet. The implemented positive terminal
lane is ordinary/legacy input with no private declarations. Later profile
support must add both source proof and lowered result/effect correspondence
before permitting directive removal. This is an explicit migration gate.

The existing direct lowerer also accepts unprofiled native BLOCK fragments
without a resident FUNC_ENTRY. That is a different scope contract from driver
profile admission. Preserve it through a bounded absence-only scan of both the
available source and working tree. Any private declaration still requires the
full selected-PU gate. This avoids imposing a new resident-PU precondition on
ordinary legacy fragments while granting no profile or foreign-scope authority.

## Compliance and validation checklist

- [x] Read the worktree root instructions in full and identify ancestor/nested
  scope; no additional guide applies to planned files. Read workflow, impact
  strategy and immutable artifact policies.
- [x] Record all new/modified files and review contracts, DSL naming, spaces,
  architectural/function comments, inline methods, pools, release diagnostics
  and development assertions against the actual code.
- [x] Preserve WN/ST/TY/opcode/pragma/ELF/mapped row layouts, legacy operation
  meanings, producers and REGION teardown ownership. No new library.
- [x] Mandatory dispatch before optional PREOPT, at O0 through O3 and real
  backend scope; reject absent/duplicate/unknown/displaced obligations and
  same-shaped wrong bindings without optional discovery or scope switching.
- [x] Fresh post-change checks, comment independence, clone/new-guard ownership,
  repeated invocation/PU turnover and refusal without mutation; unsupported
  topology/alias/state/operation contracts remain explicit.
- [x] Guard all DSL lowering entry points before mutation and terminal exits
  after postconditions; retain unlowered obligations at checkpoints and refuse
  unchecked consumption. Preserve existing legacy lowering.
- [x] Run focused native/mapped malformed, lifetime and legacy regressions;
  retain genuine before/after B/T and raw diffs, exact commands and outcomes.
- [x] Build/link affected backend, wopt/ipl/lno/lw_inline and tools; inspect
  symbols/dependencies and actual component load/call evidence.
- [x] Run conservative impact selection and resolve scope using exact source
  evidence; no unauthenticated/full-model regeneration or hardware claim.
- [x] Retain immutable receipts, replay from final path, update review indexes
  and commit locally. No push, PR or producer switch.

## Implemented boundary

`be/vho/dsl_entry_admission.{h,cxx}` owns the guard. `Capture` records the
structurally validated obligations, exact PU, local symbol table and map in a
real invocation pool. It retains ST/TY IDs and scalar roles, not WN pointers or
a graph certificate. Each `Revalidate` uses a fresh pool and the current tree.
The bounded physical scan rejects shared/cyclic trees and unknown pragma IDs
before invoking the existing structural verifier. Its current ceiling is one
million physical nodes; exhaustion is an explicit unsupported diagnostic.

Dispatch is unconditional in `be/be/driver.cxx::Preprocess_PU`, before optional
PREOPT, shape refinement and target admission. The same guard spans the
optional early PREOPT and conversion handoffs. VHO checks before optional DSL
optimization and afterward. Every public verified-lowering wrapper reaches the
shared engine's pre-mutation check, including copied working trees. Existing
canonical/site postconditions precede its exit check. Selected-device/terminal
and language-VHO exits cannot silently retain private obligations. Unlowered
checkpoint handoffs revalidate rather than erase declarations.

The specialization checkpoint driver selects each source explicitly before
its transaction and each resulting PU before publication. It restores the
policy caller's exact original scope/map/PU context after its new preflight;
services never traverse or select another PU themselves. New clones require a
fresh guard. There is no process-wide admission registry and no change to
REGION runtime retirement or writer-directory lifetime (MP-MEM C1 remains open).

The source role checks distinguish entry/callee activation versus tokens,
position, ordered K/V pairs, trailing parameters and designated logits/activation
results. Independently derived values, ordinals and physical result channels
must match their declarations. Internally defined parameter classification,
complete domain topology, numerical and alias/state proofs remain unsupported;
source hints and `no_alias` metadata cannot fill them. The DRR1-A same-TY
reference rule is unchanged: a tensor value cannot be silently rebound to a
differently typed pointer result channel. Qualifying that physical result-formal
binding is an additional interface gate, not permission to relax the schema.
The supported same-TY RETURN_VAL fixture demonstrates actual interface joins
but deliberately remains an unsupported decoder profile.

Unsupported strict entry contracts return a structured refusal; the lowerer
counts the unsupported entry boundary separately from malformed IR. User/mapped
errors follow release diagnostic paths. The declaration-pair postcondition is
an internal side-effect-free development assertion after structural validation.
There is no new command-line control: correctness admission is not optional and
does not select an optimization or change its level/scope.

## Validation and evidence

Validated with pinned Linux/amd64 images:

- RV64 components: `e88a22598a90828de949da17707b429b209fe68197e9dcdb945e86327f9c15c7`.
- Authenticated X8664 frontend/n64 fixture:
  `b18b7676ae388026312993b0a299c4ca6ca36999444f337f6826ea5ff1e8f577`.

The latter uses the existing ELF-machine-10 writer placeholder; it is neither
MIPS code generation nor hardware qualification. The native declaration
fixture uses LP64D/RV64GC; the ordinary native backend parity fixture retains its
original LP64 configuration. Exact target/option vectors are in the receipts.

| Gate | Result |
| --- | --- |
| Native guard matrix | 75 checks: ordinary and fragment compatibility, captured versus uncaptured obligations, missing/all-removed/duplicate/unknown/displaced declarations, changed profiles/roles/same-shaped values, fresh executable-use/result checks, comments, unsupported CFG, foreign map, direct and copied lowering refusal, 32 fresh scratch repetitions and actual native clone/new-owner checks. |
| Mapped inspection | Seven genuine images independently reopen with explicit expected dispositions: ordinary OK, incomplete strict UNSUPPORTED, malformed INVALID. Clone owners rebind correctly. |
| Driver level/option boundary | 24 strict/malformed cases refuse at mandatory entry admission across O0/O1/O2/O3 with optional DSL PREOPT off/on. No pattern discovery is needed to select the gate. |
| Legacy driver parity | Eight actual previous/current backend pairs produce identical raw terminal WHIRL dumps. Previous-reader terminal dumps match. Native LP64 input, options and ordinary source remain fixed within each pair. |
| Repeatability/read-only refusal | Two final runs reproduce all seven B files, matching T dumps and raw diffs exactly. Ordinary lowering and unsupported strict refusal each retain byte-identical before/after images and empty diffs. The clone diff shows the intended extra callable/owned references. |
| Frozen legacy corpus | All 923 pinned baseline files authenticate; all ten PUs across five captures admit as unprofiled legacy inputs. No profile is inferred from transformer operators, shape or comments. Default interface-audit mode still reports 11 matching boundaries, one prefill publication mismatch and three unsupported decode boundaries; the opaque tensor caller stays unsupported. |
| Existing focused regressions | DRR1-A, the 91-check DRR1-B matrix, complete focused lowering fixture, mixed native/managed REGION lowering, 16-cycle storage, native transaction clone, six explicit physical lowering/provider/refusal/rollback modes, two-PU atomic checkpoint publication and six layout configurations pass. Retained legacy substrate, declaration and storage B/T match the prior receipt exactly. |
| Numerical regressions | Existing accumulation, compute-shadow, F16/BF16 SIMT, WGMMA and pipeline host/native-WHIRL fixtures pass. GPU execution and timing remain unknown; SIMT defaults and numerical algorithms are unchanged. |
| Components | Affected backend/VHO units freshly compile; be.so/be and normal WOPT/IPL/LNO/lw_inline components link. New guard also compiles in the authenticated X8664 scaffold. Exports, forbidden frontend/JsonCpp symbols and external dependencies are checked; actual backend/inliner products reopen. Compatible cached unaffected objects are reused, not a clean full-compiler build claim. |

The normal backend reserves an N output before per-PU admission. Refusal does
not finalize its global image. The test renames this aborted reservation as
`entry.partial.N`, retains it as failed-output evidence and proves a separate
reader rejects it; it is never called an accepted terminal B. No source image
or declaration is erased to recover from refusal.

All initial attempts remain separate: the original native-fragment regression
identified the narrower direct API; command setup initially selected the
no-phase CG default and mismatched the LP64D fixture; the output-reservation
check initially treated existence as publication. The numerical fixture uses
its established before-only accumulation mode and 64-column WGMMA atom. The
physical-plan fixture requires its explicit mode and matched n64 setup. A
concurrent component relink temporarily dropped LNO's WOPT dependency; ordered
relink restored the exact dependency set. None is hidden by weakening source,
profile or numerical acceptance.

The conservative selector and exact-source semantic impact review are retained.
The new enforcement has no arithmetic/materializer, mapped layout, producer,
route-option or checkpoint-publication algorithm change. Native/mapped refusal,
real backend parity, frozen-input inspection and focused checkpoint evidence
cross those affected boundaries. No new full-model producer certification is
claimed. DRR1-A's unrelated broad builder and standalone syntax-wrapper gaps
remain explicit; they are not presented as green new tests.

## File-by-file compliance review

| File | Reviewed contract |
| --- | --- |
| `be/vho/dsl_entry_admission.h` | Architectural/type/API comments distinguish structural capture from proof, selected ownership versus unprofiled fragments, pool lifetime, refusal, invalidation and consumption limits. DSL names; no one-statement out-of-line method. |
| `be/vho/dsl_entry_admission.cxx` | Every new helper/constructor/method/API has a reviewed contract. Pool containers destruct before pop; no sentinel pool, foreign traversal, WN mutation, persistent store or authority from observations. Mandatory checks and unsupported statuses remain explicit. |
| `be/vho/tests/dsl_entry_admission_contract_test.cxx` | All functions/callbacks commented. Actual native construction, source positions, actual-return versus declared-use distinction, malformed restoration, writer isolation, clone ownership and separate mapped scopes reviewed. Guard borrows end before builder teardown. |
| `be/vho/tests/dsl_entry_admission_test.py` | Real tool orchestration, fresh destinations, exact environment/options/statuses, independent readers, raw/empty diffs, old/new backend parity and partial-output rejection. No duplicate compiler algorithm. |
| `be/be/driver.cxx` | Modified function-head comments match mandatory phase order, driver-owned PU traversal and policy-context restoration. User refusals use release diagnostics; existing phase options, scope and REGION teardown remain intact. |
| `be/vho/dsl_lower.cxx` | File and modified engine/driver comments describe mandatory checks, copy/direct mutation and unsupported-versus-malformed counters. Every public wrapper shares the preflight. This narrow pass does not claim whole-file legacy comment cleanup; unchanged `VHO_DSL_Lower_Tree` still lacks a function-head contract and remains comment debt. |
| `be/vho/dsl_lower.h` | Changed API comments describe mandatory admission, post-change checking and existing direct-lowering failure ownership without changing signatures. |
| `be/com/tests/dsl_executable_interface_audit.cxx` | Entry mode is explicit; main's revised comment covers its separate gate. Default B audit and driver-owned scope/pool/legacy retirement remain unchanged. |
| `be/be/Makefile.gbase` | VHO owns the new source; no new library or frontend dependency. |
| `ir_tools/Makefile.gbase` | Explicit native guard test; standalone audit/lowering consumers link the same gate and executable-fact service. Only required recipe tabs added. |
| v0.3 contract review | Current C enforcement/unsupported limits linked without rewriting historical recommendations or source captures. |
| Implementation plan | Records enforcement and validation while keeping complete profile proof, consumption qualification, DRR1-D and producer switches open. |
| This document | Rationale, checklist, API/scope/compatibility boundaries, exact tests, failures and limitations agree with code and receipts. |

All new source uses spaces. Legacy tabs/whitespace in unchanged Makefile and
driver lines are not reformatted. Instructions are reconfirmed unchanged.
Review is scoped to the changed contracts; unrelated legacy comment debt is
reported above rather than silently claimed repaired.

## Durable evidence and remaining gates

The primary receipt family is:

```text
artifacts/review/ai-optimization/drr/drr1-c/
  sha256-3db12d131be79669b31744161f9c7a59a4e279853ebc6f3552f14531f1c19e96/
```

Inspect `binary/strict.before.B`, `strict.after.B`, their `traces/*.T` and
`strict.before-after.diff` for refusal without declaration/body/ST/TY changes.
The ordinary pair is similarly unchanged. `strict.clone.diff` shows the
additional owned callable; mapped checks use fresh guards for both PUs.
`legacy-substrate/region_substrate.before-after.diff` retains the existing
managed-wrapper lowering alongside preserved unmanaged REGIONs. Driver raw
parity diffs, corpus dispositions, source/tool/component snapshots, exact
commands, failed attempts, checksums and review are retained together. A
separate immutable final-path proof precedes mutable review-index updates.

This is the mandatory enforcement/lifetime substrate, **not complete strict
transformer execution or directive removal**. All four initial strict profiles
remain explicitly unsupported until complete domain topology, source numerical,
parameter, result-channel/publication and alias/state proofs exist. Revalidating
transformed strict semantics and consuming its directives will need those
owning proofs and executable lowered correspondence. DRR1-D, DRR4/DRR5 and all
producer switches remain open. MP-MEM C1/DRR7 teardown is unchanged. No PR or
push is part of this local milestone.
