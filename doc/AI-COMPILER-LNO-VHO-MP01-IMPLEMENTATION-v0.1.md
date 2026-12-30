# MP01 Shared Native WHIRL Comparison v0.1

Status: bounded implementation and focused native validation complete.
Unbuilt target/configuration lanes remain explicit qualification gaps below;
no H20 retargeting gate is closed.
User authorized MP01 independently of the broader G0/G1 target/tiling gates.
The bounded source baseline and retirement inventory are recorded below so
this MP01 change does not depend on the separate G0/H20 design-review branch.

## Frozen Source Baseline

Baseline: develop `69c501fe7f`. These source hashes match the original
matched-pair review. The six intervening G0/H20 documentation commits changed
none of the compiler sources or build inputs used by MP01 and are not part of
this focused publication.

| Baseline source | SHA-256 | Bounded retirement |
| --- | --- | --- |
| `osprey/be/lno/reduc.cxx` | `fc7f9bd0dde6e83da05740ab8e0b54cc6b68c89bd2254c7056814cc5167b70b6` | Private Equiv body, baseline lines 252-261: 10 lines. |
| `osprey/be/lno/reduc.h` | `91dbc9d5dc520b85326213e3d1d604810fee71915053753cd3e6befe42014b36` | Private Equiv declaration; no class-layout change. |
| `osprey/be/vho/dsl_accumulation_opt.cxx` | `c0bd5f6b130fbc5ced8ffa9b33cc5f9f31477aeafee1ee2685d8185806d539bb` | Comparison loop, baseline lines 264-273: 10 lines; unused set include: one line. |
| `osprey/be/com/wn_lower.cxx` | `49c0bf6211fad9f1e7f91572fe25c9a411a6599c60c4181340ffd3ac1e6d0f33` | KEY helper body, baseline lines 7792-7800: 9 lines. |

LNO's caller supplies native expression addresses in a live symbol/type scope;
VHO's caller supplies a complete selected statement tree and owns expected-tree
construction. Their shared invariant is ordered structural WN_Equiv comparison.
BLOCK traversal, repeated-node handling, phase-specific admission and lifetime
are explicit differing attributes, not reasons to duplicate the mechanism.

## Contract and Ownership

`osprey/be/com/wn_compare.h` and `wn_compare.cxx` contain one stateless backend
implementation. Expression and statement-tree entry points share traversal and
the existing WN_Equiv node predicate. Inputs are borrowed native WHIRL with
live symbols/types; no native tree, table, map, option, PU or numerical contract
is changed. This is structural comparison, not algebraic or alias equivalence.

Expression mode preserves the old reduction-address helper's kid-only contract,
including opaque BLOCK kids in statement-bearing expressions. Tree mode follows
ordered BLOCK statement lists as well as fixed kids, preserving shape/order/end
and VHO's rejection of repeated actual nodes. Both reject repeated expected
nodes as well. Neither introduces an alternative WN simplifier or verifier of
arbitrary invalid pointers. Existing LNO Tree_Equiv was also inspected: it has
BLOCK traversal and null-equality semantics and many consumers. It is outside
MP01's retirement set and is not silently redirected to a narrower contract.

Transient results distinguish equal, different, unsupported, malformed and
node-limit exhaustion. Only equal passes a caller's check. Logical DSL opcode
payloads refuse because node-local fields alone cannot prove their semantic
equality. This is an explicit robustness boundary, not new source admission or
reassociation permission. A zero node limit preserves the legacy unbounded
policy; callers may explicitly bound work. Iterative traversal avoids recursive
stack growth; local visited sets detect repeated/cyclic readable nodes. Scratch
is bounded by this invocation's visited/work items, owned by local standard
containers and destructed on every return; no pool-required API receives a
sentinel, and no input or scratch pointer escapes into persistent state.

The C-linkage entry points permit direct GNU-link observation in the Linux
integration fixture. They carry no persisted ABI fields or new runtime API.
Existing backend components compile the same source through their established
source lists; no new library or backend-to-LNO dependency is introduced.
The b2w backend source list must cover the new wn_lower dependency as well.

## Real Call Paths and Retirement Sequence

1. Add the shared service and robustness fixture. Route LNO Match and the VHO
   accumulation verifier through it while retaining legacy bodies as migration
   oracles; assert agreement on the admitted native cases.
2. Link the actual reduc.cxx and dsl_accumulation_opt.cxx into the native
   accumulation producer. GNU ld wrappers count shared entry without replacing
   the production implementations. LNO's real REDUCTION_MANAGER::Build uses a
   real array dependence graph; the fixture supplies only driver-owned context.
3. Verify valid/mismatched indirect addresses, missing dependence mapping,
   valid selected VHO bodies and corrupted reset/bounds cases, plus direct
   shared malformed/unsupported/budget tests. Retain pre-retirement evidence.
4. Only after the shared real-call tests pass, remove the local LNO expression
   body, VHO comparison loop/unused include and KEY backend duplicate. Rebind
   the KEY consumer, rebuild affected units/products and rerun the tests.
5. Record actual source replacement and added shared/test lines separately.
   Gross retirement is not net repository shrinkage or a tiling improvement.

Binding validation, expected-body construction/deletion and VHO diagnostics
remain in VHO. LNO retains recurrence classification, self-dependence proof and
reduction-map updates. KEY guarded lowering retains its own decision. No full
LNO pass, GPU execution, performance qualification or reduction-tree permission
is established by a linked contract fixture.

## Validation and Artifact Plan

The existing ir_tools Make lane supplies native initialization, source mapping
and independently reopenable mapped images. A dedicated Linux MP01 target uses
the existing accumulation producer with test-only integration enabled; ordinary
production options and the existing standalone accumulation target are unchanged.
The real matcher is compiled with function sections so unrelated loop/unroll
driver dependencies are not manufactured by the linked fixture.

Retain shared-case/call-count `.t`, existing AI_ACC trace, before/after native
images and independent `ir_b2a -st -src` output, source and build logs. Preserve
the selected program's behavior against its pre-retirement producer; any diff
must be explained. The comparator itself is read-only and creates no new IR
transformation. Production link checks cover applicable be/lno/standalone
consumers without adding a library; unavailable configurations remain explicit.
No expensive whole-model run is justified by this pure comparison boundary.

Durable publication follows [artifact retention](REVIEW-ARTIFACT-RETENTION-POLICY.md),
under the primary checkout's `artifacts/review/ai-optimization/lno-vho/mp01/`.
No pre-existing receipt may be replaced. The `current` link is a convenience;
the full-digest receipt and its checksums identify the retained evidence.

## Validation Results and Limits

Environment: isolated offline Linux x86_64 container on the development Mac,
configured RISCV64 output target, GNU C++98 backend build. No GPU was used.
The retained build/verification receipt identifies commit `677f0a51cf`. This
focused PR preserves its compiler, test and build-file bytes exactly; only
supporting documentation is reconciled to develop without the separate G0/H20
amendments. Source identity is checked before reusing that build evidence.

| Check | Result and scope |
| --- | --- |
| Before retirement | 18 cases passed with real LNO/VHO calls redirected through the shared API and retained old bodies used as agreement oracles. Snapshots of both migration sources, shared implementation, binary, checksums and trace are retained. |
| After retirement | 18 cases passed: 11 direct shared robustness cases, four real indirect LNO recurrence cases and three real VHO verifier cases. GNU wrappers delegate to production code; they do not replace matching. Each LNO case records one shared call; the positive VHO verifier records one. |
| Robustness | Unequal constants, operand order/types, node budget, repeated/cyclic readable nodes, null roots, expression-mode BLOCK roots and logical DSL payloads have explicit dispositions. VHO changed-bound/missing-reset negatives refuse. LNO offset/base-symbol mismatches and absent dependence-store mapping refuse. |
| Mapped evidence | Independent `ir_b2a -st -src` reopening of four current images and two retained baseline images. Read-only comparison diff is empty; both before/after producer dumps exactly match the pre-retirement dumps. The existing accumulation transformation diff is retained separately. |
| Existing producer/report controls | Standalone accumulation producer passes its existing malformed-record, altered-WHIRL, level/binding and tail/segment cases; both images reopen. Seven Python accumulation report tests pass. No new GPU arithmetic claim. |
| Production compilation/link | `be.so`, `wopt.so`, `ipl.so` and `lno.so` build/link through the existing component Make lanes. Production reduc/accumulation/KEY lowering objects reference the intended shared entries; components resolve the comparator through the existing backend source/link structure, without frontend-builder leakage or a new shared-library dependency. |
| Real component load/phase smoke | Backend `-O3 -PHASE:l=on:w=off:c=off` on the retained baseline image succeeds. `LD_DEBUG=libs` records initialization of be.so, wopt.so, ipl.so and lno.so; the phase trace records actual PREOPT, and the resulting source.N independently reopens with `-st -src`. This is one phase smoke test, not full LNO regression or interprocedural IPA qualification; IPL is loaded as an LNO dependency. |
| Other lanes | b2w CMake source registration is updated, not built here. Darwin, other configured targets and the KEY guarded rewrite's runtime behavior are not separately exercised. No CUDA/GPU, prefetch, profitability or H20 bypass qualification. |

Initial fixture failures are retained separately from accepted evidence. The
first used the wrong target ABI; subsequent test construction exposed constant
folding and the WN-map pool precondition. AddressSanitizer identified the map
allocation error; a real initialized/pushed pool replaced the malloc sentinel,
with graph/manager destruction before map deletion and pool pop/delete.
ASAN instrumented the fixture object only (`detect_leaks=0`), not the entire
compiler: this is a diagnostic result, not leak certification. Repeated mapped
snapshots use isolated writer children and copied PU bookkeeping, following
the existing ir_tools checkpoint protocol; process-owned writer state must not
contaminate the live producer or the subsequent comparison snapshot.

The initial component attempt also exposed stale generated target headers and
absent optimizer plugins in the cache. Those were resolved: regenerate target
info, use the normal WOPT build entry to prepare component links, build/link
WOPT and IPL, then relink LNO and run the phase smoke. Object-only validation
is not the final disposition. The user's requirement to maintain these shared
components for major-component swapping is recorded in `AGENTS.md` and
`doc/IMPACTFUL-TEST-STRATEGY.md`.

The memory-pool finding also produced Coding Guidelines 16-17 in `AGENTS.md`
and the separate MP-MEM1-MP-MEM3 DSL conformance queue in the main plan. This
does not allege the same sentinel bug in production VHO or close that audit.

## Actual Retirement and Added Infrastructure

Against the frozen source/count baseline above:

| Accounting unit | Actual result |
| --- | --- |
| VHO comparison mechanics | Retired/replaced the pinned 10-line loop and one unused set include. Binding, expected-tree construction/deletion and diagnostics remain in VHO. |
| LNO comparison helper | Retired the pinned 10-line recursive body and private declaration. Scalar matching and indirect address/offset/admission ownership remain in LNO. |
| KEY backend helper | Retired the pinned 9-line duplicate plus its now-empty conditional enclosure. The existing guarded consumer calls the shared expression API. |
| Shared implementation/header | 107 + 43 new physical lines, including contracts, iterative traversal, guards and diagnostics. This is centralized replacement with robustness, not line-for-line relocation. |
| New dedicated tests/runner | 273 + 114 new physical lines; existing producer gains integration and snapshot support. Build lists register the implementation in existing components. |
| Existing production files' patch churn | 19 additions / 44 deletions across reduc.cxx/reduc.h, dsl_accumulation_opt.cxx and wn_lower.cxx; this includes callers, declarations, comments, conditional syntax and formatting, not 44 duplicate algorithm lines. |
| H20 bypass / later mechanisms | Zero bypass retirement, target relocation or footprint/prefetch/parallelization extraction. The separate H20 G0-G6 correction queue remains unchanged. |

Gross duplicate retirement is 29 body lines plus one conditional include;
declarations/enclosures and net repository growth are reported separately.
The benefit is one implementation and shared failure handling exercised by
real callers, not a net line-count reduction or measured speedup. The extra
visited-set/traversal scratch versus LNO's old recursion has not been measured
as a compiler-throughput or peak-memory benchmark; retain that as a follow-up
measurement rather than claiming cost-free robustness.

## Changed-File Compliance

- `be/com/wn_compare.{h,cxx}`: architectural headers and function contracts;
  existing WN_Equiv/public logical-opcode query; no native layout/opcode/map,
  alias/numerical permission, active-PU or target-policy mutation.
- `be/lno/reduc.{h,cxx}`: indirect structural comparison only; revised Match
  contract; old declaration/body retired after oracle-backed shared calls.
- `be/vho/dsl_accumulation_opt.cxx`: updated verifier contract; expected-body
  ownership and error path retained; no selected-plan or arithmetic change.
- `be/com/wn_lower.cxx`: shared KEY consumer; lower_store comment reviewed;
  existing target/action/field/offset gates preserved.
- New C++ fixture, Python runner and existing accumulation producer: comments,
  real map-pool lifecycle, isolated snapshots, exact raw dumps/diffs and compact
  fixture reports. They add no production option or trace-schema allocation.
- `be/be`, `be/lno`, `ir_tools` Makefiles and b2w `localsf.cmake`: existing
  component ownership only; Linux GNU wrapper lane is test-only. Tabs occur
  only in required Make recipes among added lines.
- MP01 design/baseline, main plan, test strategy and `AGENTS.md`:
  bounded implementation status, normal shared-component build/link obligation
  and separate open memory-conformance effort. No separate G0/H20 design
  amendments, reference archives, target profiles or unrelated compiler changes
  are included in this publication.

`git diff --check` and focused source/comment/link review are required before
commit. No new backend library, native WHIRL format, numerical default, trace
option or source-level optimization admission is introduced by this extraction.
