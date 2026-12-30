# DSL Memory Ownership and Pool Protocol Audit v0.1

Status: MP-MEM1-A, bounded source audit for architectural review. No allocation,
cleanup, native IR, optimization, option or build implementation is changed.
MP-MEM1 remains open for the coverage and decisions below; MP-MEM2/3 have not
started. Baseline: merged PR 327, develop `0b59af3cfd`.

## 1. Governing Invariant

**Ownership and lifetime correctness are independent of the allocator.** Each
owned allocation needs an accountable release boundary; every borrowed WN,
map, PU, scope, vector element or table identity must cease being usable before
its referent expires. This applies equally to heap-backed and pool-backed data.
A live arena does not establish semantic validity, a reset does not repair
external borrows, and a pool pop does not run required C++ destructors.

Open64 pools provide scoped reclamation, not ownership inference, automatic
transaction rollback, analysis invalidation, or permission to retain another
PU's pointers. Do not replace this audit with a count of `new` versus `delete`,
or a directory-wide conversion of allocation spellings. Compiler-process
storage is also distinct from the GMEM/SMEM/register storage being modeled.

Classifications used here:

| Classification | Meaning |
| --- | --- |
| Ownership/lifetime gap | Source identifies an allocation or borrow whose required retirement is absent from the reviewed lifecycle. No measured leak size or reproduced crash is implied. |
| Conditional API risk | The callee has a stronger precondition than allocation alone; the hazardous operation/configuration is stated explicitly. |
| Reviewed cleanup | The inspected normal/refusal paths have explicit ownership and cleanup. This is not universal exception safety or whole-compiler leak certification. |
| Conformance improvement | Correct ownership could be made easier to maintain or reclaimed through existing pools. It is not automatically a bug. |
| Coverage open | A caller, epoch, exceptional exit or operator family needs further study before declaring conformance. |

## 2. Scope and Method

Follow the abstraction/call graph, not a repository-wide clone search:

1. Driver-established PU and program/checkpoint lifetimes.
2. VHO graph/fact/locality/plan ownership and the real GEMM orchestration exit.
3. Native WN/map/scope services and the MP01 comparison/expected-tree clients.
4. Shared REGION stores, program cloning, external-source handles and metadata.
5. The native builder's begin/abort/reset boundary and its real Python bridge.
6. Representative WOPT and process-context/registry lifetime controls.

The [source index](AI-COMPILER-DSL-MEMORY-OWNERSHIP-AUDIT-v0.1.json) pins reviewed
files and bounded ranges. A whole-file hash pins identity, not a claim that
every function in that file was audited. Negative call-site searches are
restricted to the relevant owners/consumers and are not proof about every
possible external embedding. This is static source evidence: no new allocator
instrumentation, fault injection, sanitizer or repeated-session run occurred.

## 3. Shared and Differing Attributes

| Family | Shared invariant | Difference that determines the owner/release boundary |
| --- | --- | --- |
| Invocation scratch | No result or borrow may escape the call | MP01's local set/vector storage is destructed on every ordinary return; WN inputs are borrowed, not reclaimed by the comparator. |
| PU-local analysis DAG | Consumers must die before borrowed providers | A tile analysis borrows graph/facts/locality; fetch borrows tile IR; physical/runtime/feedback borrow progressively later views. A single untyped pool pop cannot express this ordering. |
| Detached expected/candidate WNs | Strict tree ownership and correct active map context | A verifier owns its temporary expected tree; successful materialization transfers a candidate to the caller. These WNs use native WN allocation, not an analysis-container arena. |
| Program handoff records | Explicit transfer must replace a shorter-lived borrow | Selected tile/fetch records and owned strings must survive ordinary PU teardown until program publication. Clearing them at every PU exit is incorrect. IDs still need program/epoch validity even without raw pointers. |
| Resident multi-PU transaction | Native state must remain live through all dependent output | A terminal checkpoint holds multiple PU scopes simultaneously. Its existing commit-stage failure contract is stop-process, not retryable rollback. |
| Builder program | Begin/abort must retire the previous owned program | A long-lived native extension can build multiple programs in one process. Process exit is not its per-program cleanup API. Shared global ST/TY/string identities have a different lifetime. |
| Process registries | Owned entries and borrowed references need coordinated reset | Copied domain names, WOPT semantic rows, external-source generations and device-profile contexts differ in retention, identity and invalidation rules. `clear()` retaining capacity is not by itself a leak. |

Lifetime is bounded by the earliest of storage reclamation, explicit deletion,
provider destruction, vector reallocation, table/image reset, or semantic
invalidation. A pool that has not been popped does not override these events.

## 4. Ownership and Cleanup Ledger

| ID / owner | Owned storage | Borrowed storage / escape | Success, refusal and cleanup disposition |
| --- | --- | --- | --- |
| M01 / normal backend driver | Driver WN and PU pool frames; live local tables/maps | Phase code borrows the active PU only | Preprocess establishes frames; Postprocess pops WNs, deletes local info/maps and pops PU pools. Preserve ordering and audit remaining DSL borrowers before reclamation. [driver](../osprey/be/be/driver.cxx#L2390), [local-info teardown](../osprey/common/com/ir_bread.cxx#L2052). |
| M02 / shared MP01 call | Local work vector and visited sets | Readable WNs and active ST/TY context; nothing escapes | C++ locals destruct on all ordinary return dispositions. No owned native nodes or maps. Correct heap-backed scratch is not an ownership defect. [comparator](../osprey/be/com/wn_compare.cxx#L38). |
| M03 / graph/facts/control/locality caller | Opaque handles and copied runtime vectors | PU; graph; sealed control snapshot; provider facts | Separate create/destroy pairs, NULL-safe deletion and documented borrowed inputs. Locality must retire before tensor facts and control snapshot; facts before graph. [graph](../osprey/be/vho/dsl_tensor_evolution.cxx#L163), [facts](../osprey/be/vho/dsl_tensor_analysis.cxx#L247), [locality](../osprey/be/vho/dsl_tensor_locality.cxx#L202), [snapshot](../osprey/be/com/dsl_tensor_control_snapshot.cxx#L137). |
| M04 / VHO candidate analyses | Per-site plan contexts; copied plan IR; local vectors | Upstream graph, facts, locality and earlier candidate IR | Fusion/layout/distributed/residency/tile/fetch/physical/runtime/feedback destructors release child contexts and owned IR before deleting handles. Build failures may leave owned partial state for Destroy. Ordinary Build failure is not a self-destroy promise. |
| M05 / optimization context and copied IR | Candidate/cost/plan/member vectors; selected tile/fetch/physical IR copies | PU/graph for the context; Get_IR results are borrowed from their parent | Context/IR destroy APIs own their vectors. Materialize replaces the old IR; callers must not keep old Get_IR pointers across it. [context](../osprey/be/vho/dsl_opt_plan.cxx#L402), [tile IR](../osprey/be/vho/dsl_tile_candidate.cxx#L312), [fetch IR](../osprey/be/vho/dsl_fetch_pipeline.cxx#L371). |
| M06 / GEMM orchestration | graph, facts, snapshot, locality, tile and fetch handles | Completed selected records copied to outputs | Normal and `goto done` refusals converge on reverse-dependency destruction at lines 5346-5351. The joint search also destroys its per-tile fetch analysis. No ordinary missing-delete defect found in these exits. [orchestration](../osprey/be/vho/dsl_lower.cxx#L5037). |
| M07 / accumulation planner/verifier | Numerical-plan object/segments; detached expected/candidate WNs | Active symbols and caller's actual tree | Planner rejects before allocation or deletes invalid completed state. Verifier deletes expected tree on match/mismatch; materializer deletes rejected candidate and transfers only successful output. [accumulation](../osprey/be/vho/dsl_accumulation_opt.cxx#L49). |
| M08 / generated device-PU driver frame | Device PU/local tables/map tab and native body under driver frames | Copied selected plans, global symbol/type IDs | Publishing occurs under a new program-boundary WN/PU frame after ordinary PUs. Device metadata/body must survive through writer use, then all borrowers must retire before frame release. [device construction](../osprey/be/vho/dsl_lower.cxx#L3585), [driver publication frame](../osprey/be/be/driver.cxx#L3813). |
| M09 / pending-kernel registry | Static vector, value-copied records, owned explanation/device snapshot/hierarchy state | Owner ST_IDX and other semantic IDs, not an analysis pointer | Survives PU exit intentionally. Staging/count/take/publication have no reviewed begin/end reset; program-boundary retention is OWN-03. [registry](../osprey/be/vho/dsl_lower.cxx#L4234). |
| M10 / REGION image service | Store and runtime-wrapper allocations | PU/WN pointers and shared string identities | Explicit per-PU discard and global reset delete wrappers, not borrowed WNs. Clone refusal uses discard. Ordinary driver/local-info teardown does not call either release API in the reviewed paths: OWN-02. [store](../osprey/common/ir_image/dsl_region_image.cxx#L55). |
| M11 / native builder program | Registry wrappers plus native PU/scope/map allocations | Process-global type/symbol/string tables; handles returned to bridge | Reset deletes wrapper registries but drops native PU roots without map/scope/PU teardown. Bridge initialization is once per process and Begin/Abort forward to this reset: OWN-01. [builder reset](../osprey/common/com/dsl_builder.cxx#L132), [construction](../osprey/common/com/dsl_builder.cxx#L3594), [bridge](../osprey/torch2whirl/python/native/open64_dsc_native_bridge.cxx#L84). |
| M12 / resident transaction driver | Result vectors, clone PU/map/scope state, cloner helper allocations | All participating PUs; global native/managed tables | Result_Delete destroys result vectors only. Clone success escapes through PU list; partial failure restores some logical state but is explicitly terminal. Heap sentinel allocations are not reclaimed by the driver's real pool pops: OWN-04. [clone](../osprey/be/com/dsl_pu_transaction.cxx#L177), [driver](../osprey/be/be/driver.cxx#L2980). |
| M13 / WOPT/image/process registries | WOPT semantic vector, copied external-source snapshot strings, copied domain names | Semantic IDs whose owner/reset epoch must remain valid | PREOPT resets semantic rows; whole-image reset advances external-source generation; domain reset deletes names. Capacity retention is distinct from orphaned objects. Full opcode/TCON/cache epoch review remains open. |
| M14 / immutable device context and telemetry | Unique context owner; copied immutable profile rows | VHO borrows context during driver invocation; feedback borrows profile | Driver clears borrowed global pointers before owner Reset; device plan snapshot copies values/strings. Telemetry profile destroy releases copied rows; analysis must die before its borrowed profile. [context owner](../osprey/common/targ_info/access/dsl_device_profile.h#L161), [snapshot](../osprey/be/com/dsl_gpu_plan.h#L61), [profile](../osprey/common/com/dsl_telemetry_profile.cxx#L137). |

Candidate-family destructor coverage in M04 is bounded to create/destroy,
materialization and selected Build-failure ownership, not every caller in every
workload. The core GEMM caller was followed through its actual cleanup label;
it is not evidence that all other callers invoke Destroy correctly.

## 5. Findings Requiring Disposition

### OWN-01: Builder reset invalidates handles without retiring native owners

Review priority: high for repeated export/service use. `Create_Minimal_PU`
uses `New_Scope(..., Malloc_Mem_Pool)`, allocates PU_Info and a map tab through
the sentinel, and links the PU into builder roots. `Reset_Program` clears those
roots and wrapper registries without traversing/freeing their native owners.
The real bridge initializes Open64 once, then forwards Begin/Abort; it supplies
no missing per-program teardown here. At least the malloc-backed native objects
therefore have no release in this reviewed repeated-program lifecycle. Native
WN reclamation is separately missing at that boundary. No byte-growth number
or runtime leak measurement is claimed.

Correction C2: introduce an explicit builder-program lifetime using existing
WN/scope/map cleanup and pool protocols; release wrappers/borrows first, native
maps/scopes/PU ownership next, then backing storage. Clear or restore active
Current_* roots consistently. Do not delete shared global ST/TY/string tables
merely because a program ends. Review those tables' separate epoch/cache policy.

### OWN-02: REGION runtime borrows are not retired at normal PU teardown

Review priority: high for borrow validity. A REGION store owns wrappers holding
borrowed PU/WN pointers. `Discard_PU_Store` can retire one store while the PU is
live. Reviewed normal `Postprocess_PU`/`Free_Local_Info` free the native data
without that call; `DSL_IR_Image_Reset` also does not retire REGION stores.
For stores still registered at these boundaries, wrappers outlive their
referents. A heap versus pool conversion would not repair this ordering.
This does not assert every PU has a store or that a dangling pointer is always
dereferenced; it identifies the missing retirement edge.

Correction C1, recommended first: reuse the existing per-PU discard operation
at the authoritative ordinary-PU teardown boundary before native reclamation.
Review all local-info consumers before selecting the exact hook; driver
Postprocess currently pops WNs before Free_Local_Info. Do not globally reset
all stores while another resident checkpoint PU still owns a live store.
Program-resident/checkpoint teardown needs its own corresponding final boundary.

### OWN-03: Selected-plan handoff has no program reset boundary

Review priority: medium; repeated-program/session risk. The static pending
kernel vector appends and exposes count/take; Take copies, not erases. Program
publication reads it, but no reset was found in the reviewed owner/call paths.
Its owned strings/records remain reachable, so this is not simply an unreachable
heap leak. The problem is absent per-program retirement/identity: repeated use
could retain old entries and ST_IDX values from a previous program. No such
multi-invocation failure has been reproduced; the one-shot command path alone
does not establish that repeated backend entry is supported.

Correction C3: driver-owned begin/end/abort reset or an explicit per-program
owner for this handoff. Keep copies alive across PU exit; retire after all
consumers finish. Bind semantic IDs to program identity, not just a GPU profile
stamp. Never clear on the first Take or first PU completion.

### OWN-04: Clone lifetime contract and allocation source are disconnected

Review priority: medium/high before reusable service use. The public clone
contract says the caller retains its pool until all PUs are written, and the
driver does hold real WN/PU frames. Implementation passes the malloc sentinel
for both IPO_CLONE pool arguments and PU_Info allocation. IPO_SYMTAB creates
helper state and local scopes from its supplied pool; IPO_CLONE has no explicit
helper destruction in this reviewed path. Result_Delete only frees result
vectors. Pop of the driver's unrelated pools cannot reclaim these allocations.
The current one-shot checkpoint process can retain such storage until exit;
this is not evidence of invalid successful output. It is a missing explicit
reclamation contract before claiming reusable in-process compilation.

Correction C4: bind native clone allocation to a reviewed driver-owned,
program-lifetime real pool and document output versus temporary ownership.
Do not use a function-local scratch pool for escaping clone scopes/maps.
Do not add a naive `delete clone.Get_sym()`: the legacy IPO_SYMTAB destructor
hardcodes malloc-backed deletion of its hash helper, while New_Symtab uses the
same supplied pool for retained scope tables. Reconcile that boundary first.
Existing failure after first allocation is terminal, not a complete rollback;
memory reclamation alone cannot make it retryable or undo global table changes.

### CAL-01: Allocating a map tab does not prove its backing maps accept a sentinel

Review priority: correctness prerequisite for C2/C4. MEM_POOL_Alloc/Realloc
explicitly support `Malloc_Mem_Pool`, and New_Scope/Delete_Scope preserve their
recorded allocator. They are not categorically invalid uses of that sentinel.
However, `WN_MAP_realloc_array` directly reads the backing pool's `bz` field
after allocation, so that map-growth path needs a real initialized pool.
WN_MAP_TAB_Create records its supplied pool for reserved maps; successful
construction alone does not prove later reserved-map growth safe. Builder
construction and clone construction supply the sentinel. IPO_CLONE additionally
creates/parentizes a map under `#ifndef _LEGO_CLONER`; compiled configuration
therefore changes the immediate trigger.

The MP01 fixture's direct map use already demonstrated the precondition class.
This audit did not reproduce a new production crash and did not find the same
direct sentinel-map allocation in the inspected VHO candidate-analysis lane.
Review each actual map provider/consumer, not every occurrence of the word
malloc. Prefer correct pool loans at DSL owner boundaries; broad changes to
traditional WN_MAP behavior require separate compatibility review.

### CNF-01: PU analysis cleanup is mostly explicit, but not pool-integrated

Review priority: conformance/maintainability, not an identified ordinary-return
leak in the core GEMM chain. The reviewed Destroy methods cascade to owned child
contexts and IR; `goto done` releases the core chain in dependency order. Local
MP01 containers also destruct correctly. These remain correct examples even
before a pool migration. New/vector allocation exceptions are generally not
converted to recoverable FALSE and are not covered by these normal-return claims.

Correction C5: first make phase ownership and borrowed-view invalidation explicit
and test the common chain. For any approved pool pilot, use existing
`CXX_MEM_POOL`/`MEM_POOL_Popper`, pool-aware allocation and `mempool_allocator`
with an explicit real pool. Moving just the outer handle to CXX_NEW leaves
default STL buffers heap-backed; popping its storage without destroying those
containers creates a new leak. Do not change WN_mem_pool_ptr or the default
allocator globally to force an analysis arena onto unrelated native data.

## 6. Heap-Allocated PU, Map and Scope Source Traces

These are compiler-process objects, not CUDA device allocations. `PU_Info`
(a procedure's resident compiler descriptor) is also distinct from `PU`, the
entry in the global Pu_Table. The latter's identity policy must not be confused
with reclamation of a per-program PU_Info/map/local-scope object.

### 6.1 Why the sentinel-backed allocations are heap allocations

At [memory.c line 1313](../osprey/common/util/memory.c#L1313),
MEM_POOL_Alloc_P explicitly dispatches `pool == Malloc_Mem_Pool` to
`malloc(size)`. CXX_NEW's allocation operator also delegates to MEM_POOL_Alloc_P
in [cxx_memory.cxx](../osprey/common/util/cxx_memory.cxx#L149).
Thus spelling an allocation TYPE_MEM_POOL_ALLOC or CXX_NEW does not mean a
real arena/frame owns its storage. Conversely, this sentinel is a supported
allocator for APIs whose implementation honors that contract.

### 6.2 Native builder: one program's allocation-to-reset chain

| Object | Exact allocating path | Where ownership is recorded | Reviewed release gap |
| --- | --- | --- | --- |
| PU_Info descriptor | `DSL_Builder_Create_Minimal_PU`, [dsl_builder.cxx:3600](../osprey/common/com/dsl_builder.cxx#L3600): `TYPE_MEM_POOL_ALLOC(PU_Info, Malloc_Mem_Pool)` | Builder PU root/last links at 3623-3627; interface wrapper borrows it at 3635 | Reset at 142-145 drops the builder roots without traversing/freeing those descriptors. Deleting interface wrappers does not delete their raw PU pointers. |
| WN map tab | [dsl_builder.cxx:3605](../osprey/common/com/dsl_builder.cxx#L3605): `WN_MAP_TAB_Create(Malloc_Mem_Pool)` -> [wn_map.cxx:135](../osprey/common/com/wn_map.cxx#L135) allocates the tab from its argument | Current_Map_Tab and PU_Info_maptab; `_free_list_pool` and reserved-map backing pools retain the sentinel | Reset contains no WN_MAP_TAB_Delete. That existing delete API at wn_map.cxx:183 releases used maps, free lists and the tab with their recorded allocators. |
| Local symbol tables | [dsl_builder.cxx:3597](../osprey/common/com/dsl_builder.cxx#L3597): `New_Scope(Current_scope, Malloc_Mem_Pool, TRUE)` -> [symtab.cxx:4679](../osprey/common/com/symtab.cxx#L4679) allocates ST_TAB/INITO_TAB/ST_ATTR_TAB, plus LABEL_TAB/PREG_TAB at 4693-4694 for local scope | Scope_tab[level] retains the table pointers and pool at 4705-4706 | Reset does not restore each saved local scope and call Delete_Scope. The existing matching destructor service is symtab.cxx:4712, using scope.pool. |
| Saved local scope and SAVED_SCOPE wrapper | [dsl_builder.cxx:3629](../osprey/common/com/dsl_builder.cxx#L3629) invokes Save_Local_Symtab -> [pu_info.cxx:414](../osprey/common/com/pu_info.cxx#L414) allocates a SCOPE copy and at 417 a SAVED_SCOPE wrapper using the active scope's pool, also the sentinel here | PU_Info_symtab_ptr is set at pu_info.cxx:420; the SCOPE copy shares the underlying table pointers, it does not deep-copy those tables | Dropping PU roots also drops the managed route to these saved descriptors. Delete_Scope releases the tables, not these two saved-context allocations; a proposed owner must account for both without double-destroying shared table objects. |

The reset body is [dsl_builder.cxx:132](../osprey/common/com/dsl_builder.cxx#L132).
It does delete builder-owned state/interface/source-identity/call wrappers,
clears their vectors, resets managed images/REGION wrappers and reinitializes
DST state. Those operations are not native map/scope/PU_Info release.

The real caller is not just a test: [bridge initialization at line 84](../osprey/torch2whirl/python/native/open64_dsc_native_bridge.cxx#L84)
initializes the Open64 context once. [Begin/Abort at 517/524](../osprey/torch2whirl/python/native/open64_dsc_native_bridge.cxx#L517)
forward to DSL_Builder_Begin_Program/Abort_Program, which both call Reset_Program
at builder lines 3523/3533. This is why repeated in-process export matters.

Precision of the finding: some objects may remain reachable through the old
Current_Map_Tab, Current_pu or Scope_tab slot until those are overwritten.
There is no audited retirement at the reset boundary; do not assert that every
allocation instantly becomes unreachable there. External handles becoming
invalid is not equivalent to releasing their native owners. Global Pu_Table,
ST/TY/string table growth is a separate retention policy, not included in an
invented per-program leak-byte total.

### 6.3 Shared PU cloning: escaping output versus scratch

| Object | Exact source path | Lifetime consequence |
| --- | --- | --- |
| Cloner context / IPO_SYMTAB helper | [dsl_pu_transaction.cxx:212](../osprey/be/com/dsl_pu_transaction.cxx#L212) supplies the sentinel for both pool arguments. [clone.h:418](../osprey/be/com/clone.h#L418) allocates IPO_SYMTAB from `m`; its constructor allocates the hash helper at 261 | Stack destruction of IPO_CLONE is not a release of these pointer-owned helpers; no corresponding helper deletion is present in the reviewed DSL path. |
| Cloned local scope and tables | [clone.cxx:660](../osprey/be/com/clone.cxx#L660) allocates a SCOPE array using the supplied pool; New_Scope at 679 allocates local tables using that same pool | The retained clone scope cannot use function-local scratch lifetime. [dsl_pu_transaction.cxx:228](../osprey/be/com/dsl_pu_transaction.cxx#L228) installs it and Save_Local_Symtab at 239 creates saved scope descriptors. |
| Cloned map tab | [clone.cxx:477](../osprey/be/com/clone.cxx#L477) calls WN_MAP_TAB_Create(_mem), where `_mem` is the sentinel map_pool argument | A heap-backed map tab escapes through the returned PU. The non-LEGO parent-map growth path at 483-485 additionally needs the map-pool precondition reviewed under CAL-01. |
| Cloned PU_Info | [dsl_pu_transaction.cxx:217](../osprey/be/com/dsl_pu_transaction.cxx#L217): `CXX_NEW(PU_Info, Malloc_Mem_Pool)` | Success links it into the source PU list at 269-270 and returns it at 274. It must stay alive through all clone consumers and output, not die with the local cloner object. |

On clone validation failure, [lines 259-266](../osprey/be/com/dsl_pu_transaction.cxx#L259)
discard the clone REGION store, restore a managed-image savepoint when possible,
and restore the source scope/context. They do not delete the clone's native
PU_Info/map/scope allocations. The declared contract makes this failure
terminal; this is not a claim that the implementation promised full rollback.

At the actual checkpoint caller, [driver.cxx:2983](../osprey/be/be/driver.cxx#L2983)
pushes real PU pools, retains all PUs through writing, and [3071-3073](../osprey/be/be/driver.cxx#L3071)
pops those pools and the WN frame. Sentinel-backed allocations are not members
of those real pool frames. [Result_Delete at 1263](../osprey/be/com/dsl_pu_transaction.cxx#L1263)
deletes only the result's ST-ID/value-map vectors, not the native program.
These facts motivate C4's program-lifetime allocation contract review, not an
unreviewed per-return delete or short-lived arena substitution.

### 6.4 Existing normal-PU teardown is the contrasting case

[Free_Local_Info at ir_bread.cxx:2052](../osprey/common/com/ir_bread.cxx#L2052)
calls Delete_Scope and WN_MAP_TAB_Delete and clears PU_Info_maptab. Normal
[Postprocess_PU](../osprey/be/be/driver.cxx#L2823) invokes that service and releases
the driver-owned PU frames. It illustrates allocator-independent ownership
cleanup. It is not automatically a reusable whole-program destructor: the
caller must activate the correct saved scope, retire other borrowers, account
for saved-scope/PU_Info ownership and preserve every still-live resident PU.

## 7. Review Decisions and Proposed Order

These are proposals, not approval or implementation tasks already completed.

| Decision | Recommendation and boundary | Contrasting acceptance case |
| --- | --- | --- |
| D1 / C1 | First close the ordinary-PU REGION retirement edge using existing image-service release, then cover program-resident teardown separately | Two resident PUs: retiring one must not invalidate the other's REGION handles; terminal output still sees both until its final consumer. |
| D2 / C2 + CAL-01 | Give builder program storage an accountable begin/abort/end owner; retain process-global identity state separately | Multiple exports and aborted exports in one initialized bridge; later programs cannot use old handles, and previous accepted artifacts remain independently reopenable. |
| D3 / C3 | Keep program handoff value copies, but add explicit driver-controlled retirement and program identity | Same GPU profile across two programs must not revive old ST_IDX or old selected plans; multiple PUs in one program still accumulate correctly. |
| D4 / C4 + CAL-01 | Preserve terminal checkpoint semantics initially; bind real program-lifetime native storage only after cloner destructor/escape review | Clone remains valid after clone helper returns and through writer completion. Injected commit-stage failure must not be treated as a safe retry merely because storage is freed. |
| D5 / C5 | A narrowly scoped PU-analysis owner/pool pilot follows lifetime fixes; preserve valid bounded heap scratch when justified | Partial Build failure and copied-record export both clean up correctly; exported native WNs must not be allocated in the transient analysis arena. |

Reuse existing cleanup/allocation APIs at their owning abstraction. No new
generic allocator framework, phase, target hook, persisted owner field, vtable,
binary layout or independent per-operator cleanup algorithm is proposed.
Ordinary PU ownership, program-resident ownership and process identity remain
separate even where they use the same allocation API.

## 8. Validation Required After Approval

| Obligation | Required evidence / what existing reports summarize |
| --- | --- |
| Ownership | Creator, owner, borrowers, transfer point, expiry event, release operation and source location. Test outstanding borrows before release; do not probe freed pointers to prove they are invalid. |
| Failure cleanup | Failure after each resource-acquisition boundary, rejected inputs, partial Build and rollback where actually supported. Distinguish normal refusal, allocation failure and process-terminal failure. |
| Repetition | Many same-shape invocations after warm-up, varying-size PUs, PU turnover, begin/abort/begin, multiple programs on one device and multiple live PUs in one program. Report iteration counts. |
| Pool protocol | Real pool initialized/pushed before use; borrowers do not pop it; owned nontrivial containers destruct before pop/delete; WN/map/scope lifetimes agree. Exercise relevant _LEGO_CLONER and non-LEGO map paths when affected. |
| Reclamation metrics | Live-owned object counts and allocator/pool accounting at the correct boundary. Separate intentionally retained table/vector capacity and cache high-water behavior from orphaned allocations. RSS alone is not a pass/fail leak oracle. |
| Semantics | Same-scope before/after .B/.T and raw diffs for any changed transformation path; successful read-only cleanup cases retain expected empty semantic diffs. Preserve numerical, source-position, trace and artifact contracts. |
| Native components | For coding changes, build/link be.so, wopt.so, ipl.so and lno.so and exercise affected real call paths; a standalone allocation fixture is insufficient. Reuse unchanged complete receipts where appropriate. |
| Diagnostics | Sanitizer/leak/pool configuration and limitations, old/new owner source paths, refusal reason, repeated-run census and retained evidence. Derive summaries from existing conventions; no new production .t schema is allocated here. |

## 9. Coverage Still Open

Complete the remaining ownership graph before closing MP-MEM1: reduction,
Softmax/normalization contracts and request/JIT binding caches; all callers of
the nine candidate factories rather than their destructor family alone; full
builder global ST/TY/TCON/string reclamation policy and opcode registry epochs;
all resident-program/checkpoint callbacks and downstream external-source clients;
fatal/exception policy, concurrent/reentrant use and non-LEGO clone consumers.
Irreducibly domain-specific FHE implementations and CG internals are not part
of this bounded audit. Shared APIs remain classified by their generic contract.

Only an ownership ledger and focused source findings are complete in this wave.
No claim is made that existing compiler memory use is leak-free, that all
lifetimes have been dynamically verified, or that GPU runtime storage changed.

## 10. Change Compliance

The only changes are this report, its structured source/ownership index and
the main implementation-plan status. All applicable root guidance was read;
the torch2whirl guide was also read before following the native bridge caller.
No source/header/function, build, dependency, option, trace schema or WHIRL
representation is modified. C++ naming/comment requirements and native build/
mapped-transform tests are not applicable to these documentation-only changes.
File-by-file review:

| File | Compliance disposition |
| --- | --- |
| This Markdown audit | Allocator-independent invariant, scoped static evidence, exact heap allocation/release traces, shared/differing attributes and proposals separated from approval; source links and bounded claims reviewed. |
| Companion JSON index | Same baseline and IDs; 14 ownership families, six findings and five proposed corrections; whole-file hashes pin identity while 76 ranges delimit the 47 inspected source files. Compiler/source bytes are unchanged. |
| Main implementation plan | Records only MP-MEM1-A progress and remaining review/coverage; keeps MP-MEM1, MP-MEM2 and MP-MEM3 open and preserves the separate H20 queue. |

Validate source paths/ranges/hashes, ledger/finding IDs, local document links,
ASCII/no-added-tabs and git diff --check before commit. No expensive producer
or component rebuild is justified merely to record this source audit.
