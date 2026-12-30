# DSL PU Storage Ownership v0.1

Status: bounded C2/C4 implementation and focused native verification complete,
following the user's explicit approval
to correct the builder and cloner with real pool push/pop ownership. The static
[MP-MEM1 audit](AI-COMPILER-DSL-MEMORY-OWNERSHIP-AUDIT-v0.1.md) remains a frozen
baseline, not a statement that the corrected source still has identical hashes.

## Ownership Contract

Ownership/borrow validity is allocator-independent. Reuse Open64's pool and
scope/map destruction services; do not introduce another allocator, optimizer,
PU traversal policy, target interface, option or persisted owner field.

`PU_INFO_STORAGE` is a small policy-free native metadata owner. Its declaration
is in common/com/pu_info_storage.h; implementation uses existing pu_info.cxx,
so there is no new library/source-list dependency. A real initialized/pushed
pool holds local tables, saved scopes, map tabs, PU_Info and tracking records.
The caller explicitly begins the frame and keeps it live through all output.
The class is noncopyable and its idempotent Release/destructor retires adopted
metadata before popping/deleting its own pool. It never owns global ST/TY/string
tables or the WN pool and does not select or analyze another PU.

The WHIRL writer uses PU_Info subsection unions for output sizes and also uses
the map-tab field for output numbering. Therefore ownership records retain
independent copies of the original SCOPE and map pointer. Cleanup must not
recover pointers from an already-written PU_Info. Native PU_Info layout,
subsections, binary format and writer behavior remain unchanged.

Adoption records are native runtime data, not image rows. They must refer to
local scope tables allocated from this owner's pool and cannot be adopted
twice. Optional retirement callbacks retire borrowed REGION wrappers. Optional
source-list links let clone release remove its inserted PU while its source
anchor is still live. Callers must retire other borrows and release clones
before destroying a borrowed source program. Arbitrary external list rewrites
or continuing after commit-stage failure are not made safe by this API.

## Two Callers

| Caller | Owner and lifetime | Cleanup/escape boundary |
| --- | --- | --- |
| DSL builder | Lazy builder-program metadata frame plus a separate builder WN frame | Begin/abort/replacement retire registries and REGION borrows, release adopted map/scope metadata, then pop the WN frame. Existing builder APIs remain unchanged. Successful mapped output does not implicitly end the program. |
| DSL PU transaction | Explicit caller-provided PU_INFO_STORAGE; ordinary source PU storage stays caller-owned | Clone/Apply require an active owner. Cloned scopes/maps/PU_Info use its real pool and are adopted before managed-image validation. The driver releases after all PUs are written and before its surrounding source/WN frames end. |

Refactor Delete_Scope to expose its existing table-destruction mechanism over
an explicit SCOPE reference. The original level-based API delegates to it.
This avoids activating another PU during cleanup and avoids a second copy of
the table-destruction algorithm.

IPO_CLONE's existing constructor couples helper and retained local-table
allocation. This bounded correction places both in the program metadata frame;
it deliberately does not pop a short-lived helper arena under escaping scopes
or invoke the legacy IPO_SYMTAB destructor's hard-coded malloc deletion.
Its pool-backed helper/hash nodes need no external-resource destruction; scope
table destructors and map cleanup still run before bulk reclamation. Separating
that temporary storage more finely is not required for bounded program release.

## Failure and Compatibility

Reject a missing/inactive clone owner before native allocation. Existing
source/managed-image preflight remains unchanged. Adopted partial clone metadata
can be reclaimed by its owner after borrowers are retired; this does not undo
global table changes or convert the existing terminal commit failure into
retryable rollback. Normal source refusals remain read-only.

Builder replacement invalidates old program handles exactly as before. WN
frames must be properly nested: callers finish any nested native work before
Begin/Abort ends the builder frame. Process-global identity/cache retention is
separate from program metadata and is not claimed to become bounded here.

The transaction's internal C++ source interface gains an explicit storage-owner
argument; all in-tree direct callers are updated. No public Python/builder API,
native image ABI or GPU/runtime ABI is changed. Frontend builder symbols must
not enter be.so; common metadata ownership is linked through existing services.

## Required Verification

- Repeated builder begin/create/abort and replacement, including multiple PUs.
- Reserved-map growth on real pools, zero owned count/inactive frame after
  release, and rejected inactive/duplicate clone requests.
- Clone remains valid after Clone_Active returns and through output; writing
  overwrites native bookkeeping before owner release, so the test must exercise
  actual parent-process output, not only a child snapshot.
- Preserve primitive/composed/mapped clone contract cases and independently
  reopen artifacts with ir_b2a -st -src; retain before/after dumps and raw diffs.
- Build/link be.so, wopt.so, ipl.so and lno.so; inspect dependency/defined and
  undefined symbols and run affected real call paths.
- Preserve numerical, trace and artifact conventions. Allocation/pool proof is
  not whole-compiler leak certification, full IPA qualification or GPU testing.

## Compliance Checklist

Before edits: native ownership is common/com policy-free data management;
selection and program lifetime stay with caller/driver. Use C++98-compatible
noncopyable ownership, ALL_CAPS class/record names, underscore private members,
contract comments on new/modified functions and architectural headers. New
code is ASCII/spaces; Make recipe tabs are the only permitted added tabs.
No image/operator/level/type/map encoding changes or library dependencies are
needed. Retain real-call/output evidence, review every changed file, run focused
tests and all four component links, then commit only this correction.

## Verification Results

Configuration: Linux x86_64 host in an offline amd64 Docker container;
RISCV64 target, `lp64d`/`rv64gc`, GNU C++98. This is a compiler-storage test,
not an NVIDIA code-generation or GPU-performance qualification.

| Lane | Evidence and result |
| --- | --- |
| Repeated native builder/clone | 16 cycles, two builder PUs and one cloned PU per cycle; alternate replacement/abort, real reserved-map growth, live clone after helper return, inactive/foreign/duplicate ownership refusal, explicit release and owner reuse. Pass. |
| Output lifetime | Eight before/after pairs: child before snapshot preserves the parent; parent writes the after image, then releases clones and builder storage. Writer field reuse is explicitly observed. All 16 images independently reopen with `ir_b2a -st -src`; all eight raw diffs are empty. |
| Scoped reclamation | Repeat the 16 cycles with `PURIFY_MEMPOOLS=ON-TRACE` and `MALLOC_CHECK_=3`. The trace accounts for 656 builder-metadata and 384 clone-metadata allocation/reallocation events; every tracked allocation is freed, with zero outstanding in either corrected pool. This is not a whole-compiler leak assertion. |
| Existing builder lanes | DST repeated lifecycle and structured REGION lanes pass. The broader combined suite remains baseline-red on unsealed admission, mapped-output gatekeeping and checksum-free references; its messages are unchanged. Separate multi-PU finalization also fails with the pre-change builder objects. No admission checks were weakened to hide these failures. |
| Existing clone lanes | Primitive and composed Apply pass. A mapped checkpoint writes three PUs; mapped cloning writes four. Each output independently reopens. Retain baseline/current raw diffs: source positions/identity lines move with test edits; an additional empty global BLOCK descriptor during mapped reload also occurs in the pre-change baseline. This is not eight-pair no-op evidence above. |
| Shared robustness regression | MP01's 18 cases pass, including four real LNO matcher cases and the real VHO selected-body verifier. Its read-only mapped comparison diff remains empty. |
| Other shared builder consumers | The existing CKKS grouped expansion, REGION and runtime-projected-call script passes with three mapped reopens. The six-case/four-artifact CKKS2C private-output checkpoint publication fixture also passes. These are functional ownership/publication regressions, not cryptographic or GPU performance claims. |
| Component integration | Build/link `be.so`, `wopt.so`, `ipl.so`, `lno.so` through their normal Make entries. Record ELF/defined/undefined symbols. No `DSL_Builder_*` symbols or new library dependencies enter be.so. A real backend run with `LD_BIND_NOW=1` loads all four, runs PREOPT/LNO on the lifecycle output and independently reopens its `.N` output. Rebuild/link `lw_inline` as another be.so consumer; its eager-binding smoke succeeds and its `.I` output reopens. IPL loading is not full IPA qualification. |

The owner cleanup sequence is explicit: retire dependent wrappers/borrows,
unlink clone insertions while source anchors are live, invalidate matching
active aliases, delete maps and local tables from saved identities, then pop
and delete the metadata frame. End the enclosing WN/source frames only after
that sequence. Test reports start with `# What it summarizes:`; compact
`storage.t` rows record cycles and the terminal result. No production trace
schema, optimization option, numerical acceptance policy or decision changes.

Reproduce focused tests after the four component builds:

```sh
make -j4 -C /build/obj/osprey/targdir/ir_tools dsl_pu_storage_contract_test dsl_pu_transaction_contract_test dsl_builder_contract_test
python3 /build/source/osprey/be/com/tests/run_dsl_pu_storage_contract.py --build-dir /build/obj --output-dir /evidence/fresh-storage-run
```

The output directory must not exist. The runner retains commands, logs,
images, independent dumps, raw diffs, pool diagnostics, reports and a hashed
receipt. Build commands, all four components and source snapshots are retained
alongside these in the immutable `ai-optimization/memory/mp-mem2` review family.

## File-by-File Compliance

Each row was reviewed for scope, comments, ownership, compatibility, ASCII/
spaces and applicable verification, not just automated formatting.

| File | Review result |
| --- | --- |
| `common/com/pu_info_storage.h` | Policy-free noncopyable runtime owner, documented borrows/failure boundaries, inline trivial methods, no persisted fields. |
| `common/com/pu_info.cxx` | Existing component supplies the implementation; saved cleanup identities, real pool protocol, no writer/layout changes. |
| `common/com/symtab_utils.h` | Explicit-scope destructor declaration documents live caller frame; existing level-based API retained. |
| `common/com/symtab.cxx` | One destruction mechanism; level-based API delegates without selecting another PU. Updated function contracts. |
| `common/com/dsl_builder.h` | Existing public API unchanged; program lifetime, borrow invalidation and nested-frame preconditions explicit. |
| `common/com/dsl_builder.cxx` | Architectural/function comments reflect lazy metadata/WN ownership, registry-first retirement and native failure semantics. |
| `be/com/dsl_pu_transaction.h` | Internal C++ owner parameter and output/source lifetime contract explicit. Consumers must rebuild; image/Python/runtime ABIs unchanged. |
| `be/com/dsl_pu_transaction.cxx` | Reuses IPO_CLONE with real owner pools, registers cleanup before managed validation; terminal failure remains terminal. |
| `be/be/driver.cxx` | Program checkpoint owns clones through output and retires wrappers before pool teardown; restores caller globals before ending source frames. |
| `common/com/tests/dsl_builder_contract_test.cxx` | Target ABI initialization/comment only; no weakened assertions. Baseline-red results retained. |
| `be/com/tests/dsl_pu_transaction_contract_test.cxx` | Real configured-target, clone/Apply and mapped paths use explicit owner; output consumes writer bookkeeping before release. |
| `be/com/tests/dsl_pu_storage_contract_test.cxx` | Architectural header/function contracts, real builder/source positions, exact clone admission, scoped refusal/reuse and native output tests; no mocked ownership. |
| `be/com/tests/run_dsl_pu_storage_contract.py` | Fresh-output requirement, compact trace checks, raw differences and scoped pool accounting; failed runs cannot claim success. |
| `ir_tools/Makefile.gbase` | Linux-only fork fixture uses existing builder/backend linkage, no new component/library. Added tabs are Make recipe syntax only. |
| `doc/WHIRL-DSL-INFRASTRUCTURE.md` | Cross-reference the runtime storage contract without changing image semantics. |
| `doc/AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md` | Bounded approved C2/C4 checklist; broader MP-MEM1/2/3 and C1/C3/C5 remain open. |
| `doc/AI-COMPILER-DSL-PU-STORAGE-DESIGN-v0.1.md` | Ownership, compatibility, evidence, known failures and qualification limits stated. Paths above are relative to `osprey/` except `doc/`. |

Remaining qualifications: b2w/Darwin/other-target builds, Python bridge and
service stress, fatal/exception/reentrant recovery, normal-backend REGION
teardown, program callback handoff and global-cache epochs, finer IPO_CLONE
scratch separation, full IPA and whole-compiler leak certification. The
driver's specialization policy/plugin integration is not certified merely by
the native Clone/Apply fixtures or the ordinary PREOPT/LNO smoke. C2/C4 do not
close H20 retargeting gates, change numerical behavior or remove its BF16 bypass.
