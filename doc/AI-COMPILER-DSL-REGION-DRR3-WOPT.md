# DRR3 full-WOPT runtime handle identity

Base: `f981efed80`. This slice repairs active-PU optimization of the existing
runtime projection ABI. It does not close joint FHE acceptance or change legacy
producer defaults, numerical contracts or any persisted layout/version.

## Pre-implementation rationale

The existing runtime projection rows identify a physical non-preg ST and TY,
separately from the source tensor identity. Projected input PARMs must load that
slot; output PARMs must address it. A preg requires an additional offset that
these rows cannot represent. The governing invariant is therefore the existing
physical-slot identity contract, not CNN spelling, target or optimization level.

The three-PU two-result/pass-through fixture reproduces the frozen CNN failure.
The phase trace retains the projected ST through input SSA and expression PRE,
then local RVI replaces it with a preg. Value-number FRE can independently
replace a projected load with the preg that defines its value, after expression
PRE. The two mechanisms must consume the same representation constraint. Disabling
one globally is neither sufficient nor the intended implementation.

Reuse the existing WOPT AUX no-register admission (shared by local RVI, load
PRE and store PRE) and the owning FRE candidate service. Exclude a complete
value-number class when one of its occurrences requires the projected storage
identity. Query only the active owner's persisted runtime handle records. Preserve their storage identity
without fabricating volatility, escape/alias facts, emitter stores or a new
persistent field. Ordinary pointers, tensor source evidence, unrelated calls
and rows belonging only to another PU with a coincident local ST index are
contrasting cases: a resident symbol acquires the constraint only through its
own active owner's projection, never merely by type, name or foreign index. A represented call with
no runtime projection remains on its established path.

This is preservation during existing optimizer invocations, not a new analysis
or profitability pass. It inherits the driver-selected optimization level and
PU/REGION scope; it never activates peers. The query borrows existing immutable
rows, owns no storage and performs no mutation. PREOPT and mainopt share it.
Keep the existing strict verifiers and old-image contracts unchanged.

## Compliance checklist

- [x] Read actual root/frontend instructions, applicable skills and normative
  test/retention policies in full; review current DRR3 boundary and retained
  WHIRL mapping/symbol semantics (original PDF not reauthenticated).
- [x] Reproduce baseline and identify first divergent optimizer stage.
- [x] Keep .B records/layouts/versions/ELF/opcodes and legacy defaults unchanged.
- [x] Reuse owning optimizer services, preserve PU scope and numerical behavior.
- [x] Review function contracts, naming, spaces, inline methods and pool lifetime
  for every new/modified file; no new dependency or unreviewed allocation.
- [x] Validate native/legacy full-WOPT and post-LNO, O0–O3, multiple result and
  pass-through flow, owner turnover, malformed/refusal and ordinary controls.
- [x] Retain immediate mapped before/after optimizer boundaries, separate reader
  traces, raw diffs, authenticated old-input/old-reader comparisons and failures.
- [x] Rebuild/link be/be.so, wopt.so, ipl.so, lno.so and lw_inline; check symbols,
  dependencies and applicable actual load/call paths.
- [x] Complete exact-file compliance review, hygiene, immutable promotion and
  final-path reopen/replay; commit locally, no push or PR.

## Root-cause isolation and repair boundary

The minimal failure has two independent substitutions. Register/PRE admission
must retain the projected ST. Value-number FRE must also retain it when the
same pointer value has both a captured-preg occurrence and a projected-slot
occurrence. Its existing `_is_vnfre_candidate()` is the complete-class admission
point. Excluding only one occurrence during collection is insufficient because
candidate discovery recomputes eligibility from the remaining worklist.

Temporary input/main, output-rehash and bitwise-DCE copy-propagation guards did
not close the FRE path. After the two admission repairs, removing those guards
still passes both the small fixture and frozen CNN with default, copy-disabled,
register/PRE-disabled and simplifier-disabled options. The guards and diagnostics
are excluded from production and retained as investigation evidence. Existing
copy propagation and simplification continue to run under their usual controls.

The query copies one existing row at a time to stack storage. It performs no
allocation or caching and does not extend a row, WN or pool lifetime. Only
nonpersistent AUX admission changes. The measured CODEREP/STMTREP layout guards
remain unchanged. Keeping the entire constrained value class may forgo a FRE
opportunity; no performance improvement or absence of compile-cost impact is
claimed by this correctness repair.

The checkpoint shared object is a Linux test fixture, built explicitly by
`make -C <build>/osprey/targdir/ir_tools dsl_wopt_checkpoint.so`. It interposes
the existing C entry `Perform_Global_Optimization`, resolves the unchanged real
function from the loaded `wopt.so`, and delegates exactly once. Child writers
publish before/after images of one already resident PU. There is no production
checkpoint option, test runtime dependency, foreign-PU traversal or alternate
optimizer. Its entry spelling is an intentional existing-ABI naming exception.

The protocol is:

```sh
python3 osprey/be/opt/tests/dsl_wopt_runtime_handle_test.py <fresh-output> \
  --build-root <build> --previous-receipt <authenticated-DRR3-receipt>
python3 osprey/torch2whirl/python/tests/drr2_driver_test.py <fresh-driver-output> \
  --build-root <build> --full-wopt
```

The first protocol records 16 three-PU full-WOPT option/level vectors and four
single-PU immediate optimizer-boundary pairs, including source/formal/result
flow and direct admission probes. Snapshot publication failures refuse before
the optimizer runs and preserve accepted images. The second protocol uses the
actual source frontend and driver, without the test interposer. Source lowering
and default construction mode are unchanged.

## Validation scope and remaining gates

The accepted environment remains the pinned Linux amd64 compiler image
`sha256:b18b7676ae388026312993b0a299c4ca6ca36999444f337f6826ea5ff1e8f577`,
with the existing X8664/n64 frontend scaffold. The ELF machine-10 placeholder
does not establish MIPS or hardware qualification. Runtime execution, encrypted
execution, GPU correctness and timing remain unqualified.

The separate joint FHE conversion/materialization/publication gate and producer
default switch remain open under DRR3. The conservative impact selector still
requests full FHE certification for shared optimizer files; this focused identity
repair does not waive that gate. The prior broad builder-fixture unsealed-entry
failure and standalone syntax-helper `PU_INFO_STORAGE` link gap remain recorded
in the original callable receipt; neither is represented as a fresh passing
whole-suite result here.

Failed baselines, option probes, excluded diagnostics/guards, checkpoint setup
attempts and the transient test/relink overlap are retained. Accepted regression
runs use a completed, fixed component set. Ordinary copy propagation and
simplifier controls remain unchanged; every .B schema and verifier file is
unchanged from the base.

## Accepted validation

| Boundary | Result |
| --- | --- |
| Actual source driver | 16 full-WOPT and 16 post-LNO vectors: FX/callable × native/legacy × O0–O3; all emitted images reopen |
| Focused full WOPT | 16 three-PU vectors spanning O0–O3, default, FRE disabled, register/PRE disabled and simplifiers disabled |
| Immediate optimizer snapshots | Four single-PU before/after pairs at O2/O3 with WHIRL simplification on/off; independent current/prior-reader dumps agree |
| Admission and ownership | 90 query checks in successful runs; normal three-PU driver turnover checks four/six/four owned rows, source-ST exclusions and absent active scope |
| Refusal behavior | Four snapshot publication refusals preserve accepted image hashes; inherited callable fixture retains six malformed/order/owner/type/control-flow refusals |
| Previous compiler control | Authenticated `f981efed80` tools reproduce the runtime-argument mismatch on the same newly produced three-PU input |
| Prior behavior | 32 frontend/post-LNO dumps equal the prior receipt; eight inline full-WOPT controls equal fresh runs of the prior compiler; 16 frontend dumps equal across phase selections |
| Existing focused suites | Callable/scalar protocol, default lowering and WOPT semantic-info suites pass; eight ordinary scalar reference-write vectors preserve writes and unrelated folding |
| Numerical controls | All six accumulation/shadow/typed-SIMT/WGMMA producers pass across 22 invocations; no device qualification |
| Normal components | be/be.so, wopt.so, ipl.so, lno.so and lw_inline built/linked; six dependency sets unchanged; no builder/JsonCpp leakage; actual driver plugin initialization recorded |
| Legacy inspection | Fifteen paired semantic queries on five authenticated old images are identical |

The raw immediate-boundary diff contains the expected incoming-register copy
into the existing input handle slot. The slot's direct load remains in the
runtime call; computed and pass-through result channels remain distinct.
Original tensor ST/TY evidence and four runtime projection rows remain intact.
No printer filtering or textual reconstruction is used to establish this.

Primary durable receipt family:
`artifacts/review/ai-optimization/drr/drr3-wopt/sha256-b2f30fa1505264f05033ec3c8a713f075850be7aba705f08bc38b49db568a578`.
Its primary artifact is
`runtime-accepted/boundary-O2-simp-on/single.after.B`; inspect the matching `.T`
and `single.before-after.diff`. Commands, sources, component identities,
negative results, prior tools and excluded experiments accompany the receipt.
A separate `drr3-wopt-final-path` receipt records independent replay from the
promoted sources/binaries, without the host build cache.

## Exact-file compliance review

All 13 new or modified files were reviewed against the applicable checklist.
The new C++ file has architectural and function-contract comments. Changed
production functions have accurate head comments. New names follow the DSL
convention, except the explicitly required existing C interposition entry.
No class method, persistent record, numerical rule or production dependency was
added. The query owns no allocation; fixture pools and temporary child-writer
state have explicit owners and cleanup. This is not a directory-wide pool or
legacy comment audit.

| File | Result |
| --- | --- |
| `doc/AI-COMPILER-DSL-REGION-DRR3-WOPT.md` | Pass: shared invariant, staged diagnosis, tests, retained evidence and remaining FHE gate explicit |
| `doc/AI-COMPILER-DSL-REGION-DRR3-CALLABLE.md` | Pass: original receipt/history preserved; continuation linked |
| `doc/AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md` | Pass: bounded full-WOPT progress recorded; joint DRR3 acceptance unchecked |
| `osprey/be/opt/opt_dsl.h` | Pass: resident-symbol and active-owner caller contract; no allocation or scope activation |
| `osprey/be/opt/opt_dsl.cxx` | Pass: read-only owner-qualified row query; no escaping state |
| `osprey/be/opt/opt_sym.cxx` | Pass: existing AUX register/PRE flag reused; no false symbol/alias semantics |
| `osprey/be/opt/opt_vnfre.cxx` | Pass: existing complete-class candidate boundary; ordinary profitability remains unchanged |
| `osprey/be/opt/tests/dsl_wopt_checkpoint.cxx` | Pass: test-only C ABI interposition, exact-once delegation, resident-PU probes, child snapshots and no-replace failure |
| `osprey/be/opt/tests/dsl_wopt_runtime_handle_test.py` | Pass: authenticated tools, actual compiler/reader contracts, raw diffs, source mapping and refusal evidence |
| `osprey/be/vho/tests/dsl_lower_contract_test.cxx` | Pass: one-PU producer uses existing builder contracts, complete source positions and main-owned cleanup |
| `osprey/ir_tools/Makefile.gbase` | Pass: explicit test-only target/header dependencies; literal tabs only in required recipes |
| `osprey/torch2whirl/python/tests/drr2_driver_test.py` | Pass: opt-in full-WOPT lane, unchanged default coverage and actual argv/plugin/image checks |
| `osprey/torch2whirl/README.md` | Pass: validated phase options and remaining runtime/FHE qualification limits |
