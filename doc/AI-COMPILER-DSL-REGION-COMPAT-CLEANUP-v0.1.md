# DSL REGION compatibility cleanup v0.1

This bounded DRR0 follow-up starts at `efe979773abc1ea42ceacea0ebb6199be8b6ba90`
(the reference freeze on top of develop after PR 329). It repairs validation
prerequisites for [REGION retirement](AI_compiler_optimization_design_v0.17.md).
It does not switch producers or close DRR0, DRR1, or the C1 lifetime gate.

## Rationale recorded before implementation

The invariant is that a managed wrapper may be consumed by the existing VHO
lowerer while ordinary native REGIONs, statement order, typed bindings and
source positions remain intact. The substrate and decode fixtures share
target initialization; the substrate additionally needs a mixed-tree mapped
checkpoint. A wrong target ABI is an initialization error, independent of the
model. A source location must refer to the fixture's actual source rather than
a historical line number. Native unmanaged REGIONs are the contrasting case:
they must survive and must never be classified merely by their pragma kind.

Keep construction in the native builder, consumption in VHO, and persistence
in the existing WHIRL writer. Checkpoint in a child process because writing
finalizes tables in place; the live parent must retain the identical state
for lowering. Publish only closed images, then inspect each in a separate
`ir_b2a -st -src` process. Production code, `.B` layouts, opcode encodings,
phase controls, numerical policy and shared-library dependencies are unchanged.

## Compliance checklist

Before implementation the applicable root `AGENTS.md` was read in full;
there are no nested instructions in the touched directories. The impact and
artifact policies and the DRR0 reference freeze were reviewed.

- [x] Preserve executable production semantics and all persistent encodings.
- [x] Use existing builder, VHO and mapped writer ownership; no new analysis
  scope, optimization option, allocator ownership or backend dependency.
- [x] Use spaces, established local style and prefixed new DSL interfaces.
  New helpers are file-private free functions, so the inline-method rule does
  not require header moves.
- [x] Review the architectural comment and every function contract in the
  touched DSL C++ fixture against its implementation.
- [x] Select focused tests before execution: substrate mapped compatibility,
  decode state and the linked lowering suite; include refusal/publication
  checks and a repeated mixed-tree run.
- [x] Preserve separate mapped before/after images, canonical source-interleaved
  dumps, raw differences, commands, diagnostics, tool and source identities.
- [x] Check every modified/untracked file manually and run syntax, no-tab and
  whitespace checks before committing explicit paths.
- [x] Publish a fresh immutable receipt under the primary review root, verify
  it at its final path and record remaining retirement gates.
- [x] Commit locally only; no push or PR.

## Results

This is a test-infrastructure cleanup under PR 329's plan, with no production
source or persistent-schema edits. The historical DRR0 receipt is unchanged.

| Check | Result |
| --- | --- |
| Original substrate fixture | Reproduced refusal at stale `LOC 0 40`. |
| Original lowerer | Reproduced `Invalid target group option -TARG:abi=n64` despite exit zero. |
| Rebuilt linked tools | `dsl_lower_contract_test`, `dsl_builder_contract_test`, `ir_b2a` built in an isolated Linux amd64 container targeting RV64 LP64D. |
| Final substrate and repeat | Pass; both mapped `.B` images and their separate-process `-st -src` dumps match byte for byte across runs. |
| Nested prefill baseline | `.B` remains byte-identical to the pre-cleanup image, SHA256 `38a3d3591135d4111aba61aedadce916d82ffc41a687aacb7ae02554452a6e2d`. |
| Mapped mixed-tree transition | Two REGIONs before, one after; managed `test.lowering.v1` row consumed. Ordinary REGION 2, its scalar store of 7, source position and placement between input and ReLU calls survive. |
| Pinned pre-cleanup reader | Both images accepted; dumps identical to the rebuilt reader. Reader SHA256 `47974ed3e6dddc24007fab2b9124a7f12dab9a3ea584b9cb2cd2dffaf2a0ab2b`. |
| Linked lowering suite and decode-state script | Pass without invalid-target diagnostics. Native/legacy parity and deliberate malformed-input checks remain enabled. |
| Negative source binding | A dump with REGION locations changed to `0/0` is refused; the actual-location check was not weakened. |
| Publication refusals | Existing evidence directory, existing checkpoint and incomplete pair refused without replacement; failed child write leaves no output or temporary image. |
| Hygiene | Shell syntax, no-tab scan and `git diff --check` pass. |

The raw before/after diff intentionally includes runtime descriptors, calls,
captures, semantic legacy comments, the consumed managed wrapper and REGION
table row. It is not a claim of newly implemented retirement. The plain native
REGION note is inspected for preservation only; it does not select a contract.

The retained receipt is under
`/Users/shinmingliu/open64/artifacts/review/ai-optimization/drr/drr0-compat-cleanup/sha256-2442f42be43e6aeee12a4e6835231087b651a81d6fa8a024fea73ca1240ef389/`.
`qualified/region_substrate.before.T`, `qualified/region_substrate.after.T` and
`qualified/region_substrate.before-after.diff` are the authoritative final
pair. `reports/checks.json` contains repeatability and refusal results;
`logs/*.json` contains exact invocations, statuses and elapsed times.
Earlier attempts are retained separately and are not final qualification.
One attempted archived reader was named `previous-ir_b2a`; it returned zero
while printing `unrecognized command`. Required-output validation caught this;
the passing replay uses its canonical `ir_b2a` name.

The path selector conservatively selected production lowering/FHE/full-model
lanes for this test filename and unknown shell script. Manual impact review
narrows that result: both executable edits are test infrastructure, no compiler
producer inputs changed, and no backend link graph changed. The direct linked
lowering, cached-state, mapped reopen, previous-reader and refusal checks cross
the changed contracts. Backend plugin rebuilding, full-model certification,
GPU execution and FHE runtime qualification are not claimed by this batch.
Compiler builds retain existing legacy warnings; this is not a warning-free
build claim.

## File-by-file compliance review

| File | Review |
| --- | --- |
| `osprey/be/vho/tests/dsl_lower_contract_test.cxx` | Reviewed all function contracts against their bodies and completed missing comments. New checkpoint helper is file-private, follows no-replace publication, isolates writer mutation in a child and reaps it. Test-owned source/WN/ST state follows existing builder lifetime. Target setup matches neighboring fixtures. No struct/class methods, schema or production interfaces changed. |
| `osprey/common/com/tests/dsl_region_substrate_compat_test.sh` | Reviewed helper contracts, actual-source location derivation, empty-directory refusal, separate-process inspection, exact mixed-tree census and raw diff status handling. Default lowerer path now matches its ir_tools build owner. |
| `doc/AI-COMPILER-DSL-REGION-COMPAT-CLEANUP-v0.1.md` | Records pre-implementation rationale, selected tests, compatibility limits, immutable evidence and remaining gates. |
| `doc/AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md` | Updates only resolved DRR0 fixture prerequisites; all retirement checkboxes remain open. |

## Access failures and remaining gates

The initial local operation
`git switch -c codex/dsl-region-compat-cleanup codex/drr0-region-reference-freeze`
was blocked with
`Unable to create '/Users/shinmingliu/open64/.git/worktrees/open642/index.lock': Operation not permitted`.
The initial Docker inventory query was blocked with
`permission denied while trying to connect to the docker API at unix:///Users/shinmingliu/.docker/run/docker.sock`.
Both succeeded through scoped permission retries. These were sandbox access
failures, not automatic approval-review rejections; neither remains a blocker.

DRR0 still needs Bottleneck capture, historical capture provenance and review
of independent profile selection and layer-state authority. Those architectural
decisions gate producer removal under the plan. EH/MP legacy coverage, full
independent interface proofs and DRR1-7/C1 remain open. No production REGION
creation API or legacy reader support is removed in this batch.
