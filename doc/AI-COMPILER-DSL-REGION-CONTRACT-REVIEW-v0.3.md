# DRR0 profile, result and cache-authority contract review v0.3

Status: v0.3 recommendations approved by the owner for DRR1.
[DRR1-A implementation](AI-COMPILER-DSL-REGION-DRR1-A.md) adds typed declaration
transport and structural checks. [DRR1-B](AI-COMPILER-DSL-REGION-DRR1-B.md) adds
independent straight-line executable derivation and legacy comparison, with
publication/state/caller proof limits explicit. [DRR1-C](AI-COMPILER-DSL-REGION-DRR1-C.md)
implements mandatory dispatch, obligation revalidation and consumption refusal;
complete strict-profile execution remains open.
[DRR1-D](AI-COMPILER-DSL-REGION-DRR1-D.md) implements typed cache ownership/value
bindings and independent access-grant preflight. Read-only identity/access
success does not prove append, writable alias/freshness or complete state
authority; legacy v2 gaps remain unsupported. No legacy producer switch. Reviewed at
`95b72f7ecbe184fe3f96836300cee7f1015c8407` under
PR 329's [v0.17 design](AI_compiler_optimization_design_v0.17.md) and
[implementation plan](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#dsl-region-retirement).
The [v0.2 capture](AI-COMPILER-DSL-REGION-DRR0-CAPTURE-v0.2.md) remains evidence
of the existing producer, not proof that the contracts proposed here exist.

## Review rationale and compliance checklist

The common invariant is a declared program obligation checked against actual
typed operands, definitions, results and effects. Source grouping, observed
users and successful pattern recognition cannot supply missing authority.
Strict transformer entries need mandatory admission; an ordinary CNN needs no
mandatory model-group identity. Functional cache append preserves old values;
an in-place implementation needs additional ownership and alias proof.

The owning mechanism should be existing WHIRL declarations, symbols, operand
trees and call/result protocols, with transient facts in the active phase.
Choose declarations rather than duplicating a REGION registry or hiding
required semantics in optimization hints. The original v0.3 review changed no
compiler source; implementation is tracked separately in DRR1-A.

- [x] Reconfirmed the unchanged, fully read root `AGENTS.md`; no nested guide
  applies to the documentation directory.
- [x] Reviewed native WHIRL architecture and current carrier/reader code,
  separating documented intent from current implementation limitations.
- [x] Compared profile, result and state mechanisms against the six frozen
  forms and the callable boundary; identified semantic differences explicitly.
- [x] Specify declarations, physical bindings, authority, phase ownership,
  invalidation, release diagnostics, compatibility and validation gates.
- [x] Keep all executable source, mapped layouts, enum allocations, phase
  options, default execution and producer evidence unchanged in this pass.
- [x] Review every changed document for accurate links, status and scope;
  validate whitespace, source locators and documentation-only impact.
- [x] Retain the review rationale in Git; existing immutable capture receipts
  are references, not artifacts to refresh for a documentation-only change.

## Architecture and existing-service findings

The normative reference consulted is *Open64 Compiler: Whirl Intermediate
Representation*, August 3, 2007: sections 1.4.7-1.4.8, 1.5-1.8 and 2.1-2.5.
The local copy is `open64 WHIRL.pdf`, SHA256
`0dd6607c320018f276ce0f9501b4df23cb38d47b67abd692cde96104dc5e57ac`.
It defines per-PU maps, native FUNC_ENTRY pragma blocks, ordinary symbol
references, explicit operands, call parameters and returns. COMMENT is
descriptive; ASSERT has runtime trap semantics. Historical physical layouts
are not copied from the PDF; the current source controls those details.

| Existing mechanism | Finding and recommendation |
| --- | --- |
| `WN_func_pragmas`, `OPR_PRAGMA`, `OPR_XPRAGMA` | Intended for compilation directives and expression/symbol bindings. Use this existing mechanism for versioned semantic declarations. XPRAGMA has one expression kid: create a fresh reference expression, never share an executable subtree or invent a tuple in its kid list. |
| `DSL_Builder_Attach_Contract` | Only checks that a live process-local registry ID exists; it currently persists no attachment. Implementing a typed declaration service is required; calling this function is not an attachment proof. |
| `DSL_Contract_Register_Versioned` | Useful check/diagnostic vocabulary, not persisted authority. Reset-epoch registry IDs cannot identify a contract in `.B`. Persist a stable schema/profile version, not the registry integer. |
| `ST_tensor_*attribute` / `*metadata` | The ST attribute APIs are compatibility aliases for the metadata store. The API documents compiler context, not completion of tensor semantics. Do not silently promote a hint, source string or generic KV to a required permission. |
| `TY` / TensorDescriptorIR | Keep dtype, shape, layout and other value/type semantics here. A particular entry's profile, layer role or permission is an instance contract; it must not split tensor type equivalence or be inferred from equal types. |
| Native PU/call ABI | Reuse FUNC_ENTRY/IDNAME formals, CALL/PARM actuals and the existing `DSL_PU_FORMAL_RECORD` / `DSL_CALL_ARGUMENT_RECORD` joins. Existing native builder result formals and stores followed by RETURN carry multiple tensor/state results. Reuse actual callables; create no procedure merely to represent a source block. |
| State/effect records | Reuse IDs, PU ownership, state symbols and ordered access records. The present state symbol is a separately created U8 temporary, not automatically the cache tensor. An explicit state-to-value binding is necessary. Effects are observed actions, not permission declarations. |
| WN maps / phase scratch | Use driver/PU-owned maps and pools for derived graph, reaching-definition, alias and permission checks. They are not a substitute for declarations that must survive mapped input. |

Relevant implementation locators:
[entry/pragma construction](../osprey/common/com/wn.cxx),
[WN accessors](../osprey/common/com/wn_core.h),
[pragma names](../osprey/common/com/wn_pragmas.h),
[builder attachment and result services](../osprey/common/com/dsl_builder.cxx),
[ST metadata aliases](../osprey/common/com/symtab.cxx),
[persisted value/call/state records](../osprey/common/com/dsl_ir_image.h),
[PU boundary verifier](../osprey/be/com/dsl_pu_interface_verify.cxx), and
[logical operator/version checking](../osprey/common/com/dsl_gatekeeper.cxx).

## P1: Select mandatory checks with an entry declaration

Recommend versioned DSL contract pragmas in the existing
`WN_func_pragmas(entry)` BLOCK. They declare obligations of this existing PU;
they neither delimit statement ranges nor create source-group membership.
Use the PU's actual function symbol as owner. All declarations must be in its
entry pragma block; reject a displaced declaration instead of finding a scope
from neighboring BEGIN/END notes.

Initial profiles should distinguish strict prefill entry, strict decode entry,
and corresponding decoder callees only where real callable interfaces exist.
For inline layers, layer count and cache roles are semantic parameters of the
entry profile; layer matches themselves remain transient graph facts. CNN
BasicBlock/Bottleneck recognition remains optional on ordinary legal tensor
WHIRL. Removing their wrappers introduces no replacement CNN profile/group ID.

The directive families below were design names at the original review.
DRR1-A now allocates six append-only pragma kinds and a version-one construction/
structural-verification API; see its document for the exact schema and reader
boundary. Production admission still requires DRR1-B/C/D before migration.
Each scalar field has a bounded typed domain;
there is no ad hoc JSON blob or numeric symbol ID hidden in text.

| Carrier alternative | Review conclusion |
| --- | --- |
| Native PRAGMA/XPRAGMA declarations | Recommended: matches WHIRL's compilation-directive role and exposes real symbol/expression references. Needs new append-only directive IDs and the private-image reader boundary stated below. |
| Typed semantic namespace over existing ST KV storage | Could preserve old-reader transport of strings, but current API semantics are compiler metadata, old consumers can silently ignore keys, and string-encoded references need bespoke remapping. A semantic promotion and mandatory feature guard would still need review; not selected as a shortcut. |
| New mapped profile/layer registry | Adds a persistent parallel grouping model and compatibility work; rejected for this retirement. |
| Descriptive/semantic COMMENT or runtime ASSERT | Descriptive notes are removable; ASSERT traps at runtime. Neither matches a compile-time declaration. Preserve existing legacy marker support without expanding it into the new authority mechanism. |
| Existing unrelated pragma IDs / tensor type keys | Repurposes existing semantics or makes instance ownership a type property; rejected. |

| Declaration family | Existing WN fields / meaning |
| --- | --- |
| Entry schema/profile | PRAGMA `st_idx=owner PU`, `arg1=schema version`, `arg2=profile kind`. Exactly one per strict entry; unknown version/kind diagnoses. |
| Profile parameter | Separate PRAGMAs associated with the owner for fixed parameters such as admitted layer count. Geometry/dtype is checked from typed bindings, not copied into an inconsistent parallel type system. |
| Input/result role | PRAGMA associated with the real input or result-interface symbol, with explicit interface ordinal and role enum. Cache role-to-layer information belongs to the cache-owner declaration below. Never reinterpret legacy REGION ordinals as entry ordinals. |
| Value/result binding | XPRAGMA associated with the interface symbol; its one kid is a fresh typed reference to the bound value. The reference is a declaration, not a runtime load or an executable use to seed live-out analysis. |

An absent declaration means ordinary unprofiled IR only when no producer/request
has admitted a strict profile. Once admitted, a missing, duplicated, unknown or
malformed declaration is an error, never a downgrade to optional discovery.
The producer request, emitted declaration and required operation contracts must
agree at publication. A serialized image cannot authenticate intentional edits
that consistently remove every trace of its source contract; the verifier checks
the declared IR program, not a reconstructed source program.

Validate before optional PREOPT at every optimization level, including `-O0`.
Bind actual model-input definitions by their explicit input ordinal and typed
value, or actual formals by the physical entry. Require all declared profile
parameters, actual/formal/result roles and operation versions to agree.
Do not make a check's dispatch conditional on successfully discovering a layer.

## P2: Derive interfaces, then compare declarations

Use three distinct objects: the admitted source interface, independently
derived executable facts, and the old REGION rows used only as the comparison
oracle. A declaration is an obligation to prove, not evidence that a required
definition or no-alias guarantee exists. Descriptive notes and declaration
expression kids are excluded from executable-use/escape discovery.

For straight-line source WHIRL, follow PU-qualified definitions and direct
operand references, require definition-before-use and collect external first
uses deterministically. Include addresses, call actuals, returns, state access,
logical operand references and runtime projections. At control-flow joins use
established reaching-definition/alias analysis or report an unsupported proof;
the existence of any STID/RETURN anywhere in the tree is insufficient.

| Profile/interface | Concrete result contract |
| --- | --- |
| Strict prefill entry | One designated logits tensor connected through the admitted decoder chain and terminal OutputLogits operation, with required type, ownership and no-alias proof. A different last STID cannot replace that result. Preserve the existing external-entry publication protocol; if its actual output channel is not provable, migration is blocked rather than inventing an ABI. |
| Real decoder callee | Existing physical formals and native result formal(s), or a supported RETURN_VAL ABI where applicable. Every success-path result store reaches the declared return and every caller gets the matching actual/result binding. No foreign PU mutation is inferred from a local check. |
| Strict decode entry | For L layers, semantic inputs are tokens, position and L ordered K/V pairs: `2 + 2*L`. Semantic results are logits and L updated K/V pairs: `1 + 2*L`. Parameters/weights are classified separately. This is a source-role contract, not a demand that all inputs appear as WHIRL formals in the legacy model-input entry convention. |
| Inline CNN or layer | Derive actual dataflow boundary and every escape without a persistent group interface. A second consumer is a live-out, even when an old declaration omitted it. Optional optimization refusal preserves the original computation. |

For the captured two-layer decode source the input/result counts are six/five.
Keep the source result order `(logits, K0_new, V0_new, K1_new, V1_new)`.
Reuse `DSL_Builder_Declare_PU_Result` and `DSL_Builder_Return_PU_Values` for
real callable tensor/state results; they implement result formals and actual
stores followed by RETURN. A source entry that is not callable must have an
equally explicit existing result channel before its migration can pass.
Do not add a tuple operator or fictional callable to compensate for a missing
binding. A tensor result ordinal of zero in legacy v1 REGION checks is not a
universal ABI rule; the captured Bottleneck rows use result ordinal one.

Preserve source precision and FP evaluation/order contracts. No default F32
conversion, reassociation or target-specific arithmetic permission follows
from declaring a profile. Derive no-alias from the language/ABI/allocation
contract or established proof; a flag or distinct ST alone does not prove it.

## S1: Declare cache capability and bind it to real values

Retain existing abstract state records. Add semantic declarations using the
same entry pragma mechanism, rather than a new layer/group ownership table.
Their authority comes from the admitted source/entry contract and native
construction API; it is never copied from the discovered effect list.

| Declaration | Meaning and independently checked join |
| --- | --- |
| Cache owner | PRAGMA on the state-handle symbol: semantic layer slot and K/V role, under the enclosing admitted profile/PU. A layer slot is a contract parameter, not a source-name/group ID. |
| Cache input | XPRAGMA on that state handle with one fresh typed reference to the incoming cache snapshot/formal. Validate against the declared entry role and actual operand edges. |
| Cache result | XPRAGMA on that handle with one fresh typed reference to the designated updated cache/result binding. Validate its defining operation, ownership, extent and actual result/publication use. |
| Access grant | PRAGMA on the state handle with typed access mode and grantee operation role, initially the designated cache append for that layer. Permission is limited to that operation role and required result transport; it is not "all operations found inside a source block." |

Find the actual layer chain independently from executable bindings, then join
its semantic stage to the declared cache owner and its Attention/cache operands
to the declared input/result references. This avoids string names and avoids
persisting WN addresses, traversal ordinals or registry IDs. Check every actual
read/write/address/alias/call escape, including uses outside a discovered match,
against that grant. Existing state/effect IDs describe the actions to audit.

K and V are distinct logical roles; layer ownership is PU-qualified. Distinct
symbols do not imply disjoint runtime buffers. Read-only incoming snapshots
may alias when the admitted source contract permits it. Writable output
targets require disjointness/freshness or an explicitly reviewed sharing rule.
The initial strict writable policy refuses unproved cross-layer writes and
K/V output aliasing. Supporting shared writers later requires a separate
authority/ordering contract, not relaxation based on observed behavior.

## S2: Functional append first; in-place is a later proof

Recommend preserving the captured source's functional append semantics:

`K_new = append(K_old, K_current, axis=2)` and
`V_new = append(V_old, V_current, axis=2)`.

Old cache inputs remain unchanged; new cache results include the old prefix
and current token and are consumed by Attention and the declared result
protocol. Define valid length as `old_length + decode_length`, require the
position/length/capacity relationship and preserve the declared precision.
Allocation/ownership and actual publication of the outputs are obligations,
not properties inferred from an effect count.
Check statically known values directly. Dynamic position/length/capacity
relationships require executable guards on the applicable success paths;
a sample input's numeric value is not a proof for every invocation.

Current implementation facts limit the claim:

- The source fixture returns logits plus four updated caches and explicitly
  computes current K/V and concatenation.
- The native emitter computes current K/V but cached Attention v2 has only
  `[query, old_key_cache, old_value_cache]` as its three value operands.
- Its two MODIFY effects name separately created U8 state symbols. Neither
  the effect rows nor their names establish which cache tensor storage or
  current K/V append operands they denote.

These are representation/binding gaps to resolve, not GPU or runtime numerical
qualification. Preserve v2 as legacy; do not reinterpret its three kids or
claim that its effect rows prove the functional source contract.

Recommend a separately versioned cache-aware contract for the existing
Attention operation, with complete explicit input operands (query, current K,
current V, old K, old V and position) and explicit updated-cache output-state
bindings/result transport. Existing native state/effect rows can describe
writes to newly owned output objects; READ/alias treatment of old inputs must
remain truthful. Every input to the append computation must be a real operand,
not a name hidden in a payload. If composition from equivalent existing tensor
operations is available, prefer it and ordinary Attention over a fused variant.
The current registry has no general concatenate operation to assume here;
do not substitute scatter or a new interpretation of v2 without proving exact
semantics. Physical output representation, type/effect verification and lowering
must be specified and tested before this new version is admitted.

Reuse existing explicit result-formal/call plumbing for callable outputs and
ordinary typed state/value bindings within a PU. This does not authorize early
runtime-call or inline-assembly emission by the frontend. Keep tensor WHIRL
until its existing final semantic lowering boundary.

An in-place realization is permitted only after a separate proof establishes
exclusive ownership or equivalent noninterference, no live observation of the
old version, capacity/layout, alias safety and successful-path publication.
It is an optimization choice at its legal level, not mandatory `-O0` behavior.
Unknown ownership keeps the out-of-place computation or supported legacy path;
missing mandatory semantics diagnoses. Keep runtime lease, epoch and valid-length
checks at their existing boundary. Do not add false MODIFY effects to a purely
read-only input merely to preserve a historical count.

## Persistence, versioning and ownership

**Backward compatibility is required; arbitrary forward compatibility is not
claimed.** The recommended declarations use existing PRAGMA/XPRAGMA WN shapes,
native symbol references and constant fields. No WN layout, opcode, TY kind,
ELF section, mapped row size, WT_REGIONS number or existing logical operator
version changes. Existing state/call/value encodings and v1/v2 meanings remain.

New directive names require append-only `WN_PRAGMA_ID` allocations and a
versioned declaration schema. This is a semantic extension using an existing
carrier, not a zero-change use of already defined pragma IDs. Do not repurpose
OPAQUE/OPTIONS/access hints, reserved fields or existing directive meanings.
The original review allocated no pragma numbers; DRR1-A now appends its six
entry declaration kinds. Any necessary Attention version
is additive and must preserve every old version's arity and semantics.

The original `ir_reader.cxx` directly indexed `WN_pragmas[WN_pragma(wn)]`; an
old unmodified reader is **not guaranteed safe on new private pragmas**.
DRR1-A bounds the matching reader name lookups and supplies structural schema
validation; mandatory production admission remains DRR1-C.
Keep old `.B` inputs readable and verifiable, and require previous-reader
acceptance of terminal images after private declarations are consumed.
Do not advertise new-private-image/old-reader compatibility. If that stronger
requirement is needed, stop pragma allocation and review an explicitly
compatible extension carrier first; silently storing authority in comments
or optional metadata is not an acceptable substitute.

Use actual WN/ST fields for references so standard copying/relocation can see
them. That is not proof that every clone service already handles the new
declarations: audit and test ST, state, call/result and parameter remapping,
including cross-PU clone correspondence. Never retain raw pointers as IDs.
Refinement or substitution must update the declaration and actual binding
transactionally or reject the change; cached proof results are invalidated.

Persistent declaration definitions/construction belong with WHIRL in
`common/com`; mapped transport stays in existing image owners. Active-PU
fact/interface queries belong in existing `be/com` services; VHO owns profile
and capability verification. The driver owns scope, pools and traversal.
WOPT supplies existing CFG/SSA/alias facts where available; new cross-PU
inference belongs to IPA under `-ipa`. No new backend library dependency is
needed or approved. Mandatory verification runs at `-O0`; optional discovery
and transformation respect normal level/scope controls.

Keep declarations alive through any mapped checkpoint that still contains
unlowered obligations. Consume them only when the corresponding semantic
lowering has established explicit executable bindings/effects/results and
verified its postconditions. Optional PREOPT may not silently drop them.
No unchecked declaration or stale analysis survives into downstream phases.
After a legal optimization, revalidate current bindings and transformed
semantics; do not reimpose an original source statement count or tree shape.
Plain source-positioned BEGIN/END COMMENT notes remain disposable and have no
authority. Existing legacy semantic markers retain their legacy handling;
no new COMMENT/ASSERT-based permission scheme is proposed.

## Updated gate sequence and validation

| Gate | Required work before advancing |
| --- | --- |
| DRR0 review | Review P1/P2 and S1/S2 recommendations, exact pragma schema, result-channel rules, new-private-image compatibility boundary and functional/out-of-place policy with the existing owners. The owner has approved these recommendations; DRR1-A records the exact entry schema and its implementation evidence. Later graph/result and authority gates remain open. |
| DRR1-A: declaration substrate | Implement native typed PRAGMA/XPRAGMA construction, schema/version and ownership checking, source positions, mapped/ASCII inspection, malformed/duplicate/unknown cases and clone/remap behavior. Keep legacy producers unchanged. |
| DRR1-B: independent interfaces | On the same PU derive inputs/results/escapes without old rows or declaration-use seeding; compare against admitted roles and then the frozen legacy oracle. Include real stores/returns/hidden results and runtime projections. |
| DRR1-C: admission and lifetime | Wire mandatory profile checks before optional PREOPT and revalidate changed bindings afterward. Prove no downgrade on missing declarations, all `-O0`/scope boundaries, rollback and comment independence. Keep legacy handling and C1 teardown obligations. |
| DRR1-D: cache binding preflight | Prove state-to-tensor input/result joins and independent grant checking. Record unsupported v2 operand/result gaps explicitly. This does not switch decode; complete append/data/result and new-version qualification remain DRR5 gates. |
| DRR2-5 producer switches | Switch CNN only after shared DRR3 acceptance; prefill only after independent entry/layer/result proof; decode only after complete functional append operands/results, authority, effects and publication are demonstrated. Do not let a successful interface inventory waive these gates. |

Required validation includes source/capture/native agreement; malformed and
unknown declarations; missing/duplicate profile; renamed and unrecognized legal
CNN; missing/disconnected layer; same-shaped wrong value; detached/foreign ST;
conditional/ambiguous definition; real extra consumer/address escape; incorrect
hidden-result/actual/formal binding; absent no-alias proof; swapped K/V;
cross-layer access; missing/duplicate/unordered append; incorrect position or
valid length; old input mutation; aliased writable outputs; omitted returned
cache; supported read-only sharing; clone/remap/rollback; ordinary native
REGION/EH/MP preservation; and all descriptive comments removed or misleading.
Keep strict numerical contracts and timing/hardware qualification distinct.

Retain genuine mapped before/after images and independent `ir_b2a -st -src`
dumps for each implemented transformation, raw diffs, diagnostics and source
identities under the existing artifact policy. Reuse the frozen capture
receipts for this documentation-only review; no compiler recertification or
new generated-code execution is claimed. DRR0, DRR1-7 and MP-MEM C1 remain open
until their actual acceptance gates pass.

## Original documentation validation and file review

The impact selector classifies all four changed files as documentation and
selects hygiene only, with no unknown path or missing lane. Relative links,
no-tab checks and `git diff --check` pass. Source locators and normative PDF
sections were inspected for the findings above. No compiler build, capture,
numeric test or artifact regeneration is required or claimed for this pass.

| File | Compliance result |
| --- | --- |
| This v0.3 review | Checked rationale, alternatives, concrete field/binding contracts, carrier limitations, source evidence, ownership, compatibility and refusal/validation gates. At the original review, implementation was future work; the approval and DRR1-A status above supersede that status. |
| `AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md` | At the original review DRR0 awaited acceptance. DRR1-A through DRR1-D and the functional decode qualification gate are explicit; no switch or completion checkbox is advanced. |
| `AI_compiler_optimization_design_v0.17.md` | Adds a link to the proposed mechanism review without changing approved wrapper-retirement semantics, persistent layouts or historical version meanings. |
| `AI-COMPILER-DSL-REGION-DRR0-CAPTURE-v0.2.md` | Links the subsequent review while preserving the frozen corpus, provenance distinctions and original qualification limits. |

C++ naming/comment/inline-method and allocation changes are not applicable:
the complete changed-file set contains only these four Markdown files.
