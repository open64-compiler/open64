# AI compiler optimization design v0.17

## DSL REGION retirement

**Design decision, not implementation status.** This amendment to
[v0.16](AI_compiler_optimization_design_v0.16.md) governs the six source
groupings below, including SecureResNet20. It supersedes requirements to
produce those wrappers, not their semantic checks. See the
[DRR execution checklist](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#dsl-region-retirement)
and [FHE acceptance gates](FHE-CONSOLIDATED-IMPLEMENTATION-PLAN.md#dsl-region-retirement).

The [DRR0 v0.3 contract review](AI-COMPILER-DSL-REGION-CONTRACT-REVIEW-v0.3.md)
proposes concrete native entry directives, result bindings and K/V authority
contracts for review before DRR1. It reuses PRAGMA/XPRAGMA, existing symbols,
call/result and state/effect mechanisms. These are recommendations, not an
implemented attachment service or approval to switch producers. The review
also identifies incomplete legacy decode operand/result joins and distinguishes
functional append from an optional, separately proved in-place realization.

Use native `OPR_BLOCK` for statement order and ordinary `OPR_COMMENT` for
readability. A model's BasicBlock is neither a CFG basic block nor evidence
of a semantic barrier. Keep an existing callable's `OPR_FUNC_ENTRY`, formals
and result protocol. Inlined computations stay in their enclosing PU. Do
not introduce a procedure, permanent nested block, ID, registry, interface
table or replacement grouping opcode for a source module.

### Construction and inspection

Python supplies opaque values, source locations and descriptive names. The
native builder appends statements to the appropriate existing body or uses
`WN_CreateBlock()` as scratch. `WN_INSERT_BlockLast(parent, block)` splices
the statements; the temporary block is not a persistent identity. Preserve
statement order, strict tree ownership, external definitions before first
use, real control flow, WN/ST source positions and all typed value bindings.
Do not flatten across a branch, loop, EH or MP boundary.

Emit source-positioned `WN_CreateComment()` notes by default when the source
group is known. For example, the frontend `.B` viewed with `ir_b2a -st -src`
should read schematically:

```text
BLOCK
    COMMENT "BEGIN transformer.prefill"
    ... TokenEmbedding ...
    COMMENT "BEGIN transformer.decoder_layer: 0"
    ... RMSNorm, projections, Attention, residuals, FFN ...
    COMMENT "END transformer.decoder_layer: 0"
    ... RMSNorm, Linear, OutputLogits ...
    COMMENT "END transformer.prefill"
END_BLOCK
```

Use the same convention for `cnn.basic_block`, `cnn.bottleneck`,
`transformer.decode` and cached decoder layers. A shared callee describes
its definition, not one arbitrary caller. Do not use the reserved
`__WHIRL_DSL__:` semantic marker namespace. Comments may disappear, move
or become unpaired. Never parse them to admit a profile, establish ownership,
count executable ordinals, delimit a match, authenticate a plan or constrain
fusion. Drop stale notes rather than claim an obsolete boundary. This rule
does not permit stripping required legacy markers or structured provenance.

### Verification by contract

Separate **source admission** from **optimization discovery**. Select required
checks from explicit entry/operator contracts, not from successful pattern
matching. A missing layer must fail an admitted transformer profile, not
silently become a generic program. If existing typed facts cannot distinguish
a required profile or result, stop that migration for contract review.
Do not infer model intent from shape, naming, or absence of `WT_REGIONS`.

| Retired contract | Replacement proof on executable WHIRL | Refusal or contrasting case |
| --- | --- | --- |
| `cnn.basic_block.v1` | For a callable block, follow PU-qualified formals, actuals, operator inputs, runtime projections and returned or hidden result. For inline code, derive external uses. Trace the two-convolution main path and the shortcut to their residual add when recognizing the pattern. | A second consumer prevents private retirement; an identity shortcut and projected shortcut need different shape checks. |
| `cnn.bottleneck.v1` | Trace the reduction, spatial convolution and expansion chain via kernels, channels, strides, normalization and activation operands. Check shortcut origin and merge compatibility. | A similar class name or a different residual source is not proof. An unrecognized legal CNN stays ordinary WHIRL. |
| `transformer.prefill.v1` | From embedding through at least one connected v1 decoder to final RMSNorm, Linear and logits, check the admitted order, full-sequence Attention attributes, inputs and final result. Exclude setup definitions from the computation. | Reject missing/disconnected layers, a cached path, wrong logits or extraneous computation in the strict profile. |
| `transformer.decoder_layer.v1` | Preserve the admitted 19-operation source order check and also verify actual Q/K/V, reshape, transpose, rotary, Attention, projections, residual and gated FFN edges. Follow the final activation to the next consumer. | Same opcodes with a miswired operand, cache effects, or a missing no-alias result guarantee must fail. |
| `transformer.decode.v1` | Validate the token, position, per-layer cache and logits protocol at the entry interface. Check the chain of cached Attention operations, single-token mode, prefix mask, append axis and result binding. | Reject incompatible cache geometry, missing position, wrong execution mode or output. Do not equate sequence length one with decode. |
| `transformer.decoder_layer.v2` | Join Attention operands, declared state objects and ordered effects. Prove the two distinct authorized K/V bindings and permitted access set as described below. | Reject swapped, missing, shared-without-authority or escaping state and unordered or absent required updates. |

For v1 prefill and decoder, compute external inputs in deterministic first-use
order; check any required interface order against independent bindings.
Verify a single designated outer-owned no-alias final result using its
actual definition and consumers, not merely the last STID. Keep source
module, ordinal and position evidence in provenance. A new graph check is
an acceptance requirement, not a claim that today's CNN or decode verifier
already proves it. Verify source order before optimization; later verify
the transformed semantics, not the original statement count.

### Analysis ownership

1. At every level, gatekeep the mapped input before optional early PREOPT
   or lowering. Walk real statements and operand edges, ignoring descriptive
   comments. For admitted straight-line code index definitions by owning PU
   and value ID; resolve uses, external inputs and all escaping outputs.
   At control-flow joins require reaching definitions on every applicable
   path. Reuse existing analyses or refuse an unsupported proof.
2. Include logical references, calls, returns, addresses, aliases, state
   effects and runtime projections, not just WN loads. Check source and
   destination TY/ST ownership, exact argument/result bindings and actual
   no-alias evidence. Distinguish malformed IR (diagnose) from an unproved
   optimization (keep the original computation).
3. Keep shared PU-local queries in existing `be/com` services. VHO owns
   domain checks and discovery; PREOPT canonicalizes, WOPT supplies CFG/SSA
   facts when available. Mandatory verification and lowering work at `-O0`
   without running an optimizer. Respect basic-block scope at `-O1`, PU
   scope at `-O2` and loop scope at `-O3`. Validate declared call edges
   without opening foreign scopes; new cross-PU inference belongs to
   IPL summaries and IPA under `-ipa`, not a VHO table walk.
4. Keep matches transient in the owning phase/PU pool. Invalidate after
   re-emission, cloning, redirection or lowering; rebind through verified
   identities and recompute before reuse. Verify the changed interfaces and
   effects before publishing. No raw WN pointer survives its owner.

### Stateful decode gate

The existing [state and effect records](../osprey/common/com/dsl_ir_image.h)
carry state IDs, PU ownership, unique-ownership flags, accessing node IDs,
access kinds and ordinals. A PU owner is **not** a layer owner. For each
cached Attention use the declared interface and verified operand roles to
bind K and V to distinct mutable state objects. Independently establish who
may access each state; then examine **all** actual accesses, aliases and
escapes against that authority, including accesses outside the matched
computation. Do not infer permission from the set of observed users.

Require the declared READ versus INOUT/MODIFY behavior, mandatory updates
and ordering along executable paths. Preserve applicable valid-length,
lease, epoch and publication checks at their existing runtime boundary.
One observed writer does not prove exclusivity. If the permitted owner,
operand-to-state join or sharing rule is not provable, retain the v2 path
until a minimal typed state/operation contract is reviewed. A layer number
in a comment cannot fill the gap.

### Compatibility and retirement

New images omit these wrappers, their classifier pragmas and their DSL
`WT_REGIONS` rows. Preserve native REGIONs, backend RID processing, the
subsection number and existing binary encodings. Old images, including
mixed native/managed trees, must still load, verify, print, clone and
rewrite their declared interfaces. Translate only after checking equivalent
obligations; otherwise retain supported legacy processing. Never drop an
unknown contract or infer DSL ownership from a pragma kind alone.

Keep legacy runtime retirement separate from semantic consumption and from
the writer's subsection directory. Release only the owner's live borrows
before WN/map/scope reclamation, without erasing written offsets or sizes
needed through global output. The absence of a store alone proves neither
successful migration nor correct verification.
