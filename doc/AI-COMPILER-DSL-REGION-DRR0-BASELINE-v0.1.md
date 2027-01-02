# DRR0: DSL REGION references and proof inventory v0.1

**Review baseline, not permission to switch producers.** Audit of
`1670e7db2a7752f1bc769a11166f1bfe42738d94` after PR 329.
[Design v0.17](AI_compiler_optimization_design_v0.17.md) defines the destination;
[DRR0-7](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#dsl-region-retirement)
defines the gates. Five contracts have historical images. Bottleneck has a
producer branch but no verified example. No compiler or test behavior changed.

## Frozen evidence

The [reference manifest](AI-COMPILER-DSL-REGION-DRR0-REFERENCES-v0.1.json)
pins paths relative to the primary checkout's `artifacts/review/`, checksums,
source blobs and missing provenance. Never resolve through `current`. For each
directory, compare `shasum -a 256 SHA256SUMS receipt.json` to the manifest,
then run `shasum -a 256 -c SHA256SUMS` there before use. A missing receipt
blocks that comparison. Write new results elsewhere; do not refresh the oracle
in place. Git contains the pins, not the images or weights.

| Reference inside the DRR0 receipt | What is actually demonstrated |
| --- | --- |
| `frontend/resnet/resnet.T:321-326` | Two inline BasicBlocks. The first uses the identity shortcut, the second projects 8 to 16 channels with stride 2. Local STs 11 -> 30 -> 57. |
| `frontend/llama2-prefill/llama2.T:274-334` | One outer prefill, two v1 layers, layer result STs 36 and 68 and logits ST 73. |
| `frontend/llama2-decode/llama2_decode.T:312-328` | One outer decode with four INPUT rows and result ST 90. Two v2 children with INOUT pairs (12,13) and (50,51), flags 0x1b. In `reopen/llama2_decode.T:6380-6387`, PU <1,50>, nodes 27 and 61 modify state pairs (1,2) and (3,4) at ordinals 0,1. |
| `mixed/region_substrate.B` and `.T:172,185` | Native builder: one prefill with one nested v1 layer. The compatibility script **failed** at literal `LOC 0 40`; the source uses `__LINE__` and the dump shows real locations including `LOC 1 3783`. Later script assertions did not run. |
| `mixed/region_substrate_lowered.T:2` | Separate lowerer fixture, **not** the previous image. One unmanaged pragma REGION remains, zero managed, WT_REGIONS missing. The managed contract is `test.lowering.v1`. No mixed mapped round trip or EH/MP case proved. |
| `decode/binary/decode_state.B`, `.T:63-67,574-575`, `decode/lowered/decode_state.t` | One isolated v2 layer with two mutable buffers, ordered effects and lowering evidence. Not a complete decode entry. |

**Provenance.** The three original frontend sets include source, .B, .T,
side-file tensors and available logs. Original revision and full invocation
are unknown. They are frozen as inputs, not reproducible builds. All three
little-endian ELF64 MIPS images reopened in separate processes with
`tools/after/ir_b2a -st -src` from the pinned validation-fixes receipt.
The raw diffs under `reopen/` add side-file placement and empty table
output; no original lines were removed. The RISC-V reader refused each
with exit 4 as expected. Reader acceptance is not semantic admission.

The unchanged native fixtures produced RISC-V double-float ABI images.
`commands.json` retains invocations, status and diagnostics; `source/` holds
the exact fixture inputs and scripts. Both the separate lowerer and the
decode script returned zero **with** `Invalid target group option -TARG:abi=n64`.
Do not call this clean target validation. The receipt records tool hashes,
build command and container. Replay in fresh directories with the recorded
mount layout and matching readers, not against the published output paths.

## Common obligations

Classify the **check**, not the name. **Legacy** means required on old input,
not permission to skip validation. **Preserve** means derive independently
from executable WHIRL, typed facts and the admitted interface. **Gap** means
the current predicate is insufficient. A declaration can be the comparison
answer, never an input to its independent derivation.

| Owner and existing check | Disposition and distinguishing negative |
| --- | --- |
| [Image reader/writer](../osprey/common/ir_image/dsl_region_image.cxx#L274): header, bounds, offsets, rebinding; [store](../osprey/be/com/dsl_region.cxx#L759): WN kind/ID, name/version, unique IDs, root depth, parent/depth, masks, RESULT implies OUTPUT, symbol and directional ordinal uniqueness | **Legacy.** Reject malformed rows, foreign offsets and duplicate bindings. A parent ID does not prove physical nesting. Keep old encodings, clone correspondence, metadata and subsection directory through global output. No replacement grouping table. |
| [Active and terminal checks](../osprey/be/com/dsl_region.cxx#L944): attached WNs, current local STs, terminal owner, unique WNs and a body STID for output | **Legacy** for store/attachment; **preserve** scope, strict tree, type and definition validity. **Gap:** an arbitrary STID does not prove the right definition reaches every return. Reject detached, stale, foreign, ambiguous or conditionally undefined values. Absence of a store passes the ordinary store verifier, not the semantic gate. |
| [Value interface](../osprey/be/com/dsl_region.cxx#L386): collect native definitions and external first uses recursively; exactly one OUTPUT plus RESULT at ordinal zero, last native definition, no_alias=true | **Preserve** deterministic first-use order and actual designated result where required (v1 prefill/layer). **Gap:** prove definition before use, ownership, alias guarantees and all live-outs including logical operands, addresses, calls, returns and runtime projections. Do not impose this v1 ordinal rule on CNNs or state rows. |
| [State interfaces](../osprey/be/com/dsl_region.cxx#L640): abstract READ/INPUT xor MODIFY/INOUT, mutable state, uniqueness when declared, no duplicate ST; layer-owned requires unique MODIFY ordinal 0 or 1, nonempty local effects, no outside effect; increasing positions per state; read-only cannot modify | **Preserve** access kind and ordering. **Gap:** ordinal and distinct STs alone do not bind K versus V or authorize access. Check aliases, path order, required updates and every actual user against independently declared authority. A non-layer row can have no effects today. |
| [VHO](../osprey/be/vho/dsl_lower.cxx#L1893): recursively lower registered wrappers, consume and splice statements | **Legacy** only for old wrappers. **Preserve** execution order, ownership, source positions and native control boundaries. Reject partial rewrites; do not classify native REGIONs by pragma alone. C1 still owns teardown, including failure, deferred output and repeated PU lifetimes. |

At entry, select mandatory checks from typed contracts even at `-O0`.
Run them before optional PREOPT; recompute affected facts after clone,
redirection, re-emission and lowering. Compare independently reopened images.
Remove, move and rename descriptive comments: the outcome must not change.
Keep structured provenance and required legacy markers separate. VHO can
check declared call edges; only IPA may infer new cross-PU facts. Unsupported
optional patterns stay unoptimized. Missing required semantics must diagnose.

## Six contract decisions

The [producer](../osprey/torch2whirl/python/open64_dsc/interpreter.py)
has two CNN paths and distinct prefill and decode paths. The
[named verifier](../osprey/be/com/dsl_region.cxx#L802) specializes only
prefill v1 and decoder v1/v2. All six share the generic checks above.

**Why the REGION cannot define the ABI.** The [decode frontend](../osprey/torch2whirl/python/open64_dsc/interpreter.py#L5153)
requires six inputs for its two-layer profile: int64 tokens and position,
plus four FP32 BHSD cache tensors. It requires eval mode, equal head counts,
one token and a nonempty prefix below RoPE capacity. The frozen outer
REGION instead declares four INPUT rows, and each child declares two INOUT
rows. These lists describe different interfaces. Do not concatenate them
or equate their ordinals. Start with the actual entry bindings, follow
typed operands to state objects and compare the old rows only afterward.

| Contract and producer line | Present evidence and independent acceptance test |
| --- | --- |
| `cnn.basic_block.v1` 3415, 5640 | Generic checks, not a two-convolution verifier. DRR2: trace both Conv/BN paths through activation and residual merge, including identity versus projected shortcut, shape and stride. Inline: external uses and extra consumers. Callable: formal, actual, return or hidden result. Preserve the callee, not its wrapper. Test renamed modules, wrong same-shaped residual and an escaping private intermediate. DRR3 below gates FHE. |
| `cnn.bottleneck.v1` 5650, 6460 | FX class dispatch, generic checks only. **Missing image.** DRR2: prove reduction, spatial convolution and expansion, channel/kernel/stride changes, normalization, activations and shortcut origin at merge. Exercise identity and projection plus a lookalike with a different source. An unrelated legal CNN is not malformed. [CNN notes](DSL-WHIRL-CNN-REGION-CONTRACTS.md) are not a fixture. |
| `transformer.prefill.v1` 4007 | Source/module, first-use and result checks; embedding, at least one direct v1 child, then RMSNorm, Linear and OutputLogits, nothing trailing. DRR4: prove connected full-sequence dataflow excluding setup. Reject missing or disconnected layers, cached Attention, extra computation and wrong logits. |
| `transformer.decoder_layer.v1` 4335 | Source/module and decimal ordinal, value interface and [19 ordered definitions](../osprey/be/com/dsl_region.cxx#L462). DRR4: check actual norm -> Q/K/V -> reshape/transpose and both rotary operands -> Attention -> transpose/reshape -> projection/add -> norm -> two projections/SwiGLU -> projection/add. Verify both residual sources, next consumer and no cache. Swap equal-shaped operands without changing opcode order; require refusal. |
| `transformer.decode.v1` 4218 | Generic REGION checks, not a cached-chain verifier. DRR5: prove admitted token/position/cache inputs, per-layer connected cached Attention, prefix mask, append, valid lengths, logits and result protocol. Reject prefill masquerading as one-token decode, wrong axis, position, mask or result. |
| `transformer.decoder_layer.v2` 4714 | Source/module, decimal ordinal and exactly two layer-owned state rows; not the v1 topology or value verifier. DRR5: prove decode order, K and V operand-to-state roles, authorized reads and updates, result visibility and order. Reject swapped, missing, duplicate, escaping or cross-layer writes. Accept independent caches. **Block** removal if permission cannot be established independently of observed effects; a PU owner is not a layer owner. Retain runtime length, lease, epoch and publication checks. |

### Diagnostic coverage

[Registry](../osprey/common/ir_image/dsl_contract.cxx#L105) lists families,
not one diagnostic per predicate. Do not turn enumeration into coverage.

| Declared family | Obligations and observed dispatch |
| --- | --- |
| DDECODER101-102 | Prefill order, one activation, cache absent. REGION topology/interface failures use DOPC_LLAMA_TOPOLOGY, not a demonstrated emission of both registry IDs. |
| DDECODER201-204 | Decode order, K/V inputs and results, layer ownership, update order. REGION failures use DDECODE_STATE, DDECODE_ALIAS, DDECODE_ORDER or source-context DOPC_LLAMA_TOPOLOGY. Per-state statement order is not proof of correct operand roles. |
| DDECODE001-004 | Input, result, position, per-layer ownership and prefill stability. [Separate profile gate](../osprey/common/com/dsl_gatekeeper.cxx#L1488) diagnoses missing/unsupported profile (001) and position versus valid length (002). Registry lookup of 003 does not test rejection. Require explicit result/ownership negatives and unchanged prefill. |
| DKVCACHE001-004, DATTENTION201-204 | Profile checks nonzero dimensions, BHSD rank four, axis two, functional append, one token, equal Q/KV heads and output length increment (001/002 and 201/202 respectively); DROTARY202 checks capacity. Keep distinct role, identity, alias, read/write and location tests beyond those predicates. |

[Builder tests](../osprey/common/com/tests/dsl_builder_contract_test.cxx)
at 3965/3993, 4140-4188, 4248-4264 and 4770 distinguish topology errors,
registry inspection, profile negatives and effect order. Source inventory
is not a claim that the entire negative suite ran in DRR0.

## FHE comparison

Follow the [joint acceptance plan](FHE-CONSOLIDATED-IMPLEMENTATION-PLAN.md#dsl-region-retirement).
The five SYNC-6 receipts contain 136 verified manifest entries (45, 17,
33, 30, 11). The additional validation-fixes receipt has 559 verified
entries and includes the compatible reader and focused rewrite fixtures.
This verifies archived bytes, not new execution, numerical parity or
provider certification. D4 and D5 share a primary digest but not a receipt.

| Existing checkpoint | Required invariant and failure test |
| --- | --- |
| S6-0c `inputs/`, `logs/commands-full.txt`, producer command and policy manifests | Capture six PUs, nine calls, 129 actuals. Follow each callsite, semantic argument role, ordinal and PU-qualified value to its operand. Verify shape before and after conversion, payload and provenance. A same-shaped substitution or foreign ST must fail. Keep `cnn.basic_block.*` ABI roles and structured context, not just a comment. |
| Converted, interfaced, materialized and specialized inputs | Retain 13 physical Conv/BN definitions, 21 contextual folds and 19 ReLU contexts for this model. Only retire BN-only formals after all uses, addresses and projections are accounted for. Check schedule, bounds, key needs, layout, level, scale and precision before clone reuse. Reject stale call results; prove rollback. |
| S6-0c `traces/secure_resnet20.ckks_ops.T` through D3 CKKS2C and D4 `traces/secure_resnet20.public.T` | Ten specialized PUs and nine calls. Preserve one-to-many event order, redirects, single/group ABI, handle types, guards and success-path result stores. Reject real intermediate escapes and partial publication. Preserve *every* old binding on legacy inputs, including declaration-only escapes. |
| D5 codegen route, D6 provider-independent closure | Compare generated source and standard WHIRL with the same provider, numerical and client/server key boundaries. Keep missing-resource/coefficient and wrong-handle/ordinal negatives. Compiler closure does not certify encrypted execution. |

**Row-level comparison, not a count test.** In the new DRR0 receipt,
`fhe-arguments.tsv` joins each original call argument to the callee's
formal by (PU, original ordinal). For 80 retired formals, value, ST and
role agree with retirement records and no input row remains. The other
49 STs match legacy input rows. `fhe-results.tsv` joins each of nine
legacy outputs by (PU, ST) to a projected value and handle, then records
the D4 definition, load and result store lines. For PU <1,51>, value 3263
at <2,2286> projects to <2,33>, defined at 8763 and loaded at 8766 for the
store to <2,34> at 8767. These are textual joins, not path proofs. DRR3
must derive the bindings **without** the old rows before comparing them.

Keep the [expansion](../osprey/common/com/tests/dsl_ckks_expand_transaction_test.sh)
and [group lowering](../osprey/common/com/tests/dsl_native_group_lowering_contract_test.sh)
fixtures, including late failure and invalid terminal ST/attachment cases.
The old receipt's `evidence/after/` includes `ckks_expand_transaction`,
`native_standard_lowering_contract` and `native_group_lowering_contract`.
New tests must distinguish an external live use from a stale declaration.
No production REGION assertion changes before joint DRR3 review.

## Conditions for closing DRR0

1. Recover a real Bottleneck input or separately authorize a reference
   capture with the unchanged producer. Pin source, weights, exact options,
   target, mapped .B and independent .T. Resolve the other three captures'
   missing producer history by recovery, reproducible recapture or explicit
   acceptance as historical-input-only references.
2. Resolve the source-location and target-option discrepancies without
   weakening checks. Retain a paired mixed native/managed mapped input and
   its lowered output. Keep EH and MP compatibility tests in DRR7.
3. Review the independent profile selector and state-authority gaps with
   the DSL and FHE owners. Do not infer a missing contract from comments,
   tensor shape, observed users or the absence of WT_REGIONS. Record the
   decision before DRR1; this freeze does not close C1 or authorize deletion.
