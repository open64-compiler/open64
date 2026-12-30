# Torch2whirl Llama 2 Ingestion Plan

## Purpose

This is the torch2whirl-focused plan for ingesting a Llama 2 transformer model,
emitting native very-high-level DSL WHIRL, publishing external tensor data, and
producing a certified binary WHIRL artifact.  It is the focal point for
frontend implementation and peer discussion after the ResNet ingestion path.

Native operator definitions, tensor/type rules, regions, mapped-image tables,
gatekeeper behavior, logical printing, and VHO DSL lowering remain owned by
`doc/WHIRL-DSL-INFRASTRUCTURE.md`.  This plan consumes those contracts through
opaque builder handles and must not reproduce their physical representation in
Python.

## BLOCK and COMMENT migration

Pending [DRR4-5](../../doc/AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#dsl-region-retirement)
supersedes prefill, decode and both decoder-layer REGION production
requirements below. Keep embedding, ordered layers and logits in native
statements; emit descriptive module/layer notes. Preserve external definitions
before first use, explicit input/result bindings and source provenance.
Keep cache state and effects independent of comments. Switch cached decode
only after [ownership verification](../../doc/AI_compiler_optimization_design_v0.17.md#stateful-decode-gate)
survives mapped reopen and comment removal. Earlier REGION receipts remain
legacy regression inputs.

## Architectural References

The initial semantic reference is Meta's Llama 2 implementation:

- `https://github.com/meta-llama/llama/blob/main/llama/model.py`
- `https://github.com/meta-llama/llama`

The Meta repository is a semantic reference, not a source dependency.  Its
FairScale, CUDA, distributed-checkpoint, and mutable KV-cache requirements are
not imported into the first compiler fixture.

Hugging Face Transformers is a later interoperability reference:

- `https://github.com/huggingface/transformers/blob/main/src/transformers/models/llama/modeling_llama.py`

The first certification does not require `transformers`, network access, a
tokenizer, or licensed Llama 2 weights.

## Ownership Boundary

Torch2whirl owns:

1. A dependency-light PyTorch Llama 2 fixture and deterministic tiny profile.
2. PyTorch graph capture and traversal.
3. Mapping captured operations and modules to published common and transformer
   DSL operator contracts.
4. Static opcode attribute extraction and observed tensor descriptors.
5. Source module, layer, FX node, and source-position context.
6. State-dict discovery and deterministic external tensor publication.
7. Calls through opaque native builder value and region handles.
8. Frontend diagnostics, unsupported-construct failures, and artifact tests.

Torch2whirl does not own logical opcode allocation, WN layout, symbol or type
table mutation, RID/region image tables, gatekeeper rules, ELF sections,
mapped-image finalization, VHO lowering, or backend dispatch.

## First Certified Profile

The first profile is a small, static-shape, inference-only Llama 2 prefill:

| Property | Initial value |
| --- | --- |
| Vocabulary | 128 or 256 tokens |
| Hidden dimension | 32 or 64 |
| Decoder layers | 2 |
| Attention heads | 4 |
| KV heads | Equal to attention heads initially |
| Batch size | 1 |
| Sequence length | 8 |
| Element type | `float32` for activations and weights |
| Token type | Supported integer tensor type |
| KV cache | Disabled |
| Weights | Deterministic local initialization |
| Input | `input_ids` tensor |
| Output | Per-token logits |

The fixture belongs at:

```text
osprey/torch2whirl/python/tests/models/__init__.py
osprey/torch2whirl/python/tests/models/llama2_model.py
```

It preserves Llama 2 computation while using ordinary `torch.nn` and tensor
operations.  It must not import FairScale or allocate CUDA-only state.

## Semantic Preservation Rules

1. Keep token embedding, RMSNorm, rotary position encoding, attention, SwiGLU,
   residual paths, decoder-layer boundaries, and output logits recognizable in
   very-high-level WHIRL.
2. Use common operators only after their domain-independent contracts are
   sufficient.  Implementation similarity alone is not promotion.
3. Keep attention domain-visible until mask semantics, head layout, scale,
   position encoding, and cache mode pass the transformer gatekeeper.
4. Keep RMSNorm domain-visible until epsilon, reduction axes, scale tensor,
   accumulation type, and result rules are verified.
5. Represent decoder layers and the complete transformer with structured
   regions when the common region substrate contract is available.
6. Keep static operation parameters in opcode attributes.  Keep module paths,
   node names, diagnostics, pass ownership, and lowering hints in compiler
   metadata.
7. Intern complete tensor descriptors in the `TY` domain.  Python passes
   descriptor requests and receives opaque handles.
8. Do not decompose semantically rich transformer operations merely to fit the
   operators already available from ResNet.
9. Do not represent tokenizer behavior as tensor computation.  A future
   tokenizer contract belongs at the model boundary.
10. Do not model mutable KV cache as ordinary metadata.  Decode support waits
    for abstract-state and effect contracts.

## Proposed Operator Boundary

The exact names, versions, arities, attributes, and promotion state are not
frontend-owned.  The infrastructure plan must publish them before native use.
The initial operator census should classify the following needs.

Common substrate candidates:

```text
common.model_input
common.tensor_const
common.gather or a reviewed common embedding primitive
common.reshape
common.transpose
common.slice
common.concat
common.add
common.mul
common.matmul with batched contraction support
common.linear
common.silu
common.softmax
common.residual_add
common.output_logits
```

Transformer-domain candidates:

```text
transformer.input_tokens
transformer.token_embedding
transformer.rms_norm
transformer.rotary_embedding
transformer.causal_mask
transformer.attention
transformer.swiglu
transformer.decoder_layer contract
transformer.prefill region contract
```

Domain operators may lower to common substrate operations only after domain
verification.  For example, verified attention may lower to batched matmul,
softmax, and batched matmul while retaining source and contract evidence.

## Prefill Region And Attention Expression

Prefill is an execution mode over a prompt, not one tensor arithmetic
primitive.  Represent it with an `OPR_REGION` carrying a logical, versioned
`transformer.prefill` contract.  Do not create a monolithic prefill expression
whose operands hide the model body.

The first contract is a stateless full-sequence prompt evaluation:

```text
OPR_REGION transformer.prefill.v1
  input:  token_ids [B,S]
  result: logits [B,S,V]
  attr.execution_mode=full_sequence
  attr.mask_mode=causal
  attr.sequence_mode=static
  attr.cache_mode=none
```

The region body preserves the high-level expression operators and nested
decoder-layer regions:

```text
transformer.token_embedding
OPR_REGION transformer.decoder_layer.v1
  transformer.rms_norm
  common.linear                 # Q projection
  common.linear                 # K projection
  common.linear                 # V projection
  transformer.rotary_embedding # rotated Q
  transformer.rotary_embedding # rotated K
  transformer.attention
  common.linear                 # output projection
  common.residual_add
  transformer.rms_norm
  transformer.swiglu
  common.residual_add
...
transformer.rms_norm
common.linear
common.output_logits
```

`transformer.attention.v1` is a pure, single-result expression inside the
region.  Its direct operands are the rotated query, rotated key, and value:

```text
context = transformer.attention.v1(
    kid0=rotated_query,
    kid1=rotated_key,
    kid2=value)
```

Its reviewed static attributes should cover at least:

```text
attr.execution_mode=full_sequence
attr.mask_mode=causal
attr.head_layout=B,H,S,D
attr.query_heads=<positive integer>
attr.kv_heads=<positive integer>
attr.head_dim=<positive integer>
attr.scale_mode=inverse_sqrt_head_dim
attr.softmax_axis=-1
attr.softmax_accum_dtype=float32
attr.cache_mode=none
```

The result descriptor is `[B,H,S,D]`.  Before partial promotion, the
transformer gatekeeper verifies Q/K/V rank and dimensions, batch and sequence
compatibility, query-head/KV-head compatibility, mask policy, head layout,
scale, softmax axis and accumulation type, and the absence of state effects
when `cache_mode=none`.  Only then may VHO lower the expression to common
batched matmul, mask application, softmax, and batched matmul.

Apply rotary position encoding separately to Q and K so each expression has
one result.  The two nodes share the position/frequency contract but do not
introduce an artificial multiple-result operator.

Production prefill commonly initializes the K/V cache for later decoding.
That behavior is deliberately absent from `transformer.prefill.v1`.  A cached
prefill contract must be an additive, versioned extension with declared cache
state, read/modify effects, ordering, and region results.  It must not silently
broaden version 1 or hide cache mutation in compiler metadata.

## First Subagent Batch: Observable Discovery

The first torch2whirl subagent handoff covers L0 and L1 only.  It is deliberately
independent of new common/com implementation so the frontend can discover the
real PyTorch graph while the main agent reviews the resulting requirements.

### Scope

The subagent owns these deliverables:

```text
osprey/torch2whirl/python/tests/models/__init__.py
osprey/torch2whirl/python/tests/models/llama2_model.py
osprey/torch2whirl/python/tests/test_llama2_capture_optional.py
osprey/torch2whirl/python/tests/golden/llama2_prefill_fx.txt
osprey/torch2whirl/LLAMA2-OPERATOR-CENSUS.md
```

The exact test and golden filenames may follow an existing local convention if
one is established during implementation, but the human-readable census and a
machine-checked graph-drift artifact are required.

This batch must not:

1. Allocate or change logical DSL operator IDs or versions.
2. Add physical WN encodings, mapped-image rows, or ELF sections.
3. Implement speculative common/com operators.
4. Lower attention, RMSNorm, RoPE, or SwiGLU in Python.
5. Add mandatory FairScale, Transformers, CUDA, network, tokenizer, or licensed
   checkpoint dependencies.
6. Claim native Llama 2 ingestion or `.B` certification.

### Progress Dashboard

Progress is earned only when a checkpoint exit test passes.  Do not report a
partial checkpoint as complete.

| Checkpoint | Weight | Initial status | Review evidence |
| --- | ---: | --- | --- |
| D0: Record baseline and exact tiny configuration | 5% | complete | Baseline tests and configuration in `LLAMA2-OPERATOR-CENSUS.md` |
| D1: Implement deterministic tiny Llama 2 fixture | 20% | complete | `python/tests/models/llama2_model.py` |
| D2: Pass eager shape/dtype/repeatability tests | 15% | complete | Docker `python_torch_test` ran 32 tests OK |
| D3: Capture and normalize the real PyTorch graph | 20% | complete | `python/tests/golden/llama2_prefill_fx.txt` |
| D4: Complete semantic operator census | 25% | complete | `LLAMA2-OPERATOR-CENSUS.md` has one row per FX node |
| D5: Add and pass graph/census drift tests | 10% | complete | Focused Llama test ran 6 tests OK; Docker torch lane ran 35 tests OK |
| D6: Publish main-infrastructure handoff | 5% | complete | Structured handoff in `LLAMA2-OPERATOR-CENSUS.md` |

The batch is 100% complete only after D0-D6 pass.  The percentage is the sum of
completed checkpoint weights, not an estimate of effort spent.

Second frontend batch status, L2-L7:

| Gate | Status | Evidence |
| --- | --- | --- |
| L0 | complete | Dependency-light deterministic tiny Llama 2 fixture and eager no-cache tests |
| L1 | complete | Normalized FX golden graph, classified operator census, and drift detection |
| L2 | complete | Native `input_ids` model input, `transformer.token_embedding.v1`, deterministic `llama2.safetensors` payloads |
| L3 | complete | `transformer.rms_norm.v1` and `transformer.rotary_embedding.v1` visible in `ir_b2a -st -src` |
| L4 | complete | Certified `transformer.attention.v1` full-sequence causal no-cache expression |
| L5 | complete | Nested `transformer.decoder_layer.v1` regions, exact residual/SwiGLU topology, source/module metadata |
| L6 | complete | Standalone native `torch2whirl` produced `llama2.B`, `llama2.safetensors`, and `llama2.T` across a process boundary |
| L7 | complete | `openpy -keep -O0` passed with external constants emitted before the prefill REGION; binary and post-VHO traces are retained separately on case-insensitive hosts |

Retained standalone evidence from this batch:

```text
<open64-source-root>/artifacts/torch2whirl/llama2-prefill/llama2_model.py
<open64-source-root>/artifacts/torch2whirl/llama2-prefill/llama2.B
<open64-source-root>/artifacts/torch2whirl/llama2-prefill/llama2.safetensors
<open64-source-root>/artifacts/torch2whirl/llama2-prefill/llama2.T
```

### Required Status Updates

At kickoff and after every checkpoint, update this dashboard on the subagent
branch and report:

1. Completed checkpoint and cumulative percentage.
2. Files added or changed.
3. Exact commands run and their result.
4. Paths to the model, normalized graph, census, and any retained diagnostics.
5. Newly discovered PyTorch node forms or semantic ambiguities.
6. Infrastructure contracts requested from the main agent.
7. Current blockers, without adding a frontend workaround.

Use one reviewable commit for D0-D2, one for D3-D5, and one for D6 unless a
failing capture requires a smaller diagnostic commit.  Push each completed
commit so progress is visible outside the subagent session.

### D0-D2 Exit Contract

The fixture must use ordinary PyTorch operations, deterministic initialization,
and the first certified profile in this document.  Eager tests must verify:

1. Input IDs have the selected supported integer dtype and shape `[1,8]`.
2. Logits have shape `[1,8,vocab_size]` and the selected floating dtype.
3. Repeated inference with the same model and input is identical.
4. The model is in evaluation mode and performs no training mutation.
5. The first profile allocates or updates no KV cache.
6. All parameters are discoverable through the state dict.

### D3-D5 Exit Contract

Capture with the frontend mechanism that torch2whirl intends to support.  The
normalized graph artifact must remove unstable object addresses while
preserving node order, target, ordered dependencies, source/module context,
and observed tensor descriptors.

The census contains one row per captured node with:

```text
ordinal
framework node kind
framework target
source/module path
ordered operands
input and result dtype/rank/shape
static parameters
external tensor references
semantic classification
proposed DSL contract
reason for preserving, promoting, or rejecting the node
```

The census must distinguish semantic model constructs from incidental PyTorch
decomposition.  It must explicitly report how embedding, RMSNorm, Q/K/V
projection, RoPE, causal masking, attention, SwiGLU, residuals, decoder-layer
boundaries, and final logits appear in the captured graph.

### D6 Main-Agent Handoff

The final report groups requirements into:

1. Existing native contracts that can be reused unchanged.
2. Existing contracts that appear insufficient and why.
3. Proposed new common-substrate contracts.
4. Proposed transformer expression contracts.
5. Proposed prefill and decoder-layer region contracts.
6. Required tensor descriptor, source-position, external-data, or region APIs.
7. State/effect requirements deferred from the no-cache profile.
8. Unsupported graph forms and stable diagnostics.

The report is a proposal for common/com review, not authority to allocate an
opcode or change binary WHIRL.  The main agent uses it to close infrastructure
item 22 and open the reviewed native implementation gates.

## Frontend Queue

### L0: Freeze The Fixture And Reference Contract

- [x] Add the tiny dependency-light Llama 2 model under `python/tests/models`.
- [x] Record the exact model configuration and deterministic initialization.
- [x] Add eager PyTorch tests for shape, dtype, repeatability, and inference
  mode.
- [x] Document intentional differences from Meta's runtime implementation.
- [x] Keep real checkpoints and tokenizers outside the repository.

Exit gate: peers can review one stable model without downloading dependencies
or licensed data.

### L1: Capture And Operator Census

- [x] Capture the tiny model with the selected PyTorch graph mechanism.
- [x] Produce a stable, reviewable census of call-module, call-function,
  call-method, view, indexing, and scalar operations.
- [x] Associate every captured node with a proposed common operator,
  transformer operator, static constant, or explicit unsupported diagnostic.
- [x] Separate compiler-required semantics from PyTorch implementation noise.
- [x] Add a census drift test so PyTorch version changes cannot silently alter
  ingestion.

Exit gate: every node is classified before adding broad mappings.

### L2: Tokens, Embedding, And External Weights

- [x] Emit `input_ids` through a typed model-input boundary.
- [x] Publish embedding and projection weights through deterministic external
  tensor references and the existing safetensors side-file contract.
- [x] Emit token embedding through the published transformer/common contract.
- [x] Preserve integer index type and embedding result tensor descriptors.
- [x] Reject unsupported index dtypes, out-of-contract ranks, and inconsistent
  vocabulary dimensions before finalization.

Exit gate: token IDs produce a native embedded activation without Python-owned
WHIRL structure.

### L3: RMSNorm And Rotary Position Encoding

- [x] Map both RMSNorm instances in each decoder layer and the final RMSNorm.
- [x] Preserve epsilon, axes, scale, accumulation type, and source-layer
  identity under the published contract.
- [x] Map rotary position encoding without erasing paired-dimension and
  position semantics through premature view lowering.
- [x] Verify rank, head dimension, position range, and descriptor propagation.

Exit gate: normalized Q/K inputs retain valid rotary semantics in native DSL
WHIRL.

### L4: Prefill Attention

- [x] Emit Q, K, V, and output projections with ordered operand dependencies.
- [x] Preserve batch, sequence, head, KV-head, and head-dimension meaning.
- [x] Emit the pure `transformer.attention.v1` expression with a causal,
  full-sequence, no-cache contract.
- [x] Map attention score contraction, mask application, softmax, value
  contraction, and output projection through the approved domain/common
  boundary.
- [x] Reject KV-cache mutation, unsupported grouped-query attention, dynamic
  sequence shape, and unsupported masks in the first profile.

Exit gate: one complete native prefill-attention block passes the transformer
gatekeeper and is visible logically in `ir_b2a -st -src`.

### L5: SwiGLU, Residuals, And Decoder Layer

- [x] Emit the gate and up projections, SiLU, elementwise multiply, and down
  projection while retaining the SwiGLU semantic contract.
- [x] Preserve both residual additions and their exact-shape requirements.
- [x] Create one decoder-layer region with declared inputs, results, source
  position, and a versioned transformer contract.
- [x] Verify all values used outside the region are declared through its
  interface and use outer-owned no-alias result temporaries.

Exit gate: one decoder layer is a certified structured region rather than an
unstructured list of implementation-level operations.

### L6: Complete Tiny Llama 2 Artifact

- [x] Emit embedding, both decoder layers, final RMSNorm, output projection,
  and output-logits boundary.
- [x] Enclose the model in `transformer.prefill.v1`, preserve decoder-layer
  order, and retain nested decoder-layer regions.
- [x] Run native verification before mapped-image finalization.
- [x] Publish `llama2.B` and `llama2.safetensors` atomically.
- [x] Reopen the artifact in a separate process.
- [x] Preserve `llama2.T` from `ir_b2a -st -src llama2.B llama2.T` for human
  review.

Exit gate: the complete tiny prefill model is a stable, inspectable binary
WHIRL artifact after the Python producer exits.

### L7: Driver And O0 Certification

- [x] Run the tiny fixture through `openpy -keep llama2_model.py`.
- [x] Confirm the retained `.B` artifact is the same frontend boundary used by
  the standalone tool.
- [x] Confirm `VHO_DSL_Lower_Driver()` consumes every executable transformer
  and common DSL value before canonical optimization.
- [x] Preserve the logical post-lowering trace required by the driver contract.
- [x] Prove no Python, PyTorch, frontend bridge, or backend CG dependency is
  required to consume the completed `.B` file.

Exit gate: static Llama 2 prefill completes the same `-O0` pipeline contract as
the stable ResNet path.

### L8: Optional Hugging Face Parity

- [ ] Add a separately gated test using a locally constructed tiny
  `LlamaConfig` with random weights and no network access.
- [ ] Pin the optional Transformers version in the Docker test environment.
- [ ] Compare eager results, captured semantic topology, descriptors, and
  external tensor mapping against the local fixture.
- [ ] Keep this lane optional; it must not become a production frontend
  dependency.

Exit gate: the local fixture and a widely used Llama frontend agree at the
published ingestion boundary.

### L9A: Decode Observable Discovery

The frontend-only decode discovery batch is complete. It deliberately precedes
native contract allocation so common/com review is based on an observed source
graph rather than speculative frontend lowering.

| Checkpoint | Status | Evidence |
| --- | --- | --- |
| K0: Freeze deterministic single-token decode profile | complete | Configuration in `LLAMA2-DECODE-OPERATOR-CENSUS.md` |
| K1: Publish explicit source-model sample-input protocol | complete | Six ordered inputs in `python/tests/models/llama2_decode_model.py` |
| K2: Verify eager cache read/append/update behavior | complete | Focused Docker test passed three eager tests |
| K3: Capture and normalize decode FX graph | complete | `python/tests/golden/llama2_decode_fx.txt` contains 142 nodes |
| K4: Add graph and semantic-census drift checks | complete | Focused Docker test passed four FX/census tests |
| K5: Publish native/common contract handoff | complete | `LLAMA2-DECODE-OPERATOR-CENSUS.md` |

Observed profile:

1. One `int64[1,1]` token and one `int64[1]` cache-position input.
2. Explicit per-layer K/V cache inputs shaped `[1,4,3,8]`.
3. RoPE cosine and sine selected at the cache position.
4. Cached attention scores shaped `[1,4,1,4]`.
5. Functional K/V append on sequence axis 2, returning updated caches shaped
   `[1,4,4,8]` without mutating source inputs or model state.
6. A flat source result containing logits plus four updated caches.

This batch adds no DSL opcode, common/com implementation, WHIRL encoding, or
frontend lowering workaround. The certified prefill fixture, golden, native
emission, and process-boundary path remain unchanged.

### L9: Decode And KV Cache Native Ingestion

- [x] Complete frontend observable discovery for cache position, RoPE
  position, cached attention shape, and functional cache append/update.
- [x] Start native emission only after common abstract-state effects, region
  interfaces, and transformer cache contracts are approved.
- [x] Represent cache storage as declared state with read/modify edges, not
  tensor metadata.
- [x] Certify the complete deterministic `llama2_decode_model.py` artifact
  across a process boundary with a separate `ir_b2a -st -src` reopen.
- [ ] Add grouped-query attention and other cache storage policies only through
  incremental reviewed profiles.
- [x] Keep prefill-only source, golden artifacts, v1 RoPE, v1 attention,
  decoder-layer-v1, and prefill artifacts behaviorally unchanged.

Item #29 stage 4 frontend status: complete on top of
`codex/llama2-decode-infrastructure` commit `82925117`.  The torch2whirl
emitter now recognizes the deterministic single-token decode fixture, emits an
outer `transformer.decode.v1` region, emits two
`transformer.decoder_layer.v2` child regions, and keeps cache mutation in
opaque abstract state:

1. Source inputs are ordered `input_ids`, `cache_position`,
   `layer0_key_cache`, `layer0_value_cache`, `layer1_key_cache`,
   `layer1_value_cache`.
2. Each decoder layer declares `layer<N>.key_cache` and
   `layer<N>.value_cache` as distinct `STATE_MUTABLE_BUFFER` state objects with
   `STATE_UNIQUE_OWNERSHIP`.
3. Decoder-layer-v2 state interfaces declare key cache ordinal 0 and value
   cache ordinal 1 with `STATE_EFFECT_MODIFY` and
   `REGION_STATE_UNIQUE_OWNERSHIP | REGION_STATE_LAYER_OWNED`.
4. `transformer.rotary_embedding.v2` uses four operands: query/key tensor,
   cosine table, sine table, and explicit `cache_position`.
5. `transformer.attention.v2` uses three operands: positioned query, key cache,
   and value cache.  It carries
   `attr.execution_mode=single_token_decode`,
   `attr.mask_mode=implicit_prefix_causal`,
   `attr.cache_mode=functional_append`, and
   `attr.cache_sequence_axis=2`.
6. The two MODIFY effects for each layer attach to that layer's cached
   attention value and remain inside the owning decoder-layer-v2 region.

Item #29 stage 5 frontend status: complete for native artifact certification.
The `llama2_decode_native_ir_tools_smoke` target now runs the standalone
`torch2whirl` executable as a separate process, emits `llama2_decode.B` and
`llama2_decode.safetensors`, exits Python, and reopens the `.B` with a separate
`ir_b2a -st -src llama2_decode.B llama2_decode.T` process.  The machine checks
require:

1. One `transformer.decode.v1` outer region and exactly two
   `transformer.decoder_layer.v2` child regions.
2. Four `transformer.rotary_embedding.v2` values with explicit
   `cache_position` as kid3 and `attr.position_mode=explicit_operand`.
3. Two `transformer.attention.v2` values with
   `attr.cache_mode=functional_append` and `attr.cache_sequence_axis=2`.
4. Four distinct mutable state objects in order:
   `layer0.key_cache`, `layer0.value_cache`, `layer1.key_cache`,
   `layer1.value_cache`.
5. Four ordered MODIFY effects, two for each cached-attention value.
6. Four decoder-layer state interface rows with `roles=0x4 flags=0x1b`,
   proving MODIFY, unique ownership, and layer-owned state flags.
7. Source path and line evidence for `llama2_decode_model.py`.
8. No exposed private physical `OPR_DSL ` escape text, `MDSL ` spelling, or
   `OPC_MDSL` encoding text.

The smoke also runs an unsupported grouped-query decode fixture, verifies a
stable diagnostic, preserves the failure log, and checks that no partial
`llama2_decode_bad_gqa.B` artifact remains.

Retained decode evidence from the Docker lane:

```text
<open64-source-root>/artifacts/torch2whirl/llama2-decode/llama2_decode.B
<open64-source-root>/artifacts/torch2whirl/llama2-decode/llama2_decode.safetensors
<open64-source-root>/artifacts/torch2whirl/llama2-decode/llama2_decode.T
<open64-source-root>/artifacts/torch2whirl/llama2-decode/llama2_decode_driver.log
<open64-source-root>/artifacts/torch2whirl/llama2-decode/llama2_decode_bad_gqa.log
```

Exit gate: stateful decode is an additive, versioned extension to the certified
prefill profile.

## Main-Infrastructure Dependencies

| Frontend gate | Required infrastructure |
| --- | --- |
| L0-L1 | No new native operator implementation |
| L2 | Integer tensor inputs and reviewed embedding/gather contract |
| L3 | Native RMSNorm and rotary contracts, descriptor rules |
| L4 | Batched matmul, broadcast/mask, softmax, attention gatekeeper |
| L5 | Mul/SiLU plus structured region construction and verification |
| L6 | Complete mapped-image, printer, reader, and gatekeeper coverage |
| L7 | VHO DSL lowering and standard driver integration |
| L8 | No additional compiler contract unless parity finds a gap |
| L9 | Abstract-state effects and versioned KV-cache semantics |

Frontend work may proceed against capture/census tests while a required native
gate is under review.  Native certification must not claim completion until the
corresponding infrastructure contract and test are available.

## Artifact And Review Contract

The standard standalone review flow is:

```sh
torch2whirl llama2_model.py \
  --entry forward \
  --backend native \
  --sample-input int-shape:1,8 \
  --output llama2.B

ir_b2a -st -src llama2.B llama2.T
```

For standalone use, `int-shape:<dims>` creates an `int64` token tensor.  For
driver use, the source model may define `open64_sample_inputs()` or
`create_open64_sample_inputs()`.  When present, torch2whirl uses that provider
instead of any generic `--sample-input` descriptor passed by `openpy`; this
lets `openpy -keep llama2_model.py` work without filename heuristics and
without breaking ResNet's `shape:1,3,224,224` fallback.

The output stem owns the artifact family:

```text
llama2.B
llama2.safetensors
llama2.T
```

Tests clean stale artifacts before a run, preserve the new artifacts in a host
mounted directory after success or failure, and report their paths for human
inspection.

## Multiple-PU Callable Boundary

Status: opt-in frontend certification is available for the first tiny Llama
callable-boundary artifacts.  `--single-pu` remains the default flattened
semantic operator baseline.  `--multiple-pu` selects the alternative
class-centric layout and currently certifies real call boundaries from
`TinyLlama2ForCausalLM` to reachable `TinyRMSNorm` and
`TinyLlama2FeedForward` PUs.

### Current Certified Boundary

The certified boundary is intentionally incremental:

```text
TinyLlama2ForCausalLM
  formal 0: model_hidden
  formal 1: model_norm_scale
  formal 2: model_ffn_gate_weight
  formal 3: model_ffn_up_weight
  formal 4: model_ffn_down_weight
  call: TinyRMSNorm(model_hidden, model_norm_scale)
  call: TinyLlama2FeedForward(
    norm_call_result,
    model_ffn_gate_weight,
    model_ffn_up_weight,
    model_ffn_down_weight)
  result 0: ffn_call_result -> model_result

TinyRMSNorm
  formal 0: hidden_states
  formal 1: rms_norm_scale
  body: transformer.rms_norm.v1(hidden_states, rms_norm_scale)
  result 0: normalized_result

TinyLlama2FeedForward
  formal 0: ffn_hidden_states
  formal 1: ffn_gate_weight
  formal 2: ffn_up_weight
  formal 3: ffn_down_weight
  body:
    common.linear.v3(ffn_hidden_states, ffn_gate_weight)
    common.linear.v3(ffn_hidden_states, ffn_up_weight)
    transformer.swiglu.v1(gate_projection, up_projection)
    common.linear.v3(swiglu, ffn_down_weight)
  result 0: ffn_output
```

The `TinyRMSNorm` callee body now emits the reviewed
`transformer.rms_norm.v1` semantics with ordered `hidden_states` and
`rms_norm_scale` formals.  It no longer uses the temporary demonstration
`common.add` body.

The certified smoke command is:

```sh
torch2whirl llama2_model.py \
  --entry forward \
  --backend native \
  --multiple-pu \
  --sample-input int-shape:1,8 \
  --output llama2_multi_pu.B

ir_b2a -st -src llama2_multi_pu.B llama2_multi_pu.T
```

Machine checks require:

1. Exactly two real class-named `FUNC_ENTRY` records:
   `TinyRMSNorm` and `TinyLlama2ForCausalLM`.
2. Independent local `IDNAME` symbols, including repeated local symbol
   indices disambiguated by `owner_pu` metadata.
3. `transformer.rms_norm.v1` evidence in the `TinyRMSNorm` callee:
   operands `hidden_states` and `rms_norm_scale`, attributes
   `attr.axis=-1`, `attr.epsilon=1e-05`, and
   `attr.accum_dtype=float32`.
4. A standard `VCALL TinyRMSNorm` in the caller.
5. Read-only `PARM` nodes for `model_hidden` and `model_norm_scale`.
6. An out `PARM` node for `norm_call_result`.
7. Source evidence for the class body and callsite in `ir_b2a -st -src`.
8. The retained `__WHIRL_DSL_CALL__` logical call comment with callee,
   canonical class name, instance path, context identity, and call ordinal.
9. Native `DSL PU Source Identity Table` evidence for both emitted PUs:
   `TinyRMSNorm.forward` and `TinyLlama2ForCausalLM.forward`.
10. Native `DSL Callsite Metadata Table` evidence for the call edge, including
    caller PU, callee PU, class, instance path, context identity, and source
    ordinal.
11. No frontend-visible physical escape text such as private `OPR_DSL`,
   `MDSL`, or `OPC_MDSL` encodings.

The Python frontend keeps all PU, value, call, formal, and result objects
opaque.  It does not pass callee-local `DSL_BUILDER_VALUE` handles across PU
boundaries.

Retained evidence from the Docker lane:

```text
/private/tmp/open64-torch2whirl-torch-test/test-artifacts/llama2-multi-pu/llama2_multi_pu.B
/private/tmp/open64-torch2whirl-torch-test/test-artifacts/llama2-multi-pu/llama2_multi_pu.T
/private/tmp/open64-torch2whirl-torch-test/test-artifacts/llama2-multi-pu/llama2_multi_pu_driver.log
```

### Import And Declaration Identity Work

The next refinement is to make the multiple-PU artifact preserve enough
Python declaration identity for reviewers to connect the WHIRL PUs back to
the source model, not only to the emitted DSL operator body.

For each emitted Python-defined class callable, preserve:

1. Canonical class definition name, for example
   `models.llama2_model.TinyRMSNorm`.
2. Callable identity, currently the class `forward` body captured from the
   source fixture.
3. Import/declaration identity from the existing reachable callable census,
   including imported spelling when available.
4. Source file, class definition line, method body line, and callsite line.
5. Instance path in the model object graph, for example `norm`,
   `layers.0.attention_norm`, or `layers.1.feed_forward`.
6. Context identity for the specific call edge, for example
   `TinyLlama2ForCausalLM.norm`.
7. Class state ownership: parameters, buffers, scalar attributes, and any
   derived semantic formals introduced at the PU boundary.
8. The mapping from Python class state to WHIRL formals.  For `TinyRMSNorm`,
   `self.weight` must be visible as the source of `rms_norm_scale`.
9. Context-sensitive call records for repeated uses of the same Python
   definition.  Repeated `TinyRMSNorm` calls are separate call contexts, not
   operator versions and not duplicate class definitions.

Do not encode missing declaration identity into tensor descriptors or DSL
operator attributes as a workaround.  If the native call comment or metadata
surface cannot represent a required field, report the precise missing API to
the infrastructure task.

### Import-Support Progress Dashboard

This queue consolidates the active import work and ties it to the protocol in
`doc/TORCH2WHIRL-WHIRL-DSL-API-CONTRACT.md`.  Import support starts as
frontend discovery and manifest/review evidence.  It becomes a main-agent API
request only after the frontend proves that a source-language identity field
must persist in binary WHIRL and appear in `ir_b2a -st -src`.

| Item | Owner | Protocol phase | Status | Exit evidence |
| --- | --- | --- | --- | --- |
| I0: Consolidate import plan and protocol gates | torch2whirl | Discovery | complete | This dashboard and protocol checklist |
| I1: Strengthen import discovery tests | torch2whirl | Discovery | complete | Tests cover `import module`, `from module import X`, aliases, re-export aliases, imported classes, imported helpers, and stable unsupported diagnostics |
| I2: Build reachable import resolver | torch2whirl | Discovery | complete | Reachable callable census maps imports to Python definition identity, class instance paths, call contexts, and class-state/formal evidence |
| I3: Extend manifest and review evidence | torch2whirl | Discovery | complete | Manifest records imported spelling, defining module, importing module, source lines, alias facts, reachable instances, diagnostics, and class-state mapping |
| I4: Extend `torch2whirl-filt` import explanations | torch2whirl | Discovery | complete | Filter output explains imported spelling, alias chains, defining/importing modules, re-export sources, and declaration kind |
| I5: Decide whether durable IR import metadata is required | torch2whirl + main | Contract request | complete | No native API request is justified for import spelling alone; frontend manifest/filter evidence is sufficient for current review |
| I6: Bind published native import metadata API | torch2whirl | Frontend binding | not required | Reserved for a future clean native commit if durable import metadata is promoted into binary WHIRL |
| I7: Certify import-aware frontend artifacts | torch2whirl | Certification | complete | Mock artifact manifest retains import evidence; Docker torch/native lanes pass without changing certified `.B`/`.T` semantics |
| I8: Add imported tiny-Llama fixture | torch2whirl | Discovery | complete | `llama2_imported_model.py` exercises direct and transitive imported Llama class identity without perturbing `llama2_model.py` |

Current decision:

1. I1-I4 are implemented as frontend-only work.
2. Do not request a native API merely to mirror Python import syntax.
3. No import-metadata native API is requested at this point.  Request one only
   if review, certification, or downstream IPA/inliner visibility needs import
   identity inside durable IR.
4. Keep import identity separate from tensor type equality, DSL operator
   attributes, and lowering semantics unless common/com explicitly promotes a
   field into one of those contracts.

Candidate frontend-only evidence fields:

```text
imported_spelling
alias_chain
defining_module
importing_module
reexport_source
declaration_kind
definition_file
definition_line
method_file
method_line
instance_path
context_identity
class_state_members
state_to_formal_mapping
```

Unsupported or ambiguous import patterns must fail with stable diagnostics
until their semantics are reviewed.  Initial negative cases include dynamic
`__import__`, monkey-patched callables, source-less native extension callables,
ambiguous re-exports, import-cycle identity conflicts, and wildcard imports
whose selected binding cannot be traced to a unique Python definition.

### API-Contract Protocol Validation

The import work validates the protocol in
`doc/TORCH2WHIRL-WHIRL-DSL-API-CONTRACT.md` as follows:

| Protocol step | Validation for import work |
| --- | --- |
| Frontend discovery | I1-I4 must produce fixture coverage, a reachable callable/import census, manifest evidence, and stable diagnostics before common/com is asked to add anything |
| Contract request | If durable IR is needed, the request must use the API-contract handoff template and list source pattern, semantic fields, `.B` lifetime, `ir_b2a -st -src` evidence, gatekeeper needs, diagnostics, and desired opaque signatures |
| Main/common implementation | The main agent owns any new `DSL_Builder_*` API, mapped-image persistence, gatekeeper checks, logical printing, and native producer/consumer tests |
| Frontend binding | Torch2whirl consumes only a clean native commit and binds through opaque `Open64_DSC_*`, `_whirl`, `WhirlBackend`, and `WhirlBuilder` layers |
| Certification | Acceptance requires standalone `torch2whirl`, retained `.B`/side files, separate-process `ir_b2a -st -src`, logical evidence, negative failures before a usable `.B`, `git diff --check`, no-tab scan, and backend-isolation scan |
| PR dependency | If common/com changes are required, use stacked PRs with the native PR first and the torch2whirl PR reviewed while stacked on that branch |

Protocol status:

1. The current native APIs already cover PU identity, callsite identity,
   source files/lines, value metadata, and symbol metadata.
2. Import support has completed the frontend discovery and certification pass
   for manifest, mock artifact, filter, and Docker regression evidence without
   main-agent work.
3. No durable import-metadata API request is justified yet.  The next
   import-specific blocker would be a review requirement that imported
   spelling, alias chains, or transitive declaration identity appear after
   binary `.B` reopen in `ir_b2a -st -src`.
4. The already known non-import native gap remains operator-result
   materialization for inter-PU call actuals and top-level operator-result
   returns.  Keep that as a separate API request from import identity.

### Expansion Invariants

Every incremental multiple-PU step must preserve these rules:

1. `--single-pu` remains the default and must produce the existing flattened
   prefill artifact.
2. `--multiple-pu` is opt-in and must add only one reviewed callable boundary
   per commit unless the change is purely mechanical test plumbing.
3. Each emitted PU must contain a real reviewed semantic body.  Do not emit
   empty, decorative, census-only, or placeholder PUs.
4. PU identity is class-centric, not the generic method name `forward`.
5. Repeated calls to one Python definition are represented by call-context
   metadata, not by changing operator versions.
6. Callee-local values never cross PU boundaries.  Use formals, result slots,
   `DSL_Builder_Create_PU_Call`, and `DSL_Builder_Get_PU_Call_Result`.
7. Activation, K cache, V cache, logits, and other multi-result values are
   ordered named result slots with semantic roles, not a generic tuple type.
8. Python bindings remain opaque and must not inspect WN layout, ST entries,
   mapped-image tables, physical `OPR_DSL` records, or backend lowering state.
9. Unsupported or ambiguous boundaries fail with a stable diagnostic before
   a usable `.B` is accepted.
10. Every step retains a `.B`, an `ir_b2a -st -src` `.T`, and enough log
    evidence to reproduce the exact command.

### Boundary Expansion Queue

Expand from the current certified `TinyRMSNorm` boundary in this order.

1. `TinyRMSNorm` declaration identity
   - Status: complete in the frontend branch.
   - Keep the existing two-PU topology.
   - Reviewable metadata connects `rms_norm_scale` to
     `TinyRMSNorm.weight` through `source_parameter`,
     `source_class_state`, and `source_instance_state`.
   - The artifact preserves canonical class, callable identity, instance
     path, call context, source file/line, scalar `eps`, and PyTorch
     `training` state.
   - Machine checks require exactly two `FUNC_ENTRY` records, one
     `VCALL TinyRMSNorm`, `transformer.rms_norm.v1`, declaration metadata,
     native PU source identity table entries, native callsite metadata, and
     the `TinyRMSNorm.weight` state mapping.
   - The single-PU prefill artifact lane passes unchanged.

2. `TinyLlama2FeedForward`
   - Status: complete in the frontend branch pending continued expansion to
     later callable boundaries.
   - Introduces a real PU for the feed-forward class.
   - Body must match the single-PU semantic sequence:
     `common.linear.v3` gate projection, `common.linear.v3` up projection,
     fused `transformer.swiglu.v1(attr.activation=silu)`, and
     `common.linear.v3` down projection.
   - Formals include activation plus the ordered gate, up, and down weights.
   - Result slot: feed-forward activation.
   - The current step certifies the first reachable context
     `layers.0.feed_forward`; later decoder-layer expansion must distinguish
     `layers.0.feed_forward` and `layers.1.feed_forward` as separate call
     contexts of the same class definition.
   - Machine checks require exactly three `FUNC_ENTRY` records, two retained
     `__WHIRL_DSL_CALL__` comments, `VCALL TinyRMSNorm`,
     `VCALL TinyLlama2FeedForward`, `common.linear`,
     `transformer.swiglu`, three ordered feed-forward weight formals,
     caller-owned call result evidence, source positions, owner-PU metadata,
     native PU source identity table entries, native callsite metadata, and
     the `TinyLlama2FeedForward.{gate_proj,up_proj,down_proj}.weight` state
     mappings.
   - Retained `.B`/`.T` artifacts remain under the standard
     `llama2-multi-pu` artifact directory so reviewers can compare the
     incremental trace against the previous RMSNorm-only evidence.

3. `TinyRotaryEmbedding`
   - Status: complete in the frontend branch pending the later attention
     boundary that will place the rotary call in its natural nested context.
   - Introduces a real PU for the rotary embedding class.
   - Body must match prefill `transformer.rotary_embedding.v1` semantics.
   - Formals include the BHSD query/key value plus cosine and sine tables.
   - Preserves scalar configuration and attrs:
     `head_layout=BHSD`, `sequence_axis=2`, `feature_axis=3`,
     `pairing=half_split`, and static position mode for prefill.
   - The current step certifies the first reachable context
     `layers.0.attention.rotary`; the later attention expansion must
     distinguish both query/key uses and both decoder-layer instances as
     separate call contexts of the same class definition.
   - Machine checks require exactly four `FUNC_ENTRY` records, three retained
     `__WHIRL_DSL_CALL__` comments, `VCALL TinyRotaryEmbedding`,
     `transformer.rotary_embedding.v1`, ordered `rotary_value`,
     `rotary_cos`, and `rotary_sin` formals, source positions, owner-PU
     metadata, native PU source identity table entries, native callsite
     metadata, and the `TinyRotaryEmbedding.{cos,sin}` buffer state mappings.
   - Decode rotary v2 remains a separate later step unless the batch
     explicitly targets decode.

4. `TinyLlama2Attention`
   - Status: complete for a certifiable real Attention PU body.
   - Introduces a real PU for the attention class.
   - Body preserves q/k/v/o projections, reshape/transpose layout
     operators, rotary calls, `transformer.attention.v1`, and output
     projection in the same semantic order as the single-PU baseline.
   - Formals include activation, projection weights, rotary cosine table, and
     rotary sine table.
   - Result slot: attention output activation.
   - After PR #87, the Attention PU uses real inter-PU calls to
     `TinyRotaryEmbedding` for both query and key RoPE.  The two callsites
     share the same Python definition and instance path while preserving
     distinct context identities:
     `TinyLlama2ForCausalLM.layers.0.attention.rotary.query` and
     `TinyLlama2ForCausalLM.layers.0.attention.rotary.key`.
   - Boundary-producing q/k transpose results are typed with the same
     representation contract as the rotary-value formal so native call
     materialization can pass them by reference without Python inspecting WN
     or ST layout.
   - No grouped-query, paged-cache, decode-cache, or dynamic-shape behavior
     enters the prefill boundary.

5. `TinyLlama2DecoderLayer`
   - Status: complete for a certifiable real DecoderLayer PU body.
   - Introduces a real PU for the decoder layer class.
   - Body preserves attention norm, attention call, residual add, FFN
     norm, feed-forward semantics, and final residual add.
   - Formals include layer input plus all layer-owned weights/tables
     needed by child calls.
   - Result slot: layer output activation.
   - Top-level call contexts distinguish `layers.0` and `layers.1` while
     sharing the same Python class definition identity.
   - After PR #87, the DecoderLayer PU uses real call edges for all reviewed
     child callable boundaries: pre-attention RMSNorm, Attention,
     post-residual FFN RMSNorm, and FeedForward.  The post-residual activation
     is materialized by the native builder before being passed to
     `TinyRMSNorm`, and the resulting value is passed to
     `TinyLlama2FeedForward`.

6. `TinyLlama2ForCausalLM`
   - Status: complete for the PR #87 native call/result capability envelope.
   - The top-level PU emits ordered decoder-layer calls for `layers.0` and
     `layers.1`, a final RMSNorm call, output projection evidence, and an
     output-logits marker.
   - Child calls receive caller-owned formals or call results and return
     caller-owned results.
   - The top-level PU now emits `transformer.token_embedding.v1`, passes that
     operator result into the first decoder-layer call, emits final RMSNorm,
     output projection, `common.output_logits.v3`, and returns the logits
     operator result through the declared PU result slot.
   - Final focused evidence includes all six real PUs, nine reviewed call
     sites, source/class/instance metadata, caller-owned call results,
     read-only/out `PARM` flags, retained high-level call comments, token
     embedding, output logits, and no placeholder operator bodies.
   - Focused retained artifacts:
     `/Users/shinmingliu/.codex/worktrees/a2fe/open64/artifacts/torch2whirl/llama2-multi-pu/llama2_multi_pu.B`
     and
     `/Users/shinmingliu/.codex/worktrees/a2fe/open64/artifacts/torch2whirl/llama2-multi-pu/llama2_multi_pu.T`.
   - Aggregate Docker status: the focused Llama multiple-PU native lane passes,
     but the full `run_torch_docker_test.sh` lane is currently blocked before
     Llama by a ResNet/common-com gatekeeper regression after PR #87:
     `result symbol <...> has multiple native definitions`.

### Frontend Optimization Classification

Status: import-visible classification is available for the current
multiple-PU Llama operator surface.

The frontend now publishes `open64_dsc.optimization` traits for the imported
`LLAMA2_MULTIPLE_PU_OPERATORS` set.  These traits are review metadata only:
they identify pure operators, layout-only shape views, projection,
normalization, RoPE, attention, SwiGLU, residual, and logits-boundary
opportunities so native VHO/common work can consume a stable operator census.

Current candidates recorded by importable traits:

1. `common.reshape.v1` and `common.transpose.v1`
   - Shape/layout metadata optimization candidates:
     `reshape_transpose_folding`, `transpose_cancel`, and
     `layout_propagation`.
2. `common.linear.v3`
   - Projection optimization candidates:
     `weight_layout_canonicalization` and `projection_chain_fusion`.
3. `transformer.rms_norm.v1`
   - Normalization candidates:
     `norm_scale_fusion` and `accumulation_policy_lowering`.
4. `transformer.rotary_embedding.v1`
   - RoPE candidates:
     `rope_table_hoist` and `rotary_pair_fusion`.
5. `transformer.attention.v1`
   - Attention candidates:
     `attention_projection_fusion`, `mask_scale_softmax_fusion`, and
     `fused_attention_lowering`.
6. `transformer.swiglu.v1`
   - Feed-forward activation candidates:
     `gate_up_projection_fusion` and `activation_multiply_fusion`.
7. `common.residual_add.v2` and `common.output_logits.v3`
   - Residual scheduling, gatekeeper-proven shape-check elision, and logits
     boundary recognition candidates.

Every trait is marked `classification_only` on the Python side and
`native_vho_dsl` as the optimization owner.  Torch2whirl must not lower these
patterns, introduce runtime calls, or bypass native WHIRL gatekeeper/VHO
ownership.  PR #87 removes the previous operator-result call-actual and
top-level operator-result return blocker for the focused Llama multiple-PU
prefill artifact.

### Per-Step Validation Checklist

Each boundary step must run and report:

1. `python3 -m compileall -q osprey/torch2whirl/python/open64_dsc`
2. Dependency-light `make -C osprey/torch2whirl -f Makefile.gbase python_test`
3. Focused multiple-PU native artifact lane for the step.
4. Existing single-PU Llama prefill artifact lane.
5. Separate-process `ir_b2a -st -src <artifact>.B <artifact>.T`
6. Machine checks for expected `FUNC_ENTRY`, `VCALL`, `PARM` flags,
   result slots, source positions, owner-PU metadata, and logical DSL names.
7. `git diff --check`
8. No-tab scan for touched non-Makefile files.
9. Backend-isolation scan for touched frontend files.

Do not mark a boundary complete until both the multiple-PU artifact and the
single-PU baseline artifact are retained and directly inspectable.

## Real Checkpoint Policy

Licensed Llama 2 weights, tokenizers, and downloaded caches do not enter Git.
A recommended host location is:

```text
/Users/shinmingliu/work/open64/models/llama2/
```

Docker should mount that location read-only.  Real checkpoint testing begins
only after the deterministic tiny model passes the complete native artifact
and `-O0` gates.

## Change Discipline

1. Keep Python-facing values and regions opaque.
2. Do not inspect WN fields or decode the private physical DSL escape tag.
3. Do not add backend, CG, MLIR, FairScale, or mandatory Transformers
   dependencies.
4. Do not lower attention, RMSNorm, RoPE, or KV-cache semantics in Python.
5. Do not hide unsupported constructs behind generic operators or markers.
6. Do not add tokenizer or mutable-cache scope to the first prefill milestone.
7. Preserve source positions, external artifacts, and `ir_b2a -st -src` traces
   for review.
8. Preserve binary WHIRL compatibility and use only published native APIs.
9. Do not introduce tab characters.
