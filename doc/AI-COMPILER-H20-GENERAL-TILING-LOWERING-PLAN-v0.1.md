# H20 Lowering Through General Multi-Step Tiling

Version: v0.1

Status: **Review draft; no compiler behavior is changed by this document.**

The [v0.16 design amendment](AI_compiler_optimization_design_v0.16.md) adopts
the three-layer convention and independent TPU target boundary. The
[main implementation queue](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#three-layer-retargeting-and-h20-general-framework-correction)
records G0-G6 actions, acceptance and required report summaries. Detailed APIs,
model inputs and reference manifests remain review items before implementation.

Purpose: redo the existing H20 optimizations through the general tensor-based
planning and lowering framework, then delete the BF16 bypass. This is not a
second H20 optimizer or another layer around the existing checkpoint.

Review basis: source inspection of local develop `a3561b48d1`, the H20 tuning
records, the HBT integration amendments, and the user's decisions in this
discussion. Historical measurements below are documented observations, not
newly executed or authenticated GPU results.

## 1. Decisions And Review Scope

### 1.1 User-established direction

1. BF16 is another supported semantic datatype in the general framework, in the
   same architectural sense that `_Float16` specializes ordinary scalar CG.
   It must not select a different optimization pipeline.
2. Preserve BF16 inputs/output and FP32 accumulation. Datatype differences
   refine representation, numerical policy, resource use and realization;
   they do not replace the common planning algorithm.
3. Use the resolved H20 device/resource profile and the existing `sm_90a`
   architecture spelling. No replacement architecture spelling is proposed.
   The architecture spelling and the resolved profile remain separate facts:
   `sm_90a` alone does not identify the board, visible partition or budget.
4. The applicable NVIDIA BF16 numerical acceptance is default behavior when
   BF16 is used, encapsulated behind target APIs. A special experimental
   compute/acceptance option must not be required to obtain the normal H20
   implementation.
5. Use the best existing Open64 H20 implementation for each workload as the
   reference. Generate identical CUDA through the general framework using
   ordinary optimization, output controls and target/profile selection, with
   no special tile, producer, packed-store, TMA or BF16 optimization option.
6. Identify shortcomings in the general framework and review the proposed
   augmentations before implementing them. Delete the bypass only after the
   replacement demonstrates both architectural conformance and output parity.
7. Separate architecture description data, the common optimization algorithm,
   and architecture-specific API implementations in target subdirectories.
   Use virtual interfaces where behavior differs. TPU is the next anticipated
   architecture and must not require inheriting NVIDIA execution assumptions.
8. Build NVIDIA-targeting and TPU-targeting compilers separately through the
   existing compiler configuration/target mechanism, like RISC-V and x86-64.
   Keep new architecture data beside existing ISA/processor descriptions.
9. Keep VHO-owned specialized APIs in `be/vho/NVISA/`, with `HOPPER/` and
   `BLACKWELL/` as sibling implementation subdirectories. H20 remains a device
   profile using Hopper behavior; TPU is an independent `be/vho/TPU/` target.

### 1.2 What this draft proposes

The lowering boundaries, API responsibilities, model extensions, milestones
and acceptance protocol below are proposed for review. They are not existing
implementation claims. This draft changes neither the historical HBT evidence
nor previously published WHIRL meanings.

The first executable scope remains the two admitted dense, row-major GEMMs in
one driver-established PU. Preserving higher-level partition/placement meaning
is required; implementing new distributed execution, general GEMM recognition,
general tails, other datatypes or Blackwell code generation is not required to
close this H20 correction.

## 2. Reference Implementations

### 2.1 Choose by measured objective, not instruction prestige

The proposed primary reference objective is synchronized warm invocation
latency with resident inputs; warm kernel latency is retained separately.
This follows the recorded preference for the packed cooperative large kernel.
Setup-inclusive service latency is a separate objective, not mixed into these
historical comparisons. The objective and exact products must be frozen in G0.

| Workload M x N x K | Proposed reference | Recorded basis |
| --- | --- | --- |
| 128 x 128 x 144 | Existing ordered typed-SIMT BF16 kernel, with FP32 accumulation and final BF16 conversion | Job 48 reports SIMT at 12.10 us wall / 8.50 us event, versus cooperative WGMMA at 33.70 / 30.00 us. Tensor Core support is not sufficient reason to select MMA. |
| 1024 x 1024 x 1024 | Existing 64 x 64 cooperative two-slot TMA/WGMMA kernel, K64 delivery and packed BF16 stores with its scalar alignment fallback | Job 70 reports 30.850 us wall / 22.680 us event. Packed dedicated two-slot delivery reports 31.397 / 22.646 us: a slightly lower event median but worse invocation latency. The existing report explicitly prefers packed cooperative delivery. |

The large reference uses the existing `m64n64k16` BF16 shared/shared atom,
128 participating math threads, persistent FP32 fragments, four ordered K16
issues per K64 panel, and the existing tensor-map/swizzle/completion protocol.
These describe the reference product, not a shape-to-recipe rule to install in
the new selector. The pilot reference is SIMT and must not be replaced by the
slower array-fragment WGMMA implementation merely to demonstrate MMA lowering.

References:

- [Job 48 and H20 tracker](AI-COMPILER-H20-GEMM-TUNING-TRACKER.md#bf16-baseline-in-job-48).
- [Job 70 comparison and preferred recipe](AI-COMPILER-MMA5-H-HOPPER-PIPELINE.md#combining-the-producer-with-packed-bf16-stores).
- [K64 tensor-map lowering](AI-COMPILER-MMA5-H-HOPPER-PIPELINE.md#bf16-k64-tensor-map-prefetch-trial).
- [Source-derived catalog and offline evidence](AI-COMPILER-HBT-SHARED-SELECTION.md).

### 2.2 Freeze artifacts before claiming parity

G0 must pin each reference's source, mapped input, resolved policy, target and
toolchain, selected WHIRL, complete CUDA, host launch/setup contract, compiler
revision and checksums. Use archived products when authenticated. The historical
`artifacts/review/ai/h4` root is absent on this host; newer reconstructed HBT
evidence exists under `artifacts/review/ai-optimization/h20-bf16/shared-selection`.
That existence does not authenticate the historical timing lineage.

When necessary, use a separately labeled, source/tool-pinned reconstruction
from the existing implementation. Do not describe it as a newly verified GPU
winner. Missing products block the applicable exact-parity claim, not drafting
or contract analysis. Do not overwrite or remove any retained review artifact.

The reference is an independent comparator. It must not provide a recipe ID,
tile dimensions or selected result to the production selector. No table keyed
by these two benchmark shapes may manufacture the expected winner.

## 3. Shared And Differing Attributes

This is the pre-implementation semantic-generalization analysis required by
`AGENTS.md`. Investigation follows each abstraction and its immediate owners
and consumers, not a repository-wide scan.

| Attribute | Common invariant | FP32 / BF16 / target differences | Consequence |
| --- | --- | --- | --- |
| Contraction domain | C[i,j] receives contributions from A[i,k] and B[k,j]; dimensions, access and output ownership are explicit | Shapes and authorized arithmetic differ | Reuse semantic contraction characterization, not a datatype-specific matcher/driver. |
| Precision | Source, storage, product, partial, outer and result contracts remain distinct | BF16 uses two-byte storage, FP32 accumulation and explicit result conversion; it is not ordinary U2 arithmetic | Query semantic datatype/precision APIs; do not infer BF16 from carrier size or globally enable fast math. |
| Representation | Semantic identity survives physical layout and placement refinement | Scalar SIMT loads, MMA operand packing, swizzles and fragment maps differ | Extend existing representation/layout views and lineage. |
| Reuse | An operand region can be reused only by proved consumers during its valid lifetime | SIMT register reuse and warpgroup operand/accumulator reuse use different participants | Common partition/lifetime analysis consumes target mapping requirements. |
| Resources | Every complete plan accounts for all live/reserved storage and participants | Element widths, fragment registers, slots, barriers, producer temporaries and allocation quanta differ | One resource ledger per complete candidate; no BF16-specific allocation policy in the driver. |
| Events | Data is consumed after visibility/readiness, and storage is reused after every conflicting access completes | TMA copy readiness and WGMMA compute completion are distinct | Use typed target obligations inside common execution-event planning. |
| Coverage | Every logical result is produced once, with explicit tails and work ownership | Pilot SIMT and large WGMMA have different grids, residency and underfill | Compare complete plans rather than assume MMA or a larger tile is better. |
| Hierarchy | Logical partitions/placements constrain local execution | Server links, device memory, SMEM and RF have different ownership and movement mechanisms | Retain outer ownership/communication context while refining a local plan. |

Contrasting cases are mandatory: BF16 must not imply U2 arithmetic; the pilot
must not imply MMA selection; an explicit stricter contract must not inherit
incompatible instruction behavior; an H20 resource refusal must not invalidate
the same semantic contraction or silently borrow another board's resources.

## 4. Abstraction And Phase Ownership

```text
Semantic tensor WHIRL and explicit arithmetic contract
  -> ordinary gatekeeper / shape refinement / PREOPT canonicalization
  -> phase-owned characterization and native analysis facts
  -> common partition, representation, placement and reuse alternatives
  -> jointly refined tile + compute + resource + movement + epilogue plans
  -> common complete-plan legality / cost / selection
  -> selected-only High WHIRL transformations and target realization
  -> established WHIRL memory/control lowering
  -> whirl2c -cuda and host launch consumers of the same selected plan
```

The driver owns target resolution, PU/map/pool lifetime, phase invocation,
device-PU creation and atomic publication. It does not own GEMM optimization
policy. A BF16 descriptor may select numerical/representation queries, not a
replacement phase schedule or a globally disabled PREOPT/WOPT/LNO path.

VHO owns planning while the computation remains a semantic tensor region.
WOPT supplies its canonical CFG/SSA/DU facts; LNO owns canonical-loop access,
dependence, locality and loop transformations. The driver invokes the applicable
services at the intended level. Do not feed unresolved DSL operators to an
unsupported phase or simply turn every currently disabled phase back on.
Each boundary must declare what it admits, preserves and invalidates.

Use existing LNO/SNL transformation services when their canonical-loop
preconditions fit. Their CPU cache model and prefetch operations do not prove
TMA slot reuse or asynchronous MMA completion. Such requirements specialize
the common plan and its typed event obligations, not a parallel optimizer.

IPA alone owns cross-PU analysis. A distributed execution plan visible within a
PU does not grant that phase permission to traverse or mutate other PUs.
When no distributed refinement is requested, explicitly retain the identity
partition/placement; local H20 lowering still preserves that context.

### 4.1 Three retargeting abstractions

| Abstraction | Owns | Must not own |
| --- | --- | --- |
| Architecture description tables | Datatype/operation support, execution and storage topology, instruction geometry, alignment, resource quanta, event requirements, toolchain eligibility and performance evidence | Candidate selection, program discovery, executable transformation or an embedded winning recipe |
| Common optimization algorithm | Characterization, candidate composition, partition/layout/placement refinement, lifetime/resource assignment, event scheduling, complete costs, selection, fallback and transformation orchestration | NVIDIA-specific arithmetic rules, warp/CTA assumptions, TMA/WGMMA instruction construction, or a separate algorithm per datatype |
| Target API implementation | Interpret target requirements and realize selected target operations through an abstract interface | Reopen search, choose an outer tile, allocate a new compiler scope, disable phases or replace common optimization policy |

The common planner is not a base class whose algorithm each target overrides.
It is an ordinary implementation that calls a target interface at explicit
extension points. This preserves the distinction between describing hardware,
running the optimization algorithm and specializing target behavior.

### 4.2 Architecture and datatype description composition

BF16 format identity and shared traits belong to common datatype descriptions,
not a NVIDIA-only type class. NVIDIA BF16 instruction support, arithmetic
guarantees, fragment mapping and synchronization are specialization facts.
TPU can therefore use the same semantic BF16 identity with different operation
and execution requirements. Storage width alone never identifies either policy.

Extend existing `dsl_compute_format`, `dsl_compute_profile`, memory-hierarchy
and device/profile services rather than create another architecture registry.
The following are composed table views, not a demand for a new monolithic IR:

| Description view | Required fields / distinctions |
| --- | --- |
| Common datatype | Semantic format ID, storage encoding/width, alignment, conversion identity and distinctions between storage, product, accumulation and result formats |
| Architecture operation | Exact ISA/variant ID, legal format combinations, operation/tile geometry, execution-group participation, operand/result mappings, arithmetic guarantees and completion obligations |
| Storage/resource topology | Named tiers and capacities, visibility/allocation scope, hardware-managed versus explicitly assigned storage, banks/transactions where applicable, alignment/quanta, and allocation/release rules |
| Movement and event capabilities | Legal source/destination spaces, transfer geometry, issue/ready/visible/completed/released distinctions, participants, queue limits and required ordering |
| Device and runtime profile | Board/generation/partition identity, queried usable limits, runtime reservations and budgets; separate from immutable ISA capabilities |
| Service model | Typed rates/latencies, units, uncertainty, provenance and revision; unknown remains unknown, not zero or an inherited NVIDIA estimate |

H20 is initially a resource/profile specialization of the Hopper implementation.
Different SM counts, capacities or bandwidths select different table/profile
rows, not a new H20 optimizer subclass. Introduce another derived class only
when an actual behavioral contract differs. ISA spelling, device identity and
materializer qualification remain separately checked.

For TPU, do not require a three-level HBM/SMEM/RF hierarchy or assume that a
logical work partition is a CUDA CTA. Describe storage/resource nodes and
legal movement/ownership relations; the common algorithm operates on those
relations. Existing CUDA-specific record fields become NVIDIA projections or
adapters where a neutral common view is required, not mandatory fields for TPU.
No TPU capacities, instruction shapes or runtime guarantees are invented here.

### 4.3 Proposed directory convention

Keep additional architecture descriptions close to the existing target tables,
not in an independent optimizer-owned registry or new `access/NVIDIA` tree.
The actual current source locations are:

| Existing location | Meaning and extension boundary |
| --- | --- |
| [isa/NVISA](../osprey/common/targ_info/isa/NVISA/isa.cxx) | NVIDIA instruction/operand/register descriptions; operation-format and instruction-layout extensions belong beside this existing ISA description family. |
| [abi/NVISA](../osprey/common/targ_info/abi/NVISA/abi_properties.cxx) | Target ABI register-role descriptions; preserve ABI versus instruction/resource distinctions. |
| [proc/NVISA](../osprey/common/targ_info/proc/NVISA/nvisa1_si.cxx) | Processor resource/scheduling descriptions; added hierarchy and processor-service facts belong beside the applicable processor rows. The legacy file explicitly has dummy latency and is not an H20 performance model. |
| [DSL memory descriptions](../osprey/common/targ_info/access/dsl_memory_hierarchy.cxx) | Current `DSL_hardware_descriptions`, tier and movement tables. Architecture-specific values should migrate behind common accessors into the configured target's description family, not be duplicated. Existing estimated envelopes are not measured device facts. |
| [DSL compute descriptions](../osprey/common/targ_info/access/dsl_compute_profile.cxx) | Current exact WGMMA/TCGEN05 profile rows; preserve identities, evidence and query contracts while co-locating specialized values with ISA/processor descriptions. |
| [legacy LNO cache configuration](../osprey/common/com/NVISA/config_cache_targ.cxx) | `MHD::Initialize` target cache-model hook. Reuse appropriate description/query boundaries, not obsolete copied CPU cache values or a forced equation of cache prefetch with TMA. |

```text
osprey/common/targ_info/
    access/
        dsl_compute_format.h      shared datatype vocabulary
        dsl_compute_profile.*     common query/schema contracts
        dsl_memory_hierarchy.*    common query/schema contracts
    isa/<BUILD_TARGET_DIR>/       existing ISA data + proposed operation data
    abi/<BUILD_TARGET_DIR>/       existing target ABI data
    proc/<BUILD_TARGET_DIR>/      existing processor data + proposed memory/service data
        ...                       NVISA now; TPU when registered and implemented

osprey/be/vho/
    dsl_target_hooks.h            proposed abstract backend target interface
    dsl_target_factory.cxx        configured-family binding, not runtime vendor selection
    dsl_*_opt.cxx                 existing common optimization services
    NVISA/                        existing NVIDIA configured-target identity
        dsl_nvisa_target.*        genuinely shared NVIDIA behavior
        HOPPER/
            dsl_hopper_target.*   Hopper behavior and selected realization
        BLACKWELL/
            dsl_blackwell_target.*  sibling specialization, when qualified
    TPU/                          future peer implementation, not NVIDIA-derived
```

`NVISA` is the existing build/directory key; do not introduce `be/vho/NVIDIA/`
as a second target tree or create `H20/` or BF16 optimizer directories. The
class names may describe the NVIDIA family without adding a new build identity.

| Responsibility | Proposed owner/location |
| --- | --- |
| Common candidate composition, allocation/lifetime/event planning and selection | Existing common `be/vho` algorithm/services |
| Shared NVIDIA numerical/representation helpers and target API implementation | `be/vho/NVISA/`, only for demonstrated common behavior |
| Hopper descriptors, WGMMA fragments, completion and selected WHIRL realization | `be/vho/NVISA/HOPPER/` |
| Blackwell-specific compute, TMEM lifetime/allocation and completion realization | `be/vho/NVISA/BLACKWELL/`, sibling of Hopper, not its subclass |
| H20 capacities, visible resources, budgets and performance evidence | Resolved device/profile and adjacent `targ_info` description data, not a VHO optimizer subclass |
| TPU-specific VHO constraints and selected realization | Independent configured `be/vho/TPU/` implementation, not NVIDIA-derived |
| Native instruction/OP expansion and final CUDA spelling | Existing CG target implementation and `whirl2c`, respectively; not moved into VHO merely because they target NVIDIA |

These paths describe the initial VHO-owned semantic-planning service, not an
instruction to relocate every existing file. LNO/WOPT keep their analysis and
transformation ownership. Their facts are supplied through explicit scoped
services; a target object must not harvest another phase's live state. Reuse
existing target-info generation/query mechanisms and the current backend build;
do not introduce a new backend library or plugin ABI by organizing directories.

Build host and compiler output target are independent. An x86-hosted NVIDIA
compiler is a cross compiler, not an x86 output compiler that switches to TPU
at runtime. NVIDIA and TPU are separate configured target builds using the
same common algorithm. Current H20 `sm_90a`/profile spellings select supported
variants inside the NVIDIA build; they do not select a different vendor backend.
Future TPU support must not require a GPU-named common context type.

### 4.4 Proposed class hierarchy and dispatch

```text
DSL_EXECUTION_PLANNER                 common algorithm; uses DSL_TARGET_HOOKS

DSL_TARGET_HOOKS                      abstract target behavior interface
  +-- DSL_NVIDIA_TARGET_HOOKS         abstract shared NVIDIA implementation
  |     +-- DSL_NVIDIA_HOPPER_TARGET_HOOKS
  |     |       H20 selected by immutable description + resolved profile
  |     +-- DSL_NVIDIA_BLACKWELL_TARGET_HOOKS   future sibling, when qualified
  +-- DSL_TPU_TARGET_HOOKS                    future independent peer
```

`DSL_EXECUTION_PLANNER` names the common coordinator role; implementation may
retain existing phase entries and services rather than introduce another
monolithic manager. It must not duplicate those services under a new class.

There is no `H20_PLANNER`, `BF16_PLANNER` or `NVIDIA_BF16_TARGET` subclass.
Hopper and Blackwell share only their genuinely common NVIDIA base/helpers.
Neither derives from the other; Blackwell does not inherit Hopper's accumulator
or completion assumptions. H20 profile changes alone do not change this class
hierarchy or select a separate planning algorithm.
Future descendants are not created as empty success-returning stubs: each
requires a reviewed behavioral difference and implementation support contract.

The driver/request owner resolves one immutable, target-neutral
`DSL_TARGET_CONTEXT` view. The configured family fixes the linked target
implementation; the factory may bind supported variants within that family,
but it must reject a request for another family's implementation.
Initially that view adapts the existing H20 context without removing its
profile checks, provenance or freshness stamps. It is not a mapped WHIRL row
or a replacement persistent profile schema. It exposes semantic target IDs,
storage/compute resources, topology, budgets and evidence; CUDA handles and
NVIDIA-only settings stay in the NVIDIA adapter.

The owning phase supplies the active-scope facts to each call. No target
object switches PU, retains borrowed WN/ST pointers after their lifetime, or
changes a global current target. The object lives within the established
request lifetime; ordinary allocation/destruction is owner-controlled.

### 4.5 Illustrative virtual interface

The following is an interface sketch for review, not a new source header.
The VIEW/CONSTRAINTS/WORK types are proposed nonpersistent adapters to existing
records, not additional native IR tables or an opaque target recipe bag.

```cpp
class DSL_TARGET_HOOKS {
public:
    // Destruction owns no PU or mapped-image state.
    inline virtual ~DSL_TARGET_HOOKS() {}

    // Resolve target arithmetic requirements without search or mutation.
    virtual BOOL Resolve_numerical_contract(
        const DSL_TARGET_QUERY_VIEW &query,
        DSL_PRECISION_CONTRACT_RECORD &result, FILE *diagnostic) const = 0;

    // Add compatible compute/layout/event constraints; choose no plan.
    virtual BOOL Refine_compute(
        const DSL_TARGET_QUERY_VIEW &query,
        DSL_TARGET_CONSTRAINTS &result, FILE *diagnostic) const = 0;

    // Project instruction-specific work; common code owns generic traffic.
    virtual BOOL Describe_compute_work(
        const DSL_COMPLETE_PLAN_VIEW &plan,
        DSL_TARGET_WORK &result, FILE *diagnostic) const = 0;

    // Supply only target service components, never a total-plan winner.
    virtual BOOL Estimate_compute_service(
        const DSL_TARGET_WORK &work,
        DSL_TARGET_SERVICE_ESTIMATE &result, FILE *diagnostic) const = 0;

    // Realize one selected request in the caller's established scope.
    virtual BOOL Materialize_selected(
        const DSL_SELECTED_PLAN_VIEW &plan,
        DSL_LOWERING_CONTEXT &context, FILE *diagnostic) const = 0;

    // Verify actual target operations; refusal cannot reopen selection.
    virtual BOOL Verify_selected(
        const DSL_SELECTED_PLAN_VIEW &plan,
        const DSL_LOWERING_CONTEXT &context, FILE *diagnostic) const = 0;
};
```

Table access itself remains a common, nonvirtual query where the behavior is
identical. Different capacity, datatype or instruction-profile values are not
reasons to override a function. NVIDIA shared methods should delegate to the
existing precision/profile/realization services; Hopper methods specialize
only its real descriptor, fragment and execution protocols.

There is deliberately no virtual `Optimize`, `Select_plan`, `Allocate_storage`,
`Schedule_pipeline` or `Emit_CUDA`. The common algorithm owns composition,
resource assignment, legality, event scheduling, aggregate profitability and
selection. Target hooks supply necessary constraints, instruction-specific
counts/service facts and selected realization. Emitters remain downstream
consumers of selected WHIRL.

Planning calls are read-only with respect to native IR and publish output only
on success. Materialization runs inside the owning phase's existing transaction.
Use explicit status/diagnostics and preserve the current backend C++/DSO build
contracts; no new RTTI, cross-DSO exception protocol, runtime plugin loader or
persisted vtable pointer is needed. Virtual dispatch occurs at candidate or
selected-operation boundaries, not inside per-element modeling loops.

### 4.6 TPU-readiness acceptance before a TPU implementation

The common boundary must express work domains and execution groups rather
than require warp/lane/CTA fields; storage rather than require `__shared__`;
and movement/compute completion rather than require a TMA/WGMMA protocol.
Target-specific tags can remain in specialized records, but common algorithms
must consume their declared capabilities and constraints instead of switching
on NVIDIA instruction names. CUDA emission is an H20 downstream choice, not a
required method of every target implementation.

Qualify this separation with one clearly synthetic non-NVIDIA test provider
having different execution-group and storage/movement constraints. It must
exercise common candidate/resource/event/cost composition without CUDA enums
or hardcoded 32-lane/three-tier assumptions. This is a boundary test, not TPU
support, a TPU simulator or evidence of performance on TPU. Add the real TPU
description/implementation only after representative source semantics and the
chosen TPU generation's contracts are reviewed.

### 4.7 Configured target builds

Use the existing configuration chain rather than add a runtime vendor-loader:

```text
configure output target
  -> BUILD_TARGET / BUILD_TARGET_DIR
  -> target-info ISA / ABI / processor generators and source selection
  -> linked family-specific table provider and virtual-hook implementation
  -> compiler/phase installation for that configured target
  -> runtime arch/device/profile selection within the compiled family only
```

The existing source anchors are [configure.ac](../configure.ac),
[target validation/directory mapping](../osprey/Makefile.gsetup.in),
[target-info build selection](../osprey/common/targ_info/Makefile.gbase) and
[backend source selection](../osprey/be/be/Makefile.gbase). Target-info already
derives `isa`, `abi` and `proc` directories from `BUILD_TARGET_DIR`.
The make setup recognizes legacy `NVISA`; TPU is not registered. The current
configure output-target switch also needs reviewed accelerator registration;
existing NVISA directories do not establish a working modern H20 build.

Initially reuse the existing NVISA target identity where compatible; review
any necessary NVIDIA alias rather than inventing a second target framework.
Register TPU through the same mechanism when implementing that target. Exact
new configure triplets remain a configuration review item, not accepted CLI
spellings in this document. Keep build/host, output family, ISA variant,
processor/device profile and runtime budget distinct in the resolved context.

NVIDIA builds link their description/provider and NVIDIA API implementations;
TPU builds link their independent equivalents. The common algorithm source is
compiled for both. Do not link both production families and select a vendor
from a profile string. Virtual interfaces still define the contract and allow
in-family behavioral specialization; they do not require universal binaries.
Synthetic alternate providers belong in isolated tests, not production builds.

G1 must verify isolated configuration/source selection, generated table and
header identities, phase/library paths and link closure. A wrong-family arch
or profile is diagnosed before planning, with no fallback to NVIDIA, MIPS or
host-CPU defaults. Preserve existing x86/RISC-V configuration checks when shared
build plumbing changes. Record intended versus currently supported targets:
TPU remains unimplemented and unknown target requests cannot succeed via stubs.

The present x86-hosted H20 checkpoint is the migration baseline, not the final
configuration architecture. If the workflow emits host dispatch code, that is
an explicitly owned host-side compilation product with its own target/ABI,
not authority to switch the configured device backend. Review this handoff
while removing the bypass; do not silently lose the existing host obligations.

## 5. Complete Lowering Sequence

The phase numbering follows the existing optimization design. Planning phases
derive/refine alternatives; they are not permission to commit transformations
at every boundary. Instruction, layout and movement constraints feed back into
outer tile feasibility before P9 selects the complete plan.

### 5.1 Source through physical-planning input

| Phase / boundary | Required work | Output and preservation rule |
| --- | --- | --- |
| Frontend and gatekeeper | Construct/verify BF16 tensor identity, ranks, shapes, descriptors, source positions, effects and arithmetic fields | Ordinary mapped semantic WHIRL, independent of optimization level; no selected kernel or BF16 checkpoint dispatch. |
| Numerical binding before search | Resolve the default NVIDIA BF16 policy through section 6 APIs; preserve explicit stricter requirements | Versioned effective acceptance bound to source identity; no global reassociation/contraction permission. |
| P0 semantic characterization | Derive contraction domains, access relations and recurrence/finalization from the admitted semantic operation or separately qualified canonical form | Same characterization service for FP32 and BF16; native loop discovery remains distinct from verifying an explicit operator. |
| P1 lifetime/reuse | Reuse current phase DU, alias, effect and access facts; characterize consumer ranges and value/storage lifetimes | Owned source facts with scope, generation and unknowns; no shape-based independence assumption. |
| P2 high-level fusion | Retain the operation boundary for this pure GEMM milestone | Fusion is neither required nor claimed by H20 correction. |
| P3 logical layout | Preserve logical axes, strides and lazy views; distinguish these from physical repacking | Explicit logical layout and candidate conversions, not a silently rewritten tensor type. |
| P4 placement/sharding | Consume identity or previously established logical partition/ownership alternatives | Carry partition/placement identities into local candidates; do not erase server-level optimization meaning. |
| P5 communication intent | Preserve required ownership transitions and communication dependencies, or explicit none for these standalone cases | Local device transfers are not confused with new MPI collectives. No distributed runtime is implemented here. |
| P6 physical layout/residency | Query resolved target tiers, alignment, bank/transaction and allocation facts; propose operand/accumulator representations | Detached representation and residency alternatives with precision-aware extents; no physical source mutation. |

### 5.2 P7 views refined together

| P7 view | General responsibility | Required H20 specialization / reference behavior |
| --- | --- | --- |
| P7.0 baseline | Same-contract direct realization and explicit cost boundary | Typed SIMT is a genuine competitor, not just an emergency fallback; include the pilot's launch/coverage advantages. |
| P7.1 output | Propose output ownership, tile shapes and full/tail coverage | Include implemented SIMT and 64 x 64 MMA choices; additional existing shapes remain separately admitted competitors. |
| P7.2 coalescing | Derive per-issue lane/address transactions from selected access mapping | BF16 element width, descriptor alignment and load/store mapping; no implicit host relayout. |
| P7.3 reduction | Couple instruction K atom, delivery panel and accumulation lifetime | K16 MMA atoms within K64 delivery panels for the large reference; preserve full K accumulation before conversion. |
| P7.4 shared | Propose A/B stage layout and buffering requirements | Large reference: two 64 x 64 BF16 operand panels per slot, TMA swizzle/descriptor obligations, no host input repacking. |
| P7.5 resources | Account for complete RF/SMEM/thread/barrier requirements and occupancy/coverage | Charge both live slots, barriers, FP32 accumulators, addresses and epilogue; distinguish floors from actual allocation. |
| P7.6 thread | Assign result ownership and participants | SIMT lane ownership or exact warpgroup fragment ownership, not reuse of scalar thread_m/thread_n equations for MMA. |
| P7.7 register reuse | Model retained operands/accumulators and last consumers | Large reference retains FP32 fragments; retain fragment-to-output correspondence and completion before reads. |
| P7.8 vector | Propose legal access/store packing and alignment guards | Consecutive BF16 output pairs use the existing packed-store path with scalar fallback for insufficient alignment. |
| P7.9 family | Bound search by implemented compatible realizations | A capability catalog supplies alternatives, never a workload-specific selected recipe or ordinal preference rank. |
| P7.10 warp | Bind execution groups and collective uniformity | 128-thread math warpgroup for the large reference; producer-warp alternatives have distinct charged resources. |
| P7.11 instruction | Query exact arithmetic, atom, operand layout and protocol requirements | `sm_90a` BF16 WGMMA profiles or typed SIMT; fragment/atom choices constrain earlier views before selection. |

Reuse `CommonTilePlanIR`, `DSL_COMPUTE_REALIZATION_RECORD`, representation
lineage, numerical contracts and existing work/partition/lifetime/event views.
Extend only fields whose missing semantics are demonstrated in section 7.
Do not create an authoritative H20 plan alongside the general selected plan.

### 5.3 P8 allocation first, then scheduling

| Step | Common planning decision | H20 realization obligation |
| --- | --- | --- |
| Allocate logical storage | Assign A and B slot extents/alignment/layout, accumulator fragments and barrier storage | For large reference, operand payload is 32,768 bytes across two slots plus 16 ready-barrier bytes before any allocation padding; include every other actual declaration/reservation. |
| Derive host movement contract | Bind GMEM buffers, transfers or caller-owned device buffers, tensor-map descriptions and lifetimes | Existing A/B/C buffer ABI plus the two immutable device-resident input maps; setup and upload costs/lifetimes are explicit. |
| Plan startup | Establish initialized barriers and acquire/publish required descriptors and views | Reproduce the verified cooperative issuer startup, not the F32 T2 sequence assumed to be interchangeable. |
| Plan steady state | Schedule next-panel issue, current-generation wait, operand visibility, compute, compute completion and release | TMA issues the alternate panel; four ordered K16 MMA operations consume each K64 panel; WGMMA completion precedes result use and the required all-reader release precedes slot overwrite. |
| Plan drain | Complete the final consumers and retire live protocol objects | No spurious final prefetch; invalidate/retire barriers only after their last use. |
| Plan epilogue | Map fragments to outputs, finalize FP32 accumulation, convert once and store | Preserve existing BF16 conversion, paired-store alignment guard, scalar fallback and one-writer coverage. |

Typed edges distinguish descriptor readiness, copy completion, proxy visibility,
MMA issue/commit/completion, result-read permission and all-reader release.
Prove reuse for the same physical range and generation, with the appropriate
participants. Logical value death, source position, a predicted ready timestamp
or a CTA barrier by itself is not the required proof.

Both the work/cost adapter and WHIRL realization consume the selected storage
and event description. Lowering must not choose slot depth, swizzle, fragment
residency, a producer warp or packed stores by inspecting an old recipe option.

### 5.4 P9 selection through emission

| Boundary | Responsibility |
| --- | --- |
| P9 joint profitability | Compare complete same-contract SIMT and MMA plans with the same timing boundary, units, model provenance and uncertainty. Include traffic, Tensor Core/scalar service, RF/SMEM demand, bank/issue work, coverage, synchronization, startup/drain, conversion/store and applicable setup/launch. |
| Selected-plan handoff | Freeze source/policy/profile/analysis identities, complete subplans, required guards and fallback. Revalidate freshness and support without searching again. |
| Selected High WHIRL | Apply common loop/ownership/storage transformations at their owning phase; invoke target compute/movement materializers only for the frozen realization. Retain before/after mapped evidence. |
| Ordinary memory/control lowering | Reuse established WHIRL ARRAY/SCF and target intrinsic/ASM lowering. Preserve explicit memory effects, address spaces, tied operands, numerical operations and source mapping. |
| CUDA emission | `whirl2c -cuda` prints the selected WHIRL. Keep declaration, loop, descriptor, fence/wait and epilogue output identical to the reference; no second source-template optimizer. |
| Host/launch publication | Consume the same plan for entry, grid/block, SMEM attributes, maps, alignment guard, stream and setup obligations. Driver owns any generated PU and atomic publication. |
| P10/P11 adaptation and feedback | Retain existing variants/telemetry contracts; this correction introduces no runtime autotuning or speculative new variants. Profile/model identity remains bound to the selected plan. |

Parity is an acceptance result, not a selector rule. If the common model chooses
a different candidate, report the first differing semantic/resource/cost term.
Refine the general model only from justified shared attributes and evidence;
do not add a benchmark-shaped preference to force agreement.

## 6. NVIDIA BF16 API Boundary

### 6.1 Numerical default

For an admitted NVIDIA BF16 contraction, the resolved default supplies the
existing accepted NVIDIA instruction behavior without `gemm_compute` or a
separate numerical-acceptance flag. It binds BF16 operands/results, FP32
accumulation, the existing final BF16 rounding rule, and the exact applicable
order/contraction/rounding/subnormal/nonfinite requirements and guarantees.
Undocumented internal precision remains UNKNOWN; FP32 accumulation is not a
claim about every internal intermediate bit or a universal error tolerance.

This is an operator-scoped, versioned policy, not a global `fast_math` switch.
BF16 alone does not authorize unrelated Softmax algebra, FP8 narrowing, arbitrary
reassociation elsewhere, or a change to other targets. Explicit stricter source
requirements remain binding; use a compatible realization or diagnose an
unsupported request. The typed SIMT reference is allowed under the default
policy and can be selected on cost.

Resolve semantic source fields independently of optimization level. Resolve the
applicable NVIDIA policy once in the owning semantic-planning phase, before
candidate discovery, from the source contract and driver target context. At
O0, semantic lowering still uses the applicable contract without profitability
search; O3 may select the optimized realization. The frontend must not acquire
different language support at different optimization levels.

The existing `common.matmul.v4` source and accepted experimental projection do
not silently acquire a new meaning when reopened. Review whether existing
versioned contract/metadata support can carry the explicit new default binding.
If not, propose an additive semantic version and compatibility tests before
implementation; do not reinterpret old acceptance IDs or change .B layout.

### 6.2 Proposed API responsibilities

The target-independent virtual names in section 4.5 are the public extension
points. The earlier NVIDIA free-function proposal is replaced by the mapping
below; existing free functions may remain private adapters while migration
proceeds. Reuse existing services, not a second precision registry or selector.

| Interface boundary | NVIDIA implementation and ownership |
| --- | --- |
| Common description queries, nonvirtual where sufficient | Read exact architecture/variant/toolchain requirements through existing `DSL_compute_profile_find` and related table services. Immutable facts remain in `common/targ_info/access`; BF16 shared format traits are not duplicated in NVIDIA code. |
| `Resolve_numerical_contract` | Bind the default NVIDIA BF16 policy from declared semantics and the resolved target. Reuse `DSL_precision_contract_resolve`; do not make that generic resolver infer NVIDIA permission. No search, native allocation or global fast-math mutation. |
| `Refine_compute` | Supply compatible instruction/fragment/operand-layout/event constraints using existing compute/representation/partition records. Choose no outer tile, candidate rank or final schedule. |
| `Describe_compute_work` | Project atom, fragment, conversion and target-event work; common code owns generic access/traffic and resource accounting. No readiness evaluation merely to recover counts. |
| `Estimate_compute_service` | Supply typed instruction/service components with units, revision, uncertainty and evidence from the resolved description/model. Missing values remain unknown; the common model computes total latency and overlap. |
| `Materialize_selected` | Adapt existing typed-SIMT/WGMMA/TMA lowerers to one freshly verified selected request in the driver's destination PU. Build no alternatives and make no optimization choice. |
| `Verify_selected` | Check actual descriptors, fragment/output coverage, precision, effects and protocol against the selected plan. Refusal prevents publication and cannot retry a different recipe. |

Generic allocation, lifetime/event solving, complete cost comparison and final
selection remain in the owning common optimization process, not these target
callbacks. `common/com` remains policy-free. Target-specific semantics may be
supplied through existing records without creating new WHIRL operators.

## 7. Framework Shortcomings And Proposed Augmentations

| ID | Observed shortcoming | Proposed augmentation for review | Required proof |
| --- | --- | --- | --- |
| A1 | `DSL_Tile_Problem` admits only F4 and common tile work assumes scalar/four-byte geometry | Separate semantic contraction characterization from representation/compute realization; query independent storage and accumulation formats through existing tensor/numerical contracts | Same characterization service admits FP32 and BF16, rejects mismatched contracts and preserves all source identities. |
| A2 | Existing BF16 numerical acceptance is obtained through explicit experimental requests | Resolve the default NVIDIA BF16 contract through section 6, once before search; bind its version into plan/cache/guard identities | No special compute/precision option; strict and old-image contracts remain distinct and correctly handled. |
| A3 | Shared rows exist, but BF16 uses a separate request ladder and shadow evaluator instead of normal joint selection | Reuse source-derived catalog members as ordinary compatible alternatives; join them to the common candidate/plan and request-wide budget owner, including a fully represented SIMT competitor | The reference products are obtained without an ordinal/shape rule, forced disposition or legacy selector in production. |
| A4 | Scalar tile/layout fields do not fully describe BF16 swizzled panels and WGMMA fragment ownership | Extend existing representation/layout and compute joins with only demonstrated missing precision-aware mappings; separate logical layout from physical encoding | The model and lowerer derive the same byte addresses, banks, tensor-map boxes and fragment-to-output mapping. |
| A5 | Existing compute protocol records are event references, not a general proof of storage reuse or progress | Integrate target obligations into common Resource Lifetime / Execution Events reasoning; support the reference's two-slot generations first | Copy-ready is distinct from MMA-done; all-reader release, parity, nonoverlap, participant uniformity and progress are checked, including negative cases. |
| A6 | F32 readiness and BF16 shadow costs do not provide one complete comparable production cost boundary | Factor shared work/resource/coverage derivation; use typed scalar/tensor services and event-derived exposed waiting with explicit uncertainty | One complete cost comparison accounts for pilot underfill and large-panel reuse; unknown terms cannot win or be silently set to zero. |
| A7 | The BF16 driver checkpoint disables ordinary phases and rejects hierarchy/joint/P8 controls | Rejoin ordinary phase dispatch and source/device ownership; retain the driver only for context/lifetime/publication services | A BF16 descriptor no longer selects a replacement pipeline; source canonicalization and applicable analyses demonstrably run. |
| A8 | Current parity gates preserve local products but do not prove general-framework selection | Add architecture-conformance evidence alongside CUDA/native/numerical parity; trace one selected plan through every relevant boundary | Both precisions use common characterization/selection services; target callbacks only refine or realize the selected plan. |
| A9 | Target description values and specialized behavior are not separated by one reviewed retargeting/build boundary | Adopt sections 4.1-4.7: co-located target data and VHO `NVISA/HOPPER` / `NVISA/BLACKWELL` sibling specializations linked by configured family | Separate NVIDIA/TPU compilers, H20 as a Hopper device profile, no `vho/NVIDIA` duplicate tree, board optimizer, runtime vendor switch or replacement for common selection. |
| A10 | GPU-named context and CUDA-specific execution/storage fields can leak into purportedly common interfaces | Provide target-neutral context/plan views over existing records and isolate NVIDIA projections; use TPU as the next architectural boundary test | A synthetic non-NVIDIA provider exercises common planning without mandatory CUDA enums, warp/CTA topology, SMEM/RF hierarchy or TMA/WGMMA events. No TPU support is falsely claimed. |

These are backend planning/API augmentations unless review demonstrates a need
for a native semantic extension. Existing transient records can evolve under
their owning phase. Any mapped-image/WHIRL change requires separate normative
WHIRL review, compatible representation and reader/writer/inspection tests.

Do not make every specialization a new flag or a new top-level pass. Keep F32
support working while each common capability is extended. H20 qualification
restrictions are candidate support conditions, not universal hardware limits;
do not silently broaden those conditions during this architectural migration.

## 8. Common Planning Algorithm For Review

```text
compile_tensor_region(active_scope, source, target_context):
    canonical = ordinary_semantic_canonicalization(source)
    facts = owning_phase_characterize(canonical)
    policy = resolve_source_and_target_numerical_contract(facts, target_context)
    bind_source_policy_profile_and_analysis_generations(facts, policy, target_context)
    alternatives = common_partition_layout_placement_alternatives(facts)
    results = []

    for outer in alternatives:
        for compute_requirements in compatible_compute_alternatives(facts, policy, target_context):
            for candidate in common_joint_tile_refinement(outer, compute_requirements):
                charge_existing_request_budget(candidate)
                storage = common_resource_assignment(candidate, facts, target_context)
                events = common_movement_and_compute_schedule(candidate, storage, target_context)
                epilogue = common_result_conversion_and_store_plan(candidate, policy)
                complete = join(candidate, storage, events, epilogue)
                legality = prove_semantics_access_ownership_resources_and_events(complete, facts, policy)
                work = derive_work_from_the_same_plan_the_lowerer_will_consume(complete)
                cost = common_typed_cost_model(work, events, target_context, objective)
                trace_candidate_legality_cost_and_source_line(complete, legality, cost)
                results.append(complete, legality, cost)

    selected = common_select_complete_comparable_plan(results, policy)
    if selection_is_incomplete_or_unproved(selected):
        retain_same_contract_semantic_fallback_and_report_gap()
        do_not_claim_reference_parity()
    else:
        freeze_and_revalidate_selected_plan(selected, active_scope, target_context)
        transformed = owning_phase_apply_selected_common_transformations(selected)
        device_whirl = target_materialize_selected_operations(transformed, selected)
        verify_semantics_resources_events_and_host_contract(device_whirl, selected)
        maintain_or_rebuild_owning_phase_analyses()
        publish_with_driver_owned_lifetimes(device_whirl, selected)
        whirl2c_cuda_prints_selected_whirl_only()
```

The loops describe bounded constraint refinement, not a new search engine or
an unrestricted Cartesian product. Reuse current budgets, caches and candidate
services. Native WN/ST/TY allocation is selected-only. No candidate invokes NVCC,
GPU execution or correctness testing. Failures during realization use the
established transaction/refusal protocol; they must not reopen optimization.

The current absence of complete timing does not justify an artificial winner.
G4 must make the model prerequisites and provenance explicit. If they cannot be
established offline, automatic reference selection remains an open gate even
when fixed-plan lowering and CUDA parity have been demonstrated independently.
A complete analytical estimate is sufficient for offline model comparison when
its rates, dependencies and uncertainty are justified and pinned. Complete
means complete within that declared model, not measured GPU latency or a
cycle-accurate simulation. GPU calibration remains a separate qualification.
Review-only plan injection may test materialization in a native unit harness;
it is not a production compiler option or a substitute for automatic selection.

## 9. Implementation Milestones And Review Gates

All milestones below are **proposed / not started**. This draft completes no
HBT, GPU or automatic-selection qualification gate.

| Gate | Work and bounded starting locations | Exit evidence |
| --- | --- | --- |
| G0 reference and architecture approval | Freeze section 2 references and objective; review the three retargeting abstractions, class/directory boundary, numerical default and A1-A10. Use H20 tracker/HBT archives without rerunning expensive suites | Approved reference manifests, archive gaps, old/new policy distinction, architecture-table fields and target-neutral interface/ownership contract. |
| G1 typed semantic admission / numerical APIs | Extend common characterization/precision and target queries; bind VHO `NVISA` APIs with Hopper/Blackwell sibling placement, H20 profile data and independent TPU configuration, no BF16 driver | Typed/policy/image/O-level cases, sibling inheritance and module ownership checks, H20 data-versus-behavior distinction, configured source/table/link isolation, wrong-family refusal and synthetic non-NVIDIA tests. |
| G2 complete candidate construction | Adapt `dsl_bf16_plan_opt.*` source-derived catalog and common tile/fetch/compute/epilogue joins; supply ordinary SIMT and MMA alternatives | Detached, compatible complete candidates; no forced-request dependence, native allocations, per-benchmark policy or timing invention. |
| G3 storage/event and target lowering conformance | Reuse existing SIMT/WGMMA materializers and verifiers, extending their plan inputs instead of copying algorithms; integrate common lifetime/event proof | Fixed-plan pilot and large reference CUDA parity, exact host obligations, independent numerical/address/protocol oracles and failure/rollback tests. This alone does not prove automatic selection. |
| G4 common automatic selection | Integrate typed work, resource, coverage, epilogue and schedule-aware costs with one budget/selector owner; pin required model evidence | The common phase entry under O3 controls, resolved H20 profile and sm_90a selects each reference with complete explanations, without special recipe options. This is phase-level evidence; G5 proves normal driver routing. Disagreement reports are reviewed rather than patched by shape. |
| G5 normal driver integration and bypass retirement | Replace BF16-only detection/phase suppression and checkpoint dispatch in `driver.cxx`; remove legacy option-driven decision paths after reverse-dependency review | Actual normal phase-path trace, no production bypass callers, identical CUDA from the normal command, common host contract, focused regression and build/link evidence. |
| G6 qualification and document reconciliation | Preserve offline gates, run affected native tools and later GPU qualification as needed; update existing HBT/common planning/implementation documents to the accepted design | Explicit offline/native/GPU status, source/trace/artifact receipts, superseded default/forced-option statements reconciled, no historical result relabeled. |

Before each coding gate, record its common/differing attributes, owner, scope,
invalidation and focused tests. Reuse existing OpenCTI, mapped writer/readers,
CUDA emitters, numerical/protocol oracles, host adapters and artifact retention.
Do not rebuild merely to validate this review document.

## 10. Exact Parity, Traces And Retirement

### 10.1 Output parity is strict

The target is identical `.cu`, not just similar algorithms or close timings.
Compare complete files byte-for-byte after only an already approved volatile
timestamp normalization, if the frozen reference protocol requires it. Preserve
raw originals and diffs. Do not silently normalize identifiers, arithmetic,
loop order, declarations, comments, qualifiers, synchronization or host setup.
Any additional exclusion needs review and does not establish literal identity.

Keep deterministic naming and existing algorithm explanations while migrating
their producer. A useful new default-policy explanation may be proposed, but
it must not be hidden from the parity report. Inspect independently reopened
selected WHIRL and generated CUDA together; preserving CUDA while selecting a
different or incomplete WHIRL plan is not acceptable.

### 10.2 Normal invocation and evidence

The proposed user experience is ordinary `openpy -O3`, the resolved H20 profile,
`gpu_arch=sm_90a` and the normal CUDA output request. Existing target/profile
configuration, output paths and diagnostic tracing are not recipe-selection
options. No `gemm_compute`, `gemm_plan_search`, producer-slot, TMA-prefetch,
packed-store or experimental-acceptance flag is required for this outcome.
The optimized general path is the ordinary O3 behavior, not a new opt-in mode.

Retain the existing option-controlled WOPT-style `.t` trace and analyzer
conventions. The common trace records effective numerical default, profile and
source identities, all admitted/rejected candidates, complete term costs and
units, selected reason/fallback, actual WHIRL actions and source line. Reuse
`tile.log`, `optimization-summary.log` and applicable existing phase logs, each
with its required first-line summary. Do not create another H20 trace authority.

Retain immediate before/after `.B`, independent `ir_b2a -st -src` `.T` images,
raw WHIRL/CUDA diffs, selected-plan and host-contract reports, and receipts under
the existing immutable artifact policy. File paths and source mappings must be
reviewable on the host. Offline parity does not establish changed GPU behavior
or measured speedup; target qualification is separately reported.

### 10.3 Delete decisions, preserve legitimate mechanisms

During G5, after normal-path parity is accepted, delete the production BF16-only
pipeline detection,
phase-disable block, `Process_DSL_BF16_Gemm` dispatch and obsolete request ladder
or recipe-selection code. Remove dead BF16-specific plan wrappers where common
records now carry the authoritative result. Remove or explicitly diagnose
retired recipe options; silently accepting ignored options is not acceptable.

Keep reusable numerical conversion, descriptor/fragment builders, TMA/WGMMA
materialization, verifiers and target information under their correct owners.
They must consume selected common plans, not preserve a hidden bypass. Frozen
reference binaries, golden artifacts and historical evidence remain retained;
deleting production code does not authorize deleting review archives.

## 11. Items For Architectural Review

1. Confirm the reference objective/products in section 2: pilot SIMT and large
   packed cooperative TMA, with the dedicated two-slot event-time result retained
   as a close competitor rather than silently substituted.
2. Review the explicit versioned NVIDIA BF16 default and compatibility handling
   for existing strict/source images; approve the API responsibility boundary.
3. Review the minimal A1-A10 extensions to existing abstractions, especially
   fragment/layout representation, common event proof and complete-cost inputs.
4. Review G0-G6 gates, including the distinction between selected-only parity,
   automatic selection and GPU qualification. No missing model term or archive
   is to be converted into a completed gate by using a hidden reference recipe.
5. Approve the three retargeting abstractions, directory convention and small
   virtual hierarchy in section 4. BF16 traits and H20 resource differences
   are data; a derived class requires a demonstrated behavioral difference.
   Use `be/vho/NVISA/HOPPER/` and `BLACKWELL/` as siblings, H20 as a device
   profile and TPU as an independent next target. No NVIDIA-only common
   contract or TPU implementation claim follows from a synthetic test.
6. Review the configured NVISA/NVIDIA versus TPU target mapping, description
   co-location, exact configure spellings and host-dispatch handoff in section
   4.7. Separate target builds are required; the factory is not a vendor loader.

Related designs:

- [General execution planning](AI-COMPILER-COMMON-EXECUTION-PLANNING.md).
- [P7 hierarchical tiling](AI-COMPILER-OPTIMIZATION-AIO9-HIERARCHICAL-TILING.md).
- [MMA compute realization](AI-COMPILER-MMA-COMPUTE-REALIZATION-DESIGN-v0.1.md).
- [Existing H20 integration design](AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md).
- [Existing H20 implementation queue](AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md).
- [Hardware/resource and memory planning](AI-COMPILER-HARDWARE-RESOURCE-AND-MEMORY-PLANNING-DESIGN-v0.3.md).
