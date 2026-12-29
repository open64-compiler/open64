# AI compiler optimization design v0.16

## 1. Three-Layer Retargeting Convention

This additive revision preserves [v0.15](AI_compiler_optimization_design_v0.15.md)
and adopts the three-layer retargeting convention for multi-step tiling. The
[detailed H20 lowering plan](AI-COMPILER-H20-GENERAL-TILING-LOWERING-PLAN-v0.1.md)
contains the proposed interface, lowering sequence and framework augmentations;
the [implementation queue](AI-COMPILER-OPTIMIZATION-IMPLEMENTATION-PLAN.md#three-layer-retargeting-and-h20-general-framework-correction)
defines the work and evidence before coding starts. This revision changes no
compiler behavior, option, native IR format or hardware qualification status.

| Layer | Responsibility | Prohibited substitution |
| --- | --- | --- |
| Architecture description tables | Composed datatype/operation, execution/storage topology, movement/event, resource, toolchain and service-model facts with exact identity and evidence | A winning recipe, program matcher or optimization policy hidden in a table |
| Common optimization algorithm | Characterization and jointly refined partition, representation, placement, tiling, compute, resource/lifetime and scheduling alternatives; complete profitability and selection | A separate optimizer per board, datatype or instruction family |
| Architecture-specific APIs | Target constraints, instruction-specific work/service components, selected realization and verification through a small virtual interface | An override of common selection, allocation, pipeline scheduling, PU ownership or CUDA emission policy |

The algorithm uses the target interface; targets do not inherit the algorithm
and replace it. Common facts stay in existing tensor/representation/plan
contracts, not an additional executable graph. The shared Work Partition,
Resource Lifetime and Execution Events abstractions remain the planning basis.

## 2. Data Descriptions And Specialized Behavior

Common datatype descriptions retain BF16 identity, storage/conversion traits
and distinctions between input, product, partial, outer and result formats.
NVIDIA instruction guarantees, operand layouts, fragments and synchronization
specialize operations on those types. BF16 is not a NVIDIA-only type class.

Extend the existing target-info profile/hierarchy/query services, rather than
add another hardware or precision registry. Keep immutable ISA facts separate
from resolved device/partition limits, runtime reservations, budgets and model
calibration. Unknown quantities retain units, provenance and explicit unknown
state; no other board's numbers or zero-cost defaults fill missing evidence.

Initially H20 is a resolved profile used by Hopper behavior under `sm_90a`.
Different capacities, SM counts or bandwidths select data, not an H20-specific
optimizer class. A new derived class requires a demonstrated behavioral
difference. The architecture spelling alone still supplies no board identity,
allocation permission or numerical acceptance.

## 3. Virtual Interface And Directory Boundaries

```text
Common execution planner uses DSL_TARGET_HOOKS

DSL_TARGET_HOOKS
  +-- DSL_NVIDIA_TARGET_HOOKS
  |     +-- DSL_NVIDIA_HOPPER_TARGET_HOOKS
  |     +-- DSL_NVIDIA_BLACKWELL_TARGET_HOOKS   future, when qualified
  +-- DSL_TPU_TARGET_HOOKS                    future independent peer
```

Keep additional descriptions beside the existing
`osprey/common/targ_info/isa/<BUILD_TARGET_DIR>/`, `abi/<BUILD_TARGET_DIR>/` and
`proc/<BUILD_TARGET_DIR>/` tables, behind shared queries in `targ_info/access`.
Current AI rows are in `access/dsl_memory_hierarchy.cxx` and
`access/dsl_compute_profile.cxx`; consolidate specialized values into the
configured target description family rather than duplicate authoritative data.
The initial semantic-planning interface/factory and common algorithm remain
in `osprey/be/vho`. Specialized VHO APIs use the existing `NVISA` target key:

```text
be/vho/
    common planning and dsl_target_hooks.h
    NVISA/
        shared NVIDIA API implementation/helpers
        HOPPER/       Hopper behavior and selected WHIRL realization
        BLACKWELL/    sibling behavior, not Hopper-derived
    TPU/              independent configured target
```

Do not create a parallel `be/vho/NVIDIA/` tree or an H20 optimizer directory.
H20 is a device/resource profile used by the Hopper specialization. Only
genuinely common behavior belongs in the shared NVIDIA base; neither Hopper
nor Blackwell inherits from the other. This does not authorize wholesale file
relocation or claim any proposed directory/class is implemented.

VHO-owned target constraints and selected WHIRL realization stay under VHO.
Native instruction/OP expansion stays in CG, and CUDA spelling stays in
`whirl2c`; target identity alone is not a reason to move those services.

Virtual methods resolve target numerical requirements, refine compatible
compute/layout/event constraints, describe instruction-specific work, supply
service components, materialize a selected operation and verify it. Identical
description access is nonvirtual. There is no virtual `Optimize`, `Select_plan`,
`Allocate_storage`, `Schedule_pipeline` or `Emit_CUDA` replacement.

A driver/request-owned immutable target-neutral context binds exact data and
supported in-family behavior. The configured output target determines which
family implementation is linked; a profile cannot switch between NVIDIA and
TPU. Planning calls do not mutate native IR. Selected
realization borrows the owner's established PU inside its transaction; no
target method switches PU or reopens search. Ordinary status/diagnostics and
existing backend/DSO contracts apply; no runtime plugin ABI, persisted vtable,
new RTTI requirement or cross-library exception protocol is introduced.

### Separate compiler configurations

Build NVIDIA and TPU compilers separately, as with existing RISC-V and x86
output targets. Reuse `configure.ac`, `BUILD_TARGET`/`BUILD_TARGET_DIR`, target-info
generation, backend source selection and phase/library installation paths.
The build host is not the output target. Within a NVIDIA build, `sm_90a` and
the resolved H20 profile select supported ISA/device variants, not a vendor.

The existing make setup recognizes `NVISA`, with ISA/ABI/processor directories;
the configure output-target switch still needs reviewed accelerator wiring.
TPU registration is future work. Exact new triplets and any necessary NVIDIA
alias require review. Do not infer modern H20 support from legacy dummy
scheduling tables or use CPU cache defaults as GPU facts. G1 must prove table/
header/phase identity, link isolation, wrong-family diagnostics and preservation
of existing RISC-V/x86 configuration behavior. No build scripts change in this
documentation PR.

## 4. TPU Is An Independent Target

TPU is the next anticipated architecture, not a NVIDIA subclass or CUDA
fallback. The common interface expresses execution groups, storage/resource
nodes, access relations, legal movement and typed completion constraints.
It must not require 32-lane warps, CTAs, `__shared__`, an HBM/SMEM/RF hierarchy,
TMA/WGMMA, a GPU-named context or CUDA emission.

NVIDIA-specific tags and fields remain behind target projections. Blackwell
does not inherit Hopper accumulator/completion assumptions merely for code
reuse. Future TPU generation properties must come from a reviewed description,
not inferred NVIDIA values. A synthetic non-NVIDIA test provider proves this
boundary before real TPU support; it proves neither a TPU backend nor TPU
correctness, runtime integration or performance.

## 5. H20 Through The General Framework

Preserve BF16 inputs/output and FP32 accumulation. Resolve the applicable
NVIDIA BF16 default through the target API, without an experimental acceptance
or recipe option. The policy is operator-scoped and versioned, not global
fast math or permission to narrow FP32. Explicit stricter source contracts and
old mapped-image meanings remain binding. Detailed policy compatibility is a
review gate before implementation, not an implicit reinterpretation of v4.

Source semantics, PREOPT canonicalization and applicable WOPT/LNO analyses
feed common characterization and complete-plan selection. Target methods
refine requirements and realize only the selected plan; WHIRL remains the
executable authority. Driver-owned device-PU publication and host launch/setup
consume that same plan. Removing the BF16 phase bypass does not mean blindly
enabling phases on unsupported intermediate representations.

The reference products are the best documented existing Open64 H20 recipes
under the proposed synchronized warm-invocation objective: ordered typed SIMT
for `128 x 128 x 144`, and packed cooperative two-slot TMA/WGMMA for `1024^3`.
Historical timing and archive authentication remain separate from fresh checks.
The reference is an independent comparator, never a shape-to-recipe selector.

The end goal is identical `.cu` from ordinary O3, resolved H20 profile,
`sm_90a` and normal output controls, without special compute, tile, producer,
TMA or packed-store flags. Complete analytical model selection, fixed-plan
lowering parity, normal driver routing and native GPU qualification are
distinct gates. Unknown costs cannot manufacture the expected reference.

## 6. Implementation And Review Discipline

The G0-G6 correction queue is planned, not implemented. It covers reference
and architecture approval; typed contracts/interface binding; complete common
candidates; storage/event and selected-lowering parity; automatic common
selection; normal driver integration and bypass deletion; and qualification.
Every gate states what existing trace/report tools must summarize.

Apply `AGENTS.md`'s semantic-generalization requirement before a fix: identify
the invariant and shared/differing attributes, inspect the owning abstraction
and related cases, reuse its mechanism and escalate ambiguous architectural
boundaries before introducing a separate path. Preserve native image contracts,
phase/scope and O-level boundaries, numerical correctness, option-controlled
compact `.t` traces, source lines and immutable before/after artifacts.

Earlier HBT/Blackwell/research milestones and measured receipts retain their
historical scope. This convention supersedes their use of a permanent BF16
checkpoint, forced-only production architecture or NVIDIA-shaped common
interface as the forward design; it does not rewrite evidence or claim any
new default, class, directory, optimization or target is implemented.
