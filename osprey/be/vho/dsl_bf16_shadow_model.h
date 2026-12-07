/* Copyright (C) 2026 Open64 Project */

/* VHO O3 PU-local typed BF16 shadow work/cost contracts. Reuse HBT2 joins,
 * MMA2 range/provenance vocabulary, shared occupancy and H3 request accounting.
 * No WHIRL/image mutation, native construction, timing defaults or executable
 * selection. Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#ifndef dsl_bf16_shadow_model_INCLUDED
#define dsl_bf16_shadow_model_INCLUDED
#include "dsl_bf16_plan_opt.h"
#include "dsl_compute_model.h"
#include "dsl_movement_cost.h"

/* Rates are per-SM service excluding device-byte service and dependencies;
 * durations are reference cycles per named operation, never GPU measurements.
 * READY is a warp entry including polling (not a single try_wait instruction);
 * PROXY_FENCE is a collective epoch for cooperative publication or one TMA
 * initializer instruction. REGISTER_RATE covers source initialization, descriptor
 * construction/addition and copyout requests, not native instruction counts.
 * UPLOAD/DOWNLOAD are cycles per byte including their transfer-call overhead.
 * PAIR_RNE_RATE must include the NaN-repair path; no zero-NaN assumption exists. */
enum DSL_BF16_SHADOW_SERVICE {
    DSL_BF16_SHADOW_WIDEN_RATE, DSL_BF16_SHADOW_SCALAR_RNE_RATE,
    DSL_BF16_SHADOW_PAIR_RNE_RATE, DSL_BF16_SHADOW_LOCAL_RATE,
    DSL_BF16_SHADOW_ADDRESS_RATE, DSL_BF16_SHADOW_REGISTER_RATE,
    DSL_BF16_SHADOW_GUARD, DSL_BF16_SHADOW_READY,
    DSL_BF16_SHADOW_RELEASE_WAIT, DSL_BF16_SHADOW_RELEASE_ARRIVE,
    DSL_BF16_SHADOW_BARRIER_INIT, DSL_BF16_SHADOW_PROXY_FENCE,
    DSL_BF16_SHADOW_COMMIT, DSL_BF16_SHADOW_WAIT_ZERO, DSL_BF16_SHADOW_TMA_ISSUE,
    DSL_BF16_SHADOW_MMA_FENCE, DSL_BF16_SHADOW_READY_ARRIVE,
    DSL_BF16_SHADOW_BARRIER_INVALIDATE,
    DSL_BF16_SHADOW_SIMT_MUL_DEP, DSL_BF16_SHADOW_SIMT_ADD_DEP,
    DSL_BF16_SHADOW_MAP_SETUP, DSL_BF16_SHADOW_HOST_ALLOC,
    DSL_BF16_SHADOW_UPLOAD, DSL_BF16_SHADOW_DOWNLOAD,
    DSL_BF16_SHADOW_HOST_FREE, DSL_BF16_SHADOW_HOST_SYNC, DSL_BF16_SHADOW_SERVICE_COUNT
};
enum DSL_BF16_SHADOW_OBJECTIVE {
    DSL_BF16_SHADOW_KERNEL = 0, DSL_BF16_SHADOW_WARM = 1,
    DSL_BF16_SHADOW_SETUP = 2, DSL_BF16_SHADOW_OBJECTIVE_COUNT = 3
};
enum DSL_BF16_SHADOW_TERM {
    DSL_BF16_SHADOW_DEVICE, DSL_BF16_SHADOW_SHARED,
    DSL_BF16_SHADOW_COMPUTE, DSL_BF16_SHADOW_ISSUE,
    DSL_BF16_SHADOW_DEPENDENCY, DSL_BF16_SHADOW_PREPARE,
    DSL_BF16_SHADOW_SYNC, DSL_BF16_SHADOW_EPILOGUE,
    DSL_BF16_SHADOW_LAUNCH, DSL_BF16_SHADOW_HOST, DSL_BF16_SHADOW_COMPLETION,
    DSL_BF16_SHADOW_TERM_COUNT
};

/* Exact full-allocation assumptions, independently supplied for this recipe.
 * known=0 leaves every quantity zero/unavailable. known=1 is synthetic model
 * input, not allocation evidence; math/producer RF includes every temporary,
 * shared_static includes native padding, and explicit spill bytes may be zero.
 * alignment=0 encloses both guarded output branches; 2/4 selects a known path. */
struct DSL_BF16_SHADOW_ALLOCATION {
    UINT32 known, alignment;
    uint64_t math_register_bytes, producer_register_bytes;
    uint64_t shared_static_bytes, spill_read_bytes, spill_write_bytes;
};

/* Explicit scenario assumptions: warm_reuse=1 means buffers/maps prebound and
 * unchanged inputs resident across invocations; setup includes allocations, map
 * encoding, transfers, launch, completion and release. tensor_map_bytes is the
 * caller-authenticated ABI size, not a compiler timing or allocation default. */
struct DSL_BF16_SHADOW_MODEL {
    UINT32 version, warm_reuse;
    uint64_t tensor_map_bytes;
    DSL_GPU_PLAN_STAMP binding;
    DSL_COMPUTE_MODEL_RECORD rates;
    DSL_COMPUTE_MODEL_RANGE services[DSL_BF16_SHADOW_SERVICE_COUNT];
};

/* All traffic below is logical requested work, not measured transactions,
 * cache hits or spills. Atom participation is warpgroup-level, never 128 issues.
 * Fragment array traffic remains separate from explicit native spill demand. */
struct DSL_BF16_SHADOW_WORK {
    uint64_t m, n, k, ctas, panels, math_groups, threads;
    uint64_t useful_flops, executed_flops, atoms, operand_loads;
    uint64_t source_reads, source_writes, unique_input, unique_output;
    uint64_t shared_writes, shared_reads, fragment_bytes, accumulator_bytes;
    uint64_t issues, copy_issues, completions, cta_barriers, ready_waits, barrier_inits;
    uint64_t ready_epochs, ready_threads, barrier_invalidations, mma_fences;
    uint64_t descriptor_builds, descriptor_adds, scalar_initializations, copyout_assignments;
    uint64_t simt_volatile_bytes, startup_panels, steady_panels, drain_groups;
    uint64_t release_waits, release_arrivals, proxy_fences;
    uint64_t output_elements, scalar_stores, packed_stores, guards;
    uint64_t logical_shared, dynamic_shared;
};

/* POD cache payload: no pointers, native handles or callback state. Known bits
 * distinguish unavailable objectives from legitimate zero duration. Scenarios
 * are conditional serialized-service estimates, not hardware interval bounds. */
struct DSL_BF16_SHADOW_RESULT {
    UINT32 version, family, profile, scenario, unit, provenance;
    UINT32 known_mask, occupancy_known, eligible, source_line;
    DSL_HARDWARE_RESOURCE_RECORD resources;
    UINT32 sms, resident_cap, alignment, warm_reuse;
    uint64_t tensor_map_bytes;
    VHO_DSL_BF16_GEMM_SOURCE source;
    DSL_COMPUTE_MODEL_RANGE host_services[6], launch_service;
    ST_IDX owner_pu_st;
    DSL_IR_NODE_ID semantic_node_id;
    DSL_IR_VALUE_ID semantic_value_id;
    UINT64 generation;
    DSL_GPU_PLAN_STAMP binding;
    DSL_NUMERICAL_CONTRACT_RECORD numerical;
    DSL_BF16_SHADOW_WORK work;
    uint64_t rounded_registers, rounded_shared, resident, limiting;
    uint64_t full_rounds, tail_ctas, unused_slots;
    uint64_t costs[DSL_BF16_SHADOW_OBJECTIVE_COUNT][3];
    uint64_t terms[3][DSL_BF16_SHADOW_TERM_COUNT];
};

/* Create an entirely unavailable typed model for an exact HBT2 source/target
 * and SIMT companion or matching WGMMA family. Publish only on success. */
extern BOOL DSL_bf16_shadow_unknown(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_GPU_DEVICE_CONTEXT *context, UINT32 family,
    DSL_BF16_SHADOW_MODEL *model);

/* Verify the complete fixed handoff and explicit model/allocation, project
 * typed work and conditional per-SM/device services with occupancy full/tail
 * rounds. Unknown inputs publish counts with unavailable costs; malformed,
 * overflow or work-budget failure leaves result unchanged. No native actions.
 * working_items bounds both work and transient storage before expansion. */
extern BOOL DSL_bf16_shadow_analyze(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_GPU_DEVICE_CONTEXT *context, const DSL_BF16_SHADOW_MODEL *model,
    const DSL_BF16_SHADOW_ALLOCATION *allocation, uint64_t working_items,
    DSL_BF16_SHADOW_RESULT *result, FILE *diagnostic);

/* Full length-framed semantic cache identity includes source policy, actual
 * identities, target/context, recipe, every model/range/resource/allocation and
 * all objective assumptions. Invalid inputs yield an empty key without mutation. */
extern std::string DSL_bf16_shadow_key(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_BF16_SHADOW_MODEL *model, const DSL_BF16_SHADOW_ALLOCATION *allocation);

/* One proposal and miss reservation in the existing request owner precedes
 * analysis. Cache success includes unknown-timing records. Budget/malformed
 * failure preserves output and caches no apparently complete estimate. */
extern BOOL DSL_bf16_shadow_evaluate(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_GPU_DEVICE_CONTEXT *context, const DSL_BF16_SHADOW_MODEL *model,
    const DSL_BF16_SHADOW_ALLOCATION *allocation, DSL_H3_SEARCH *owner,
    DSL_BF16_SHADOW_RESULT *result, BOOL *cache_hit, FILE *diagnostic);

/* Compare one declared objective only when source/numerical/context/scenario/
 * units match. Lowest ordinal wins nominal ties; bounded winner requires a
 * complete catalog and strict envelope separation. No execution output exists.
 * Invalid/incompatible records leave outputs unchanged; zero denotes none. */
extern BOOL DSL_bf16_shadow_rank(const DSL_BF16_SHADOW_RESULT *results,
    UINT32 count, UINT32 objective, BOOL complete_catalog,
    UINT32 *nominal, UINT32 *bounded);

/* Emit versioned shadow-only diagnostics, explicitly printing unknown timing,
 * allocation and internal precision. Never attach rows/comments to WHIRL. */
extern void DSL_bf16_shadow_print(FILE *file, UINT32 ordinal,
    const DSL_BF16_SHADOW_RESULT *result);
#endif
