/* Copyright (C) 2026 Open64 Project */

/* VHO PU-local BF16 candidate construction in shared P7/P8/compute/P9 rows.
 * The driver captures source identities and owns the fresh device PU. These
 * copied records have no pointers, no mapped-image representation and no cost
 * ranking authority. Existing materializers remain responsible for executable
 * verification. Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#ifndef dsl_bf16_plan_opt_INCLUDED
#define dsl_bf16_plan_opt_INCLUDED
#include "dsl_wgmma_opt.h"
#include "dsl_gpu_plan.h"

/* Copied identities are meaningful only within the driver's live program-table
 * lifetime. No WN/ST pointer escapes. mapped_source_identity may be zero for
 * old legal inputs; snapshot identity 1 in the local projection is then scoped
 * by owner, node and generation, never installed in a mapped identity table. */
typedef struct {
    UINT32 m, n, k;
    SRCPOS position;
    ST_IDX owner_pu_st;
    DSL_PU_SOURCE_IDENTITY_ID mapped_source_identity;
    DSL_IR_NODE_ID semantic_node_id;
    DSL_IR_VALUE_ID values[3];
    TY_IDX descriptors[3];
    DSL_PRECISION_CONTRACT_RECORD precision;
} VHO_DSL_BF16_GEMM_SOURCE;

/* Decoded target-lowering controls. Zero-valued fields retain the established
 * materializer defaults; candidate construction supplies all policy in shared
 * records before the driver establishes the destination PU. */
typedef struct {
    VHO_DSL_WGMMA_CONTROL control;
    UINT32 wgmma, execution, register_fragment;
} DSL_BF16_FIXED_RECIPE;

/* Owned, copy-safe request; local IDs partition baseline and fixed candidate.
 * Unknown costs and provisional legality cannot enter ordinary ranked P9.
 * Full RF allocation, native padding and hardware timing remain unknown. */
typedef struct {
    VHO_DSL_BF16_GEMM_SOURCE source;
    DSL_GPU_PLAN_STAMP stamp;
    UINT32 request, pack_stores, optimization_level, execution, wgmma;
    UINT32 acceptance_flags;
    UINT32 catalog_mask, catalog_choice;
    DSL_PRECISION_CONTRACT_RECORD precision;
    DSL_TILE_SITE_RECORD tile_site;
    DSL_TILE_PLAN_RECORD tiles[2];
    DSL_TILE_STAGE_RECORD tile_stages[2];
    DSL_FETCH_SITE_RECORD fetch_site;
    DSL_FETCH_PLAN_RECORD movements[2];
    DSL_FETCH_RECORD operands[4];
    DSL_PIPELINE_STAGE_RECORD stages[5];
    DSL_COMPUTE_REALIZATION_RECORD compute;
    DSL_OPT_PLAN_RECORD plan;
    DSL_OPT_CANDIDATE_RECORD candidate;
    DSL_OPT_PLAN_MEMBER_RECORD member;
    DSL_OPT_FORCED_DISPOSITION_RECORD disposition;
    DSL_TENSOR_EVOLUTION_NODE_RECORD representations[4];
    DSL_BF16_SCHEDULE_RECORD schedule;
    DSL_COMPUTE_PROTOCOL_RECORD protocol;
    DSL_COMPUTE_RESOURCE_RECORD resources;
    DSL_COMPUTE_FALLBACK_RECORD fallback;
} DSL_BF16_FIXED_PLAN;

/* Stable identities within this nonpersistent, implemented schedule catalog.
 * These are target recipe constraints, not performance ranks or WHIRL IDs. */
enum DSL_BF16_CANDIDATE_KIND {
    DSL_BF16_CANDIDATE_SIMT = 0,
    DSL_BF16_CANDIDATE_ARRAY,
    DSL_BF16_CANDIDATE_REGISTERS,
    DSL_BF16_CANDIDATE_PANEL,
    DSL_BF16_CANDIDATE_TMA,
    DSL_BF16_CANDIDATE_PACKED,
    DSL_BF16_CANDIDATE_PRODUCER_2,
    DSL_BF16_CANDIDATE_PRODUCER_3,
    DSL_BF16_CANDIDATE_PRODUCER_4,
    DSL_BF16_CANDIDATE_WIDE_ATOM,
    DSL_BF16_CANDIDATE_TILE_128_64,
    DSL_BF16_CANDIDATE_TILE_128_128,
    DSL_BF16_CANDIDATE_PRODUCER_2_PACKED,
    DSL_BF16_CANDIDATE_PRODUCER_3_PACKED,
    DSL_BF16_CANDIDATE_PRODUCER_4_PACKED,
    DSL_BF16_CANDIDATE_COUNT
};

/* Build one complete implemented schedule directly from source and queried
 * target contracts. No legacy selector, compiler-table allocation, probing or
 * cost ranking. The ordinal supplies the recipe, never implicit FP permission:
 * non-SIMT callers must already own explicit experimental acceptance. Unsupported
 * geometry/target/resources leave output unchanged. */
extern BOOL DSL_bf16_candidate_get(const VHO_DSL_BF16_GEMM_SOURCE *source,
    const DSL_GPU_DEVICE_CONTEXT *context, UINT32 ordinal, UINT32 level,
    DSL_BF16_FIXED_PLAN *result, FILE *diagnostic);

/* Apply existing explicit request/fallback compatibility to the source-derived
 * catalog, binding the selected complete plan and admissible-mask witness.
 * Defaults remain strict SIMT; O0-O2 do not enumerate optimized candidates.
 * Unknown timing cannot choose execution. Failure preserves caller output. */
extern BOOL DSL_bf16_candidate_select(const VHO_DSL_BF16_GEMM_SOURCE *source,
    const DSL_GPU_DEVICE_CONTEXT *context, UINT32 request, UINT32 pack_stores,
    UINT32 level, DSL_BF16_FIXED_PLAN *result, FILE *diagnostic);

/* Revalidate the selected tuple's source/context/options and catalog witness,
 * then decode shared rows directly for final materialization. Check current
 * admission facts without constructing candidates, searching or re-running a
 * legacy selector. No source, table, context or output mutation on refusal. */
extern BOOL DSL_bf16_candidate_selected_verify(const DSL_BF16_FIXED_PLAN *plan,
    const VHO_DSL_BF16_GEMM_SOURCE *source, const DSL_GPU_DEVICE_CONTEXT *context,
    UINT32 request, UINT32 pack_stores, UINT32 level,
    DSL_BF16_FIXED_RECIPE *recipe, FILE *diagnostic);

/* Print the established request journal from source/target facts and already
 * selected shared records. Diagnostic formatting has no selection authority,
 * does not allocate compiler IR and never changes a request or selected plan. */
extern void DSL_bf16_candidate_print(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_GPU_DEVICE_CONTEXT *context, FILE *diagnostic);

/* Compare immutable source contracts and actual source IDs without padding or
 * pointer identity; null inputs differ and no source/table is changed. */
extern BOOL DSL_bf16_source_equal(const VHO_DSL_BF16_GEMM_SOURCE *left,
    const VHO_DSL_BF16_GEMM_SOURCE *right);

/* Project one already admitted recipe, validate actual shared stores and all
 * compute/P9 joins, then publish a copy. No WHIRL/table allocation, cost model,
 * probing or output on failure; diagnostic is optional and borrowed. */
extern BOOL DSL_bf16_plan_build(const VHO_DSL_BF16_GEMM_SOURCE *source,
    const DSL_BF16_FIXED_RECIPE *recipe, const DSL_GPU_DEVICE_CONTEXT *context,
    UINT32 request, UINT32 pack_stores, UINT32 optimization_level,
    DSL_BF16_FIXED_PLAN *result, FILE *diagnostic);

/* Revalidate owned topology and source/context/options freshness immediately
 * before device allocation. Decode the authoritative joined rows into existing
 * materializer controls only on success; no WHIRL or request mutation. */
extern BOOL DSL_bf16_plan_decode(const DSL_BF16_FIXED_PLAN *plan,
    const VHO_DSL_BF16_GEMM_SOURCE *source, const DSL_GPU_DEVICE_CONTEXT *context,
    UINT32 request, UINT32 pack_stores, UINT32 optimization_level,
    DSL_BF16_FIXED_RECIPE *recipe, FILE *diagnostic);
#endif
