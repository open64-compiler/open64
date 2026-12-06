/* Copyright (C) 2026 Open64 Project */

/* VHO PU-local HBT2 fixed-request bridge into shared P7/P8/compute/P9 rows.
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

/* Completed legacy admission, not another candidate selector. Zero legacy
 * control fields keep their historical meanings. Build consumes this once;
 * materialization obtains its controls only by decoding the joined rows. */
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
