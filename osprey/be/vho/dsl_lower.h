/*
 * Copyright (C) 2026 Open64 Project
 */

/* VHO lowering contracts for active DSL PUs and driver-owned CUDA entries.
 * These interfaces consume verified WHIRL without changing the mapped
 * format. Designs: doc/WHIRL-DSL-INFRASTRUCTURE.md and
 * doc/AI-COMPILER-NATIVE-SOFTMAX-CONTRACT-v0.1.md and
 * doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */

#ifndef dsl_lower_INCLUDED
#define dsl_lower_INCLUDED

#include <stdio.h>

#include "defs.h"
#include "dsl_physical_plan_opt.h"
#include "dsl_fetch_pipeline.h"
#include "dsl_compute_realization.h"
#include "dsl_bf16_plan_opt.h"
#include "dsl_bf16_shadow_model.h"

class WN;
struct pu_info;

typedef struct {
    UINT32 native_node_count;
    UINT32 compatibility_node_count;
    UINT32 lowered_node_count;
    UINT32 unsupported_node_count;
    UINT32 malformed_node_count;
    UINT32 remaining_executable_carrier_count;
    UINT32 state_read_count;
    UINT32 state_modify_count;
    UINT32 physical_plan_site_count;
    UINT32 physical_provider_site_count;
    UINT32 physical_provider_lowered_count;
} VHO_DSL_LOWER_RESULT;

/* DSL-specific peer of the existing language-oriented VHO_Lower_Driver.
 * Mandatory entry admission precedes optional optimization at every level;
 * revalidation and terminal consumption checks cannot be disabled by options. */
extern WN *VHO_DSL_Lower_Driver (struct pu_info *pu_info, WN *tree);

/* The driver owns device PUs and atomic program-boundary publication. Count
 * inspects staged handoffs; Take constructs one validated device PU and copies
 * its selected fetch record to caller storage. No analysis pointers escape. */
extern UINT32 VHO_DSL_CUDA_Program_Kernel_Count(void);
extern BOOL VHO_DSL_CUDA_Take_Program_Kernel
    (UINT32 ordinal, struct pu_info **device_pu, UINT32 *plan_id,
     UINT32 *tile_id, ST_IDX *owner, DSL_FETCH_PLAN_RECORD *fetch,
     FILE *diagnostic);

/* Admit a verified standalone dense BF16 matmul in the active source PU.
 * Borrow the source and copy actual value/type/owner IDs and strict source policy only on success;
 * target capability supplies no source precision or reassociation permission. */
extern BOOL VHO_DSL_bf16_gemm_source(struct pu_info *source_pu,
    VHO_DSL_BF16_GEMM_SOURCE *facts, FILE *diagnostic);

/* Resolve historical forced admission into an owned shared plan before any
 * device allocation. Output changes only on success; timing stays unknown. */
extern BOOL VHO_DSL_bf16_gemm_plan(const VHO_DSL_BF16_GEMM_SOURCE &facts,
    DSL_BF16_FIXED_PLAN *plan, FILE *diagnostic);

/* Prepare an explicit detached ordinal without rewriting process options.
 * Reuse forced admission/fallback; no native allocation or execution grant. */
extern BOOL VHO_DSL_bf16_gemm_plan_request(const VHO_DSL_BF16_GEMM_SOURCE &facts,
    UINT32 request, BOOL pack_stores, DSL_BF16_FIXED_PLAN *plan, FILE *diagnostic);

/* Optional O3 ai_opt_trace consumer: share driver-owned global budgets and
 * report unknown/shadow-only alternatives without changing the forced plan. */
extern void VHO_DSL_bf16_gemm_shadow(const DSL_BF16_FIXED_PLAN &forced,
    DSL_H3_SEARCH *owner);

/* Revalidate live source/context/options and joined rows, then construct only
 * the decoded selection in a fresh driver-owned PU. Rejection leaves output
 * identity unchanged; existing executable verifiers gate publication. */
extern struct pu_info *VHO_DSL_bf16_gemm_selected_device(
    const DSL_BF16_FIXED_PLAN &plan, BOOL *selected_wgmma, FILE *diagnostic);

/* Compatibility wrapper prepares the shared serial/SIMT/WGMMA handoff for a
 * fresh driver-owned device PU and restores caller scope. Copy selected path
 * identity only on success. The driver publishes the verified result. */
extern struct pu_info *VHO_DSL_bf16_gemm_device(
    const VHO_DSL_BF16_GEMM_SOURCE &facts, BOOL *selected_wgmma,
    FILE *diagnostic);

/* Lower using the caller's validated tile and staged device ordinal. Publish
 * the copied host tree only after lowering and canonical checks succeed. */
extern BOOL VHO_DSL_Lower_Verified_Program_Unit_With_Generated_Tile_Bound
    (struct pu_info *pu_info, WN **tree,
     const DSL_TILE_PLAN_RECORD *tile, UINT32 device_entry_ordinal,
     FILE *diagnostic, VHO_DSL_LOWER_RESULT *result);

/* Lower a gatekeeper-verified tree only after mandatory entry admission.
 * Refuse unsupported private obligations before mutation; direct lowering
 * otherwise retains its existing caller-owned failure/rollback contract.
 * Straight-line callable source flow uses the shared runtime-handle ABI and may
 * replace the entry: reload PU_Info_tree_ptr on success. Original tensor types
 * and logical image rows remain inspection evidence; no foreign PU is activated.
 * See doc/AI-COMPILER-DSL-REGION-DRR3-CALLABLE.md. */
extern BOOL VHO_DSL_Lower_Verified_Program_Unit
                                (struct pu_info *pu_info,
                                 WN *tree,
                                 FILE *diagnostic,
                                 VHO_DSL_LOWER_RESULT *result);
/*
 * Apply a reviewed physical plan to a copied tree. The owning PU and caller's
 * tree pointer change only after lowering and canonical verification succeed.
 */
extern BOOL VHO_DSL_Lower_Verified_Program_Unit_With_Physical_Plan
                                (struct pu_info *pu_info,
                                 WN **tree,
                                 const DSL_PHYSICAL_PLAN_ANALYSIS
                                     *physical_plan,
                                 FILE *diagnostic,
                                 VHO_DSL_LOWER_RESULT *result);

/*
 * Apply one proven generated F32 tile to a copied PU. The caller must own the
 * selected AIO-9 record and matching emitted kernel source. Failure leaves
 * the original tree and PU binding unchanged.
 */
extern BOOL VHO_DSL_Lower_Verified_Program_Unit_With_Generated_Tile
                                (struct pu_info *pu_info,
                                 WN **tree,
                                 const DSL_TILE_PLAN_RECORD *tile,
                                 FILE *diagnostic,
                                 VHO_DSL_LOWER_RESULT *result);

/* Retained DSL comments are inspection evidence, not executable carriers. */
extern BOOL VHO_DSL_Lowered_Tree_Is_Canonical
                                (WN *tree,
                                 FILE *diagnostic,
                                 UINT32 *remaining_carrier_count);

#endif /* dsl_lower_INCLUDED */
