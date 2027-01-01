/* Copyright (C) 2026 Open64 Project */

/* Mandatory VHO entry-obligation lifetime in one driver-selected PU. Native
 * declarations remain persistent; snapshots and executable proofs are local
 * to this guard. No legacy producer, mapped format or optimizer option changes.
 * Designs: doc/AI-COMPILER-DSL-REGION-DRR1-C.md and
 * doc/AI-COMPILER-DSL-REGION-DRR1-D.md. */
#ifndef DSL_ENTRY_ADMISSION_INCLUDED
#define DSL_ENTRY_ADMISSION_INCLUDED

#include "dsl_entry_declarations.h"
#include "dsl_executable_interface.h"
#include "pu_info_storage.h"

/* Invocation-local obligation, never a mapped row or semantic certificate. */
typedef struct {
    DSL_ENTRY_BINDING binding;
    TY_IDX ty;
} VHO_DSL_ENTRY_ROLE_BINDING;

class VHO_DSL_ENTRY_GUARD {
    PU_INFO_STORAGE _storage;
    PU_Info *_pu;
    ST_IDX _owner;
    const void *_symbols;
    const void *_map;
    UINT32 _profile;
    INT32 _layers;
    VHO_DSL_ENTRY_ROLE_BINDING *_inputs;
    VHO_DSL_ENTRY_ROLE_BINDING *_results;
    UINT32 _input_count;
    UINT32 _result_count;
    BOOL _captured;
    BOOL _unprofiled_lowering;
    DSL_CACHE_DECLARATION *_caches;
    UINT32 _cache_count;

    /* A borrowed PU and an owned pool have one lifetime owner. */
    VHO_DSL_ENTRY_GUARD(const VHO_DSL_ENTRY_GUARD &);
    /* Do not copy or transfer retained entry obligations implicitly. */
    VHO_DSL_ENTRY_GUARD &operator=(const VHO_DSL_ENTRY_GUARD &);
public:
    /* Allocation-free construction; Capture starts the real snapshot pool.
     * The storage member releases it on every scope exit, including refusal. */
    VHO_DSL_ENTRY_GUARD();

    /* Capture structural obligations before optional passes, exactly once.
     * Require the resident selected PU/scope/map; never select a foreign PU.
     * This is not semantic admission. Failure leaves IR untouched and the
     * guard unusable; caller keeps PU metadata alive until guard destruction. */
    DSL_INTERFACE_STATUS Capture(PU_Info *pu, FILE *diagnostic);

    /* Preserve the existing direct lowerer's unprofiled working-tree API,
     * including a native BLOCK without a resident FUNC_ENTRY. Scan both the
     * available source and working tree before mutation; any private entry
     * declaration requires full selected-PU capture instead. This absence-only
     * lane grants no profile proof or foreign-scope access. */
    DSL_INTERFACE_STATUS Capture_lowering(PU_Info *pu, WN *tree, FILE *diagnostic);

    /* Mandatory source admission/revalidation at all optimization levels.
     * Check current entry/cache declarations and grants against retained
     * obligations, then recompute executable inputs/results independently. No declaration kid, legacy row
     * or comment supplies proof. Missing/changed roles diagnose; unavailable
     * topology/alias/state proof returns UNSUPPORTED. No proof is cached and
     * no IR is mutated. All four initial strict profiles remain unsupported. */
    DSL_INTERFACE_STATUS Revalidate(PU_Info *pu, FILE *diagnostic) const;

    /* Gate the semantic-lowering exit after its executable postconditions.
     * Accept an ordinary/legacy tree only if no private obligations appeared.
     * A strict guard refuses even if a pass stripped every declaration. No
     * current strict profile has the full source/lowered correspondence proof
     * required for consumption; leave declarations attached on refusal. The
     * working tree may be an isolated copy belonging to the same selected PU. */
    DSL_INTERFACE_STATUS Check_consumption(PU_Info *pu, WN *tree,
                                           FILE *diagnostic) const;
};

/* Fresh mandatory entry check for direct lowering/checkpoint callers. The
 * backend driver additionally retains a guard across optional passes so that
 * removing every declaration cannot downgrade an already captured contract. */
extern DSL_INTERFACE_STATUS VHO_DSL_entry_admit(PU_Info *pu, FILE *diagnostic);

#endif /* DSL_ENTRY_ADMISSION_INCLUDED */
