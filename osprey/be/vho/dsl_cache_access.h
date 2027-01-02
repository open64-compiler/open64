/* Copyright (C) 2026 Open64 Project */

/* Selected-PU VHO cache state/value and independently declared access checks.
 * Facts are invocation-local, never persistent authority or a complete decode
 * certificate. No producer, operation version or mapped layout is changed.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-D.md. */
#ifndef DSL_CACHE_ACCESS_INCLUDED
#define DSL_CACHE_ACCESS_INCLUDED

#include "dsl_entry_declarations.h"
#include "dsl_executable_interface.h"

/* Caller-pool-owned copy of proved identity/access joins, invalid after any
 * IR/table edit. The state ownership flag is deliberately not an authority bit. */
typedef struct {
    DSL_CACHE_DECLARATION declaration;
    DSL_IR_VALUE_ID input_value;
    DSL_IR_VALUE_ID result_value;
    DSL_IR_NODE_ID grantee_node;
    UINT32 read_count;
    UINT32 effect_count;
} VHO_DSL_CACHE_ACCESS_FACT;

/* Successful selected-PU proof summary; arrays share the caller pool lifetime. */
typedef struct {
    ST_IDX owner;
    VHO_DSL_CACHE_ACCESS_FACT *bindings;
    UINT32 binding_count;
    UINT32 read_count;
    UINT32 effect_count;
} VHO_DSL_CACHE_ACCESS_RESULT;

/* Independently check all executable accesses to explicitly bound states and
 * tensors in the selected resident PU, using current declarations as obligations
 * only. Reuse structural/native gatekeepers; never inspect old REGION rows,
 * switch scopes or infer grants from effects/names/flags. Support bounded
 * one-layer native Attention v1 READ and direct returned-value transport with
 * actual incoming/formal/value/operand joins. Read-only inputs may alias at
 * runtime: no disjointness is asserted. Rebindings, CFG, indirect/opaque aliases,
 * multi-layer stage proof, writable freshness and legacy v2 append/result gaps
 * return explicit refusal. OK proves only these binding/access joins, not
 * functional append, full result publication or strict profile execution.
 * A real caller pool owns successful arrays; on non-OK leave *result untouched.
 * The caller keeps scope/maps/WNs alive; allocation follows compiler policy. */
extern DSL_INTERFACE_STATUS VHO_DSL_cache_access_check
    (PU_Info *pu, MEM_POOL *pool, UINT32 node_limit,
     VHO_DSL_CACHE_ACCESS_RESULT *result, FILE *diagnostic);

#endif /* DSL_CACHE_ACCESS_INCLUDED */
