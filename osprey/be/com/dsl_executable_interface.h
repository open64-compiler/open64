/* Copyright (C) 2026 Open64 Project */

/* Read-only, selected-PU executable boundary facts and legacy comparison.
 * All results are transient, caller-pool-owned views invalidated by IR edits.
 * No producer switch, mapped layout, profile or authority proof is introduced.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-B.md. */
#ifndef DSL_EXECUTABLE_INTERFACE_INCLUDED
#define DSL_EXECUTABLE_INTERFACE_INCLUDED

#include <stdio.h>
#include "defs.h"
#include "symtab_idx.h"
#include "mempool.h"
class WN;
struct pu_info;
typedef struct pu_info PU_Info;

typedef enum {
    DSL_INTERFACE_OK = 0,
    DSL_INTERFACE_MISMATCH = 1,
    DSL_INTERFACE_UNSUPPORTED = 2,
    DSL_INTERFACE_INVALID = 3
} DSL_INTERFACE_STATUS;

typedef enum {
    DSL_INTERFACE_READ = 1,
    DSL_INTERFACE_ADDRESS = 2,
    DSL_INTERFACE_CALL = 4,
    DSL_INTERFACE_RETURN = 8,
    DSL_INTERFACE_FORMAL_RESULT = 16,
    DSL_INTERFACE_MODEL_INPUT = 32,
    DSL_INTERFACE_OUTSIDE_USE = 64,
    DSL_INTERFACE_PROJECTED = 128,
    DSL_INTERFACE_FORMAL_INPUT = 256
} DSL_INTERFACE_FACT_FLAG;

/* Typed source identity plus physical witness; interface_st names an actual
 * result formal when applicable, never a declared or invented output channel.
 * Ordinal is deterministic discovery order; source_ordinal is a physical
 * input formal/model-input ABI identity or all-ones. No alias/permission bit is inferred from any ST flag. */
typedef struct {
    ST_IDX st;
    ST_IDX physical_st;
    ST_IDX interface_st;
    TY_IDX ty;
    UINT32 value_id;
    UINT32 ordinal;
    UINT32 source_ordinal;
    UINT32 flags;
    const WN *definition;
    const WN *witness;
} DSL_INTERFACE_FACT;

/* Arrays belong to the supplied real pool, WNs to the resident PU. No partial
 * fact set is published on failure. A successful result is a dataflow boundary,
 * not a strict-profile, complete effect, no-alias or K/V authority certificate. */
typedef struct {
    ST_IDX owner;
    const WN *boundary;
    DSL_INTERFACE_FACT *inputs;
    UINT32 input_count;
    DSL_INTERFACE_FACT *results;
    UINT32 result_count;
    DSL_INTERFACE_FACT *escapes;
    UINT32 escape_count;
} DSL_EXECUTABLE_INTERFACE;

/* Derive from the executable body alone. boundary must be a uniquely attached
 * BLOCK in this selected resident PU; node_limit bounds physical traversal.
 * Support straight-line unique direct definitions and result ABI; diagnose
 * joins, indirect memory/alias ambiguity and unbound state proof explicitly.
 * Ignore declaration/comment kids. Never switch PU, mutate IR/tables, or read
 * legacy REGION rows. On non-OK preserve *result; allocation follows compiler
 * policy. Caller retains pool/scope and discards facts after any IR edit. */
extern DSL_INTERFACE_STATUS DSL_executable_interface_derive
    (PU_Info *pu, const WN *boundary, MEM_POOL *pool, UINT32 node_limit,
     DSL_EXECUTABLE_INTERFACE *result, FILE *diagnostic);

/* Recompute executable facts for this attached legacy REGION body, then read
 * its rows only as a comparison oracle. Compare input first-use order and all
 * actual results/escapes. Callable inputs may instead follow proven physical
 * formal order; legacy result ordinal need not start at zero. Flags
 * demanding authority/no-alias proof return UNSUPPORTED. Never mutate rows or
 * use them to seed facts. Publish completed facts before comparison, including
 * comparison refusals; a derivation refusal leaves *result unchanged. */
extern DSL_INTERFACE_STATUS DSL_executable_interface_compare_legacy
    (PU_Info *pu, const WN *region, MEM_POOL *pool, UINT32 node_limit,
     DSL_EXECUTABLE_INTERFACE *result, FILE *diagnostic);

#endif /* DSL_EXECUTABLE_INTERFACE_INCLUDED */
