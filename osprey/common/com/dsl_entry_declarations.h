/* Copyright (C) 2026 Open64 Project */

/* Typed, persistent entry declarations use ordinary PRAGMA/XPRAGMA WNs and
 * native ST references. Construction/structural verification is active-PU
 * only; no model discovery, CFG proof, scope switching or mapped table is
 * introduced. Designs: doc/AI-COMPILER-DSL-REGION-DRR1-A.md and
 * doc/AI-COMPILER-DSL-REGION-DRR1-D.md. */
#ifndef DSL_ENTRY_DECLARATIONS_INCLUDED
#define DSL_ENTRY_DECLARATIONS_INCLUDED

#include <stdio.h>
#include "defs.h"
#include "symtab_idx.h"
#include "srcpos.h"
#include "dsl_ir_image.h"

struct pu_info;
typedef struct pu_info PU_Info;

#define DSL_ENTRY_DECLARATION_VERSION 1

/* Persisted scalar domains; append values without changing old meanings. */
typedef enum {
    DSL_ENTRY_PROFILE_PREFILL = 1,
    DSL_ENTRY_PROFILE_DECODE = 2,
    DSL_ENTRY_PROFILE_PREFILL_CALLEE = 3,
    DSL_ENTRY_PROFILE_DECODE_CALLEE = 4
} DSL_ENTRY_PROFILE;

typedef enum {
    DSL_ENTRY_ROLE_TOKENS = 1,
    DSL_ENTRY_ROLE_POSITION = 2,
    DSL_ENTRY_ROLE_ACTIVATION = 3,
    DSL_ENTRY_ROLE_KEY_CACHE = 4,
    DSL_ENTRY_ROLE_VALUE_CACHE = 5,
    DSL_ENTRY_ROLE_PARAMETER = 6,
    DSL_ENTRY_ROLE_LOGITS = 7
} DSL_ENTRY_ROLE;

/* Borrowed construction input, not a mapped record. Both symbols must be
 * resident locals of the selected PU and have exactly the same valid TY. */
typedef struct {
    ST_IDX symbol;
    ST_IDX value;
    UINT32 ordinal;
    DSL_ENTRY_ROLE role;
} DSL_ENTRY_BINDING;

/* Borrow arrays for this call only. Ordinals must be dense from zero in each
 * direction; symbols are unique per direction. This declares obligations,
 * not executable topology, alias guarantees or state-access authority. */
typedef struct {
    ST_IDX owner;
    UINT32 version;
    DSL_ENTRY_PROFILE profile;
    INT32 layer_count;
    const DSL_ENTRY_BINDING *inputs;
    UINT32 input_count;
    const DSL_ENTRY_BINDING *results;
    UINT32 result_count;
    SRCPOS source_position;
} DSL_ENTRY_DECLARATION_REQUEST;

/* Append a complete declaration set to the selected resident PU. Reject bad
 * owner/schema/references or an existing set before allocating WNs/mutating
 * the entry. New WNs use caller-established compiler pools; no symbol/type
 * is created or scope selected. Allocation failure follows compiler policy. */
extern BOOL DSL_entry_declarations_attach
    (PU_Info *pu, const DSL_ENTRY_DECLARATION_REQUEST *request,
     FILE *diagnostic);

/* Verify entry placement, version, owner, scalar domains and paired direct
 * typed references in one PU; ignore declarations as executable-use evidence.
 * Placement includes cache directives; their remaining structural contract
 * requires DSL_cache_declarations_validate below.
 * Legacy absence is valid unless required is TRUE. A present set requires
 * the PU's resident selected scope/map. FALSE diagnoses without mutation;
 * this is not independent graph/result/capability proof or phase dispatch. */
extern BOOL DSL_entry_declarations_validate
    (PU_Info *pu, BOOL required, FILE *diagnostic);

/* Version-one operation roles, not source names or observed effect IDs. A
 * grant is a declared obligation; only independent VHO checks can authorize
 * an actual access. Append has no supported executable realization yet. */
typedef enum {
    DSL_CACHE_GRANTEE_ATTENTION = 1,
    DSL_CACHE_GRANTEE_APPEND = 2,
    DSL_CACHE_GRANTEE_RESULT = 3
} DSL_CACHE_GRANTEE_ROLE;

/* Borrowed declaration request. Types are carried by the actual input/result
 * symbols and may differ across snapshots; state is a local U8 native handle. */
typedef struct {
    ST_IDX state;
    ST_IDX input;
    ST_IDX result;
    UINT32 layer;
    DSL_ENTRY_ROLE role;
} DSL_CACHE_BINDING;

/* Borrowed access mode and semantic grantee; effects cannot manufacture it. */
typedef struct {
    ST_IDX state;
    DSL_STATE_EFFECT_KIND access;
    DSL_CACHE_GRANTEE_ROLE grantee;
} DSL_CACHE_GRANT;

/* Complete K/V pairs for the enclosing decode profile. Borrow arrays for one
 * call; preflight all scalar/reference errors before creating fresh WNs. */
typedef struct {
    UINT32 version;
    const DSL_CACHE_BINDING *bindings;
    UINT32 binding_count;
    const DSL_CACHE_GRANT *grants;
    UINT32 grant_count;
    SRCPOS source_position;
} DSL_CACHE_DECLARATION_REQUEST;

/* Transient copy of native directives and their structural state/type joins.
 * This is not a mapped record, observed-access census or permission proof. */
typedef struct {
    DSL_CACHE_BINDING binding;
    DSL_STATE_OBJECT_ID state_id;
    TY_IDX input_ty;
    TY_IDX result_ty;
    UINT32 grants;
} DSL_CACHE_DECLARATION;

/* Encode a known declaration pair for snapshots/lookups, never infer a grant
 * from an observed access. Unknown scalar domains produce no permission bit. */
inline UINT32 DSL_cache_grant_bit(UINT32 access, UINT32 grantee)
{
    return access >= DSL_STATE_EFFECT_READ && access <= DSL_STATE_EFFECT_MODIFY &&
           grantee >= DSL_CACHE_GRANTEE_ATTENTION && grantee <= DSL_CACHE_GRANTEE_RESULT ?
           1U << ((access - 1) * 3 + grantee - 1) : 0;
}

/* Add cache declarations to an existing selected schema-v1 decode entry.
 * Preserve the entry, symbols and all images on request refusal. Allocation
 * follows compiler policy; new declaration WNs use caller-established pools. */
extern BOOL DSL_cache_declarations_attach
    (PU_Info *pu, const DSL_CACHE_DECLARATION_REQUEST *request, FILE *diagnostic);

/* Check native directive schema, placement, complete layer/K/V roles, actual
 * local state-row ownership and typed entry-role joins. Absence is valid only
 * when not required. No executable graph, alias or capability proof occurs. */
extern BOOL DSL_cache_declarations_validate
    (PU_Info *pu, BOOL required, FILE *diagnostic);

/* Validate and copy in layer/K/V order to caller storage. NULL records with
 * zero capacity probes count. Insufficient capacity/refusal changes neither
 * output records nor count. Copies borrow no WNs and grant no access authority. */
extern BOOL DSL_cache_declarations_read
    (PU_Info *pu, DSL_CACHE_DECLARATION *records, UINT32 capacity,
     UINT32 *count, FILE *diagnostic);

#endif /* DSL_ENTRY_DECLARATIONS_INCLUDED */
