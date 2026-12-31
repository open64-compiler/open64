/* Copyright (C) 2026 Open64 Project */

/* Typed, persistent entry declarations use ordinary PRAGMA/XPRAGMA WNs and
 * native ST references. Construction/structural verification is active-PU
 * only; no model discovery, CFG proof, scope switching or mapped table is
 * introduced. Design: doc/AI-COMPILER-DSL-REGION-DRR1-A.md. */
#ifndef DSL_ENTRY_DECLARATIONS_INCLUDED
#define DSL_ENTRY_DECLARATIONS_INCLUDED

#include <stdio.h>
#include "defs.h"
#include "symtab_idx.h"
#include "srcpos.h"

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

/* Verify placement, version, owner, scalar domains and paired direct typed
 * references in one PU; ignore declarations as executable-use evidence.
 * Legacy absence is valid unless required is TRUE. A present set requires
 * the PU's resident selected scope/map. FALSE diagnoses without mutation;
 * this is not independent graph/result/capability proof or phase dispatch. */
extern BOOL DSL_entry_declarations_validate
    (PU_Info *pu, BOOL required, FILE *diagnostic);

#endif /* DSL_ENTRY_DECLARATIONS_INCLUDED */
