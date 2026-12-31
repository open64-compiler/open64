/* Copyright (C) 2026 Open64 Project */

/* Build and structurally verify native entry declaration WNs without a
 * grouping registry or a new image layout. The caller owns the active PU,
 * WN pools and semantic admission. No graph/alias/authority proof is inferred.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-A.md. */
#include "dsl_entry_declarations.h"
#include <limits.h>
#include "wn.h"
#include "wn_util.h"
#include "wn_pragmas.h"
#include "pu_info.h"
#include "symtab.h"

/* Report malformed declarations through the release-build failure path. */
static BOOL
DSL_entry_error(FILE *diagnostic, const char *message)
{
    if (diagnostic != NULL)
        fprintf(diagnostic, "DSL-ENTRY: %s\n", message);
    return FALSE;
}

/* Recognize only the appended version-one declaration vocabulary. */
static BOOL
DSL_entry_id(INT32 id)
{
    return id >= WN_PRAGMA_DSL_ENTRY_PROFILE &&
           id <= WN_PRAGMA_DSL_ENTRY_RESULT_VALUE;
}

/* Reject unknown pragma IDs and declarations outside the actual entry block.
 * Ordinary legacy pragmas/comments remain untouched. */
static BOOL
DSL_entry_scan(const WN *wn, const WN *parent, const WN *declarations,
               UINT32 *count, FILE *diagnostic)
{
    if (wn == NULL)
        return TRUE;
    OPERATOR opr = WN_operator(wn);
    if (opr == OPR_PRAGMA || opr == OPR_XPRAGMA) {
        INT32 id = WN_pragma(wn);
        if (id < 0 || id >= MAX_WN_PRAGMA)
            return DSL_entry_error(diagnostic, "unknown pragma ID");
        if (DSL_entry_id(id)) {
            ++*count;
            if (parent != declarations)
                return DSL_entry_error(diagnostic, "declaration outside entry pragma block");
        }
    }
    if (opr == OPR_BLOCK) {
        for (const WN *stmt = WN_first(wn); stmt != NULL; stmt = WN_next(stmt))
            if (!DSL_entry_scan(stmt, wn, declarations, count, diagnostic))
                return FALSE;
    } else {
        for (INT32 i = 0; i < WN_kid_count(wn); ++i)
            if (!DSL_entry_scan(WN_kid(wn, i), wn, declarations, count, diagnostic))
                return FALSE;
    }
    return TRUE;
}

/* Confirm the driver's selected scope and map actually belong to this entry;
 * never inspect another PU's locals by switching compiler context. */
static BOOL
DSL_entry_owner(PU_Info *pu, FILE *diagnostic)
{
    ST_IDX owner = PU_Info_proc_sym(pu);
    if (ST_IDX_level(owner) != GLOBAL_SYMTAB || ST_IDX_index(owner) == 0 ||
        ST_IDX_index(owner) >= ST_Table_Size(GLOBAL_SYMTAB) ||
        ST_class(St_Table[owner]) != CLASS_FUNC ||
        WN_st_idx(PU_Info_tree_ptr(pu)) != owner ||
        CURRENT_SYMTAB <= GLOBAL_SYMTAB ||
        CURRENT_SYMTAB != PU_lexical_level(PU_Info_pu(pu)) ||
        Current_pu != &PU_Info_pu(pu) ||
        Current_Map_Tab != PU_Info_maptab(pu) ||
        Scope_tab[CURRENT_SYMTAB].st == NULL ||
        ST_st_idx(Scope_tab[CURRENT_SYMTAB].st) != owner)
        return DSL_entry_error(diagnostic, "owner is not the selected resident PU");
    return TRUE;
}

/* Check a resident local symbol before dereferencing its type. This version
 * deliberately supports direct local/formal references, not global bindings. */
static BOOL
DSL_entry_symbol(ST_IDX symbol)
{
    if (ST_IDX_level(symbol) != CURRENT_SYMTAB || ST_IDX_index(symbol) == 0 ||
        ST_IDX_index(symbol) >= ST_Table_Size(CURRENT_SYMTAB) ||
        ST_class(St_Table[symbol]) != CLASS_VAR)
        return FALSE;
    TY_IDX ty = ST_type(St_Table[symbol]);
    return TY_IDX_index(ty) != 0 && TY_IDX_index(ty) < TY_Table_Size() &&
           TY_mtype(ty) > MTYPE_UNKNOWN && TY_mtype(ty) <= MTYPE_LAST &&
           TY_mtype(ty) != MTYPE_V;
}

/* Source positions belong to declarations, not borrowed expression nodes. */
static BOOL
DSL_entry_position(SRCPOS position)
{
    USRCPOS source;
    USRCPOS_srcpos(source) = position;
    return USRCPOS_filenum(source) != 0 && USRCPOS_linenum(source) != 0;
}

/* Validate the version-one profile/scalar domain without recognizing a model. */
static BOOL
DSL_entry_profile(INT32 profile, INT32 layers)
{
    return profile >= DSL_ENTRY_PROFILE_PREFILL &&
           profile <= DSL_ENTRY_PROFILE_DECODE_CALLEE && layers > 0 &&
           (profile <= DSL_ENTRY_PROFILE_DECODE || layers == 1);
}

/* Direction-specific role legality is structural, not an interface proof. */
static BOOL
DSL_entry_role(INT32 role, BOOL result)
{
    return result ? (role == DSL_ENTRY_ROLE_ACTIVATION ||
                     role == DSL_ENTRY_ROLE_KEY_CACHE ||
                     role == DSL_ENTRY_ROLE_VALUE_CACHE ||
                     role == DSL_ENTRY_ROLE_LOGITS) :
                    (role >= DSL_ENTRY_ROLE_TOKENS &&
                     role <= DSL_ENTRY_ROLE_PARAMETER);
}

/* Count reference identity across the physical tree to reject shared binding
 * kids; do not interpret declarations as executable dataflow facts. */
static UINT32
DSL_entry_occurrences(const WN *tree, const WN *reference)
{
    if (tree == NULL)
        return 0;
    UINT32 count = tree == reference ? 1 : 0;
    if (WN_operator(tree) == OPR_BLOCK) {
        for (const WN *stmt = WN_first(tree); stmt != NULL; stmt = WN_next(stmt))
            count += DSL_entry_occurrences(stmt, reference);
    } else {
        for (INT32 i = 0; i < WN_kid_count(tree); ++i)
            count += DSL_entry_occurrences(WN_kid(tree, i), reference);
    }
    return count;
}

/* Read a paired direct value reference. XPRAGMA arg1 aliases the kid pointer
 * and must never be read as an ordinal or written as a scalar. */
static BOOL
DSL_entry_reference(const WN *binding, ST_IDX symbol, const WN *entry)
{
    if (WN_operator(binding) != OPR_XPRAGMA || WN_kid_count(binding) != 1 ||
        WN_pragma_flags(binding) != 0 || WN_pragma_arg2(binding) != 0 ||
        !DSL_entry_position(WN_Get_Linenum(binding)))
        return FALSE;
    const WN *value = WN_kid0(binding);
    if (value == NULL || WN_operator(value) != OPR_LDID ||
        WN_kid_count(value) != 0 || WN_offset(value) != 0 || WN_field_id(value) != 0 ||
        !DSL_entry_symbol(WN_st_idx(value)))
        return FALSE;
    TY_IDX ty = ST_type(St_Table[symbol]);
    return WN_ty(value) == ty && ST_type(St_Table[WN_st_idx(value)]) == ty &&
           WN_desc(value) == TY_mtype(ty) &&
           WN_rtype(value) == Mtype_comparison(TY_mtype(ty)) &&
           DSL_entry_occurrences(entry, value) == 1;
}

/* Verify a direction's unique dense ordinals, unique interface symbols and
 * one-to-one role/reference pairing, independent of declaration list order. */
static BOOL
DSL_entry_direction(const WN *entry, const WN *block, BOOL result,
                    FILE *diagnostic)
{
    INT32 role_id = result ? WN_PRAGMA_DSL_ENTRY_RESULT : WN_PRAGMA_DSL_ENTRY_INPUT;
    INT32 value_id = result ? WN_PRAGMA_DSL_ENTRY_RESULT_VALUE : WN_PRAGMA_DSL_ENTRY_INPUT_VALUE;
    UINT32 roles = 0, references = 0;
    for (const WN *wn = WN_first(block); wn != NULL; wn = WN_next(wn)) {
        if (WN_operator(wn) != OPR_PRAGMA && WN_operator(wn) != OPR_XPRAGMA)
            continue;
        if (WN_pragma(wn) == role_id)
            ++roles;
        if (WN_pragma(wn) == value_id)
            ++references;
    }
    if (roles != references)
        return DSL_entry_error(diagnostic, "unpaired interface declaration");
    for (const WN *wn = WN_first(block); wn != NULL; wn = WN_next(wn)) {
        OPERATOR opr = WN_operator(wn);
        if ((opr != OPR_PRAGMA && opr != OPR_XPRAGMA) ||
            (WN_pragma(wn) != role_id && WN_pragma(wn) != value_id))
            continue;
        ST_IDX symbol = WN_st_idx(wn);
        if (!DSL_entry_symbol(symbol))
            return DSL_entry_error(diagnostic, "invalid or foreign interface symbol");
        const WN *role = NULL, *reference = NULL;
        UINT32 role_count = 0, reference_count = 0;
        for (const WN *other = WN_first(block); other != NULL; other = WN_next(other)) {
            if ((WN_operator(other) != OPR_PRAGMA && WN_operator(other) != OPR_XPRAGMA) ||
                WN_st_idx(other) != symbol)
                continue;
            if (WN_pragma(other) == role_id) { role = other; ++role_count; }
            if (WN_pragma(other) == value_id) { reference = other; ++reference_count; }
        }
        if (role_count != 1 || reference_count != 1)
            return DSL_entry_error(diagnostic, "duplicate or missing symbol binding");
        if (WN_operator(role) != OPR_PRAGMA || WN_kid_count(role) != 0 ||
            WN_pragma_flags(role) != 0 || !DSL_entry_position(WN_Get_Linenum(role)) ||
            WN_pragma_arg1(role) < 0 || (UINT32)WN_pragma_arg1(role) >= roles ||
            !DSL_entry_role(WN_pragma_arg2(role), result) ||
            !DSL_entry_reference(reference, symbol, entry))
            return DSL_entry_error(diagnostic, "invalid ordinal, role or typed reference");
        for (const WN *other = WN_next(role); other != NULL; other = WN_next(other))
            if (WN_operator(other) == OPR_PRAGMA && WN_pragma(other) == role_id &&
                WN_pragma_arg1(other) == WN_pragma_arg1(role))
                return DSL_entry_error(diagnostic, "duplicate interface ordinal");
    }
    return TRUE;
}

/* Structurally validate this PU only; full admission remains DRR1-B/C/D. */
BOOL
DSL_entry_declarations_validate(PU_Info *pu, BOOL required, FILE *diagnostic)
{
    if (pu == NULL || PU_Info_state(pu, WT_TREE) != Subsect_InMem ||
        PU_Info_tree_ptr(pu) == NULL ||
        WN_operator(PU_Info_tree_ptr(pu)) != OPR_FUNC_ENTRY ||
        WN_kid_count(PU_Info_tree_ptr(pu)) < 3)
        return DSL_entry_error(diagnostic, "missing resident function entry");
    WN *entry = PU_Info_tree_ptr(pu);
    WN *block = WN_func_pragmas(entry);
    if (block == NULL || WN_operator(block) != OPR_BLOCK)
        return DSL_entry_error(diagnostic, "entry pragma block is missing");
    UINT32 count = 0;
    if (!DSL_entry_scan(entry, NULL, block, &count, diagnostic))
        return FALSE;
    if (count == 0)
        return !required || DSL_entry_error(diagnostic, "required declaration is missing");
    if (!DSL_entry_owner(pu, diagnostic))
        return FALSE;
    const WN *profile = NULL, *layers = NULL;
    for (const WN *wn = WN_first(block); wn != NULL; wn = WN_next(wn)) {
        if (WN_operator(wn) != OPR_PRAGMA && WN_operator(wn) != OPR_XPRAGMA)
            continue;
        INT32 id = WN_pragma(wn);
        if (!DSL_entry_id(id))
            continue;
        if (id == WN_PRAGMA_DSL_ENTRY_PROFILE || id == WN_PRAGMA_DSL_ENTRY_LAYERS) {
            if (WN_operator(wn) != OPR_PRAGMA || WN_kid_count(wn) != 0 ||
                WN_pragma_flags(wn) != 0 || WN_st_idx(wn) != PU_Info_proc_sym(pu) ||
                !DSL_entry_position(WN_Get_Linenum(wn)))
                return DSL_entry_error(diagnostic, "malformed profile owner declaration");
            if (id == WN_PRAGMA_DSL_ENTRY_PROFILE) {
                if (profile != NULL)
                    return DSL_entry_error(diagnostic, "duplicate profile");
                profile = wn;
            } else {
                if (layers != NULL)
                    return DSL_entry_error(diagnostic, "duplicate layer parameter");
                layers = wn;
            }
        }
    }
    if (profile == NULL || layers == NULL ||
        WN_pragma_arg1(profile) != DSL_ENTRY_DECLARATION_VERSION ||
        WN_pragma_arg2(layers) != 0 ||
        !DSL_entry_profile(WN_pragma_arg2(profile), WN_pragma_arg1(layers)))
        return DSL_entry_error(diagnostic, "missing or unsupported schema/profile/parameter");
    return DSL_entry_direction(entry, block, FALSE, diagnostic) &&
           DSL_entry_direction(entry, block, TRUE, diagnostic);
}

/* Preflight borrowed construction arrays without allocating or changing IR. */
static BOOL
DSL_entry_request_bindings(const DSL_ENTRY_BINDING *bindings, UINT32 count,
                           BOOL result)
{
    if (count > (UINT32)INT_MAX || (count != 0 && bindings == NULL))
        return FALSE;
    for (UINT32 i = 0; i < count; ++i) {
        const DSL_ENTRY_BINDING &binding = bindings[i];
        if (binding.ordinal != i || !DSL_entry_role(binding.role, result) ||
            !DSL_entry_symbol(binding.symbol) || !DSL_entry_symbol(binding.value) ||
            ST_type(St_Table[binding.symbol]) != ST_type(St_Table[binding.value]))
            return FALSE;
        for (UINT32 j = 0; j < i; ++j)
            if (bindings[j].symbol == binding.symbol)
                return FALSE;
    }
    return TRUE;
}

/* Construct a fresh non-executable declaration pair in caller-owned WN pools. */
static void
DSL_entry_append_binding(WN *block, const DSL_ENTRY_BINDING &binding,
                         BOOL result, SRCPOS position)
{
    WN *role = WN_CreatePragma(result ? WN_PRAGMA_DSL_ENTRY_RESULT :
                              WN_PRAGMA_DSL_ENTRY_INPUT,
                              binding.symbol, binding.ordinal, binding.role);
    WN *reference = WN_CreateXpragma(result ? WN_PRAGMA_DSL_ENTRY_RESULT_VALUE :
                                    WN_PRAGMA_DSL_ENTRY_INPUT_VALUE, binding.symbol, 1);
    TY_IDX ty = ST_type(St_Table[binding.value]);
    WN_kid0(reference) = WN_CreateLdid(OPR_LDID, Mtype_comparison(TY_mtype(ty)),
                                      TY_mtype(ty), 0, binding.value, ty);
    WN_Set_Linenum(role, position);
    WN_Set_Linenum(reference, position);
    WN_INSERT_BlockLast(block, role);
    WN_INSERT_BlockLast(block, reference);
}

/* Preflight the complete request, prepare an off-tree block, then splice once.
 * No failure caused by caller input occurs after the first WN allocation. */
BOOL
DSL_entry_declarations_attach(PU_Info *pu,
    const DSL_ENTRY_DECLARATION_REQUEST *request, FILE *diagnostic)
{
    if (!DSL_entry_declarations_validate(pu, FALSE, diagnostic) ||
        !DSL_entry_owner(pu, diagnostic))
        return FALSE;
    WN *entry = PU_Info_tree_ptr(pu);
    WN *block = WN_func_pragmas(entry);
    UINT32 existing = 0;
    if (!DSL_entry_scan(entry, NULL, block, &existing, diagnostic) || existing != 0)
        return DSL_entry_error(diagnostic, "declarations already attached");
    if (request == NULL || request->owner != PU_Info_proc_sym(pu) ||
        request->version != DSL_ENTRY_DECLARATION_VERSION ||
        !DSL_entry_profile(request->profile, request->layer_count) ||
        !DSL_entry_position(request->source_position) ||
        !DSL_entry_request_bindings(request->inputs, request->input_count, FALSE) ||
        !DSL_entry_request_bindings(request->results, request->result_count, TRUE))
        return DSL_entry_error(diagnostic, "invalid construction owner/schema/bindings");

    WN *prepared = WN_CreateBlock();
    WN *profile = WN_CreatePragma(WN_PRAGMA_DSL_ENTRY_PROFILE, request->owner,
                                 request->version, request->profile);
    WN *layers = WN_CreatePragma(WN_PRAGMA_DSL_ENTRY_LAYERS, request->owner,
                                request->layer_count, 0);
    WN_Set_Linenum(profile, request->source_position);
    WN_Set_Linenum(layers, request->source_position);
    WN_INSERT_BlockLast(prepared, profile);
    WN_INSERT_BlockLast(prepared, layers);
    for (UINT32 i = 0; i < request->input_count; ++i)
        DSL_entry_append_binding(prepared, request->inputs[i], FALSE, request->source_position);
    for (UINT32 i = 0; i < request->result_count; ++i)
        DSL_entry_append_binding(prepared, request->results[i], TRUE, request->source_position);
    WN_INSERT_BlockLast(block, prepared);
    const BOOL valid = DSL_entry_declarations_validate(pu, TRUE, diagnostic);
    Is_True(valid, ("DSL entry: constructed declarations violate structural invariant"));
    return valid;
}
