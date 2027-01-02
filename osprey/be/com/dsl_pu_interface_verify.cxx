/*
 * Backend-free structural interface predicates and physical caller/callee ABI
 * verification for driver-selected PU context. These checks do not switch PUs,
 * mutate WHIRL/images or acquire external tensor state. Mapped row contracts,
 * diagnostic spelling and legacy empty-interface behavior are unchanged.
 * Design: doc/WHIRL-DSL-INFRASTRUCTURE.md, persistent IR / service separation.
 */

#include <algorithm>
#include <stdlib.h>
#include <string.h>
#include <string>
#include <vector>

#include "dsl_pu_interface_verify.h"
#include "dsl_pu_interface_verify_internal.h"
#include "dsl_program_interface_internal.h"
#include "dsl_program_interface.h"
#include "../../common/ir_image/dsl_image_service.h"
#include "dsl_runtime_interface_internal.h"
#include "dsl_runtime_interface.h"
#include "dsl_ir_transaction_internal.h"
#include "dsl_region.h"
#include "dsl_shape.h"
#include "dsl_shape_fact_internal.h"
#include "dsl_ir_rewrite_queries_internal.h"
#include "pu_info.h"
#include "strtab.h"
#include "symtab.h"
#include "wn.h"
#include "wn_util.h"

/* Decode the canonical qualifier of a symbolic fact. All dimensions of
 * a value may use the local owner and at most one foreign owner. */
static BOOL
DSL_shape_foreign_owner (const DSL_SHAPE_FACT &fact, ST_IDX owner,
                         ST_IDX *foreign_owner)
{
    *foreign_owner = ST_IDX_ZERO;
    for (INT32 i = 0; i < fact.rank; ++i) {
        if (fact.dimension_kind[i] != DSL_SHAPE_DIMENSION_SYMBOL &&
            fact.dimension_kind[i] != DSL_SHAPE_DIMENSION_EXPRESSION)
            continue;
        const char *qualifier = strstr(fact.dimension_text[i], "@pu");
        if (qualifier == NULL)
            return FALSE;
        char *end = NULL;
        ST_IDX symbol_owner = (ST_IDX)strtoul(qualifier + 3, &end, 16);
        if (end != qualifier + 11 || !DSL_IR_Image_PU_ST_Valid(symbol_owner))
            return FALSE;
        if (symbol_owner == owner)
            continue;
        if (*foreign_owner != ST_IDX_ZERO && *foreign_owner != symbol_owner)
            return FALSE;
        *foreign_owner = symbol_owner;
    }
    return TRUE;
}

/* Join the active physical formal to its unique reviewed actual. The other
 * PU contributes persisted IDs and types only. Re-read them for every proof. */
static BOOL
DSL_shape_formal_mapping_valid (PU_Info *pu, const DSL_IR_VALUE_RECORD &value,
                                TY_IDX ty, ST_IDX source)
{
    const ST_IDX owner = PU_Info_proc_sym(pu);
    WN *entry = PU_Info_tree_ptr(pu);
    for (INT32 ordinal = 0; ordinal < WN_num_formals(entry); ++ordinal) {
        WN *formal_wn = WN_formal(entry, ordinal);
        if (formal_wn == NULL || WN_operator(formal_wn) != OPR_IDNAME ||
            WN_st_idx(formal_wn) != value.st)
            continue;
        DSL_PU_FORMAL_RECORD formal;
        DSL_CALL_ARGUMENT_RECORD argument;
        DSL_CALLSITE_METADATA_RECORD callsite;
        DSL_IR_VALUE_RECORD actual;
        DSL_RETIRED_FORMAL_RECORD retired_formal;
        DSL_RETIRED_CALL_ARGUMENT_RECORD retired_argument;
        DSL_PU_SOURCE_IDENTITY_RECORD source_identity;
        DSL_PU_SOURCE_IDENTITY_RECORD destination_identity;
        return DSL_PU_Interface_Image_Find_Formal(owner, ordinal, &formal) &&
               formal.formal_value_id == value.id &&
               formal.formal_st == value.st && formal.formal_ty == ty &&
               !DSL_Program_Interface_Image_Find_Retired_Formal
                   (formal.id, &retired_formal) &&
               DSL_Call_ABI_Image_Callee_Formal_Count(owner, ordinal) == 1 &&
               DSL_Call_ABI_Image_Get_Callee_Formal_Argument
                   (owner, ordinal, 0, &argument) &&
               !DSL_Program_Interface_Image_Find_Retired_Call
                   (argument.id, &retired_argument) &&
               argument.flags == 0 && argument.semantic_role != STR_IDX_ZERO &&
               argument.semantic_role < STR_Table_Size() &&
               strcmp(Index_To_Str(argument.semantic_role), "shape_mapping") == 0 &&
               DSL_Call_Image_Get_Callsite(argument.callsite_id, &callsite) &&
               callsite.owner_pu_st == source && callsite.callee_pu_st == owner &&
               DSL_Call_Image_Find_PU_Identity(source, &source_identity) &&
               DSL_Call_Image_Find_PU_Identity(owner, &destination_identity) &&
               DSL_IR_Image_Get_Value(argument.argument_value_id, &actual) &&
               actual.flags == 0 && actual.ty == ty &&
               actual.name < STR_Table_Size() &&
               DSL_IR_Image_Value_Belongs_To_PU(actual, source);
    }
    return FALSE;
}

/* Follow a foreign qualifier through PU-local producer operands to a
 * reviewed formal. The path detects malformed cyclic value graphs. */
static BOOL
DSL_shape_value_has_source (PU_Info *pu, const DSL_IR_VALUE_RECORD &value,
                            TY_IDX ty, ST_IDX source,
                            std::vector<DSL_IR_VALUE_ID> *path)
{
    if (value.name >= STR_Table_Size() ||
        !DSL_IR_Image_Value_Belongs_To_PU(value, PU_Info_proc_sym(pu)) ||
        std::find(path->begin(), path->end(), value.id) != path->end())
        return FALSE;
    if (value.producer_node_id == DSL_IR_NODE_INVALID_ID)
        return DSL_shape_formal_mapping_valid(pu, value, ty, source);

    DSL_IR_NODE_RECORD node;
    DSL_IR_OPCODE_DESCRIPTOR_RECORD opcode;
    if (!DSL_IR_Image_Get_Node(value.producer_node_id, &node) ||
        node.result_value_id != value.id ||
        (node.flags & DSL_IR_NODE_FLAG_RETIRED) != 0 ||
        !DSL_IR_Image_Get_Opcode_Descriptor(node.opcode_descriptor_id, &opcode))
        return FALSE;
    std::vector<TY_IDX> operand_types;
    std::vector<DSL_SHAPE_FACT> operand_facts;
    path->push_back(value.id);
    BOOL proved = FALSE;
    for (UINT32 i = 0; i < node.operand_count; ++i) {
        DSL_IR_VALUE_REFERENCE_RECORD reference;
        DSL_IR_VALUE_RECORD operand;
        DSL_SHAPE_FACT fact;
        ST_IDX operand_source;
        if (!DSL_IR_Image_Get_Value_Reference
                 (node.first_operand_reference_id + i, &reference) ||
            reference.owner_node_id != node.id || reference.ordinal != i ||
            !DSL_IR_Image_Get_Value(reference.value_id, &operand) ||
            !DSL_Shape_Fact_From_Type(operand.ty, &fact) ||
            !DSL_shape_foreign_owner(fact, PU_Info_proc_sym(pu), &operand_source)) {
            proved = FALSE;
            break;
        }
        operand_types.push_back(operand.ty);
        operand_facts.push_back(fact);
        if (operand_source == ST_IDX_ZERO)
            continue;
        if (operand_source != source ||
            !DSL_shape_value_has_source(pu, operand, operand.ty, source, path)) {
            proved = FALSE;
            break;
        }
        proved = TRUE;
    }
    path->pop_back();
    if (!proved)
        return FALSE;
    /* Provenance alone does not establish that this operator derives the
     * claimed shape. Reuse its current inference rule before admitting it. */
    DSL_SHAPE_INFERENCE_INPUT input;
    input.dsl_operator = (DSL_OPERATOR)opcode.logical_operator;
    input.version = opcode.version;
    input.node = &node;
    input.operand_types = &operand_types[0];
    input.operand_facts = &operand_facts[0];
    input.operand_count = operand_types.size();
    input.result_ty = value.ty;
    DSL_SHAPE_FACT expected;
    DSL_SHAPE_FACT inferred;
    return DSL_Shape_Fact_From_Type(ty, &expected) &&
           DSL_Shape_Infer_Operator(&input, &inferred) ==
               DSL_SHAPE_INFERENCE_COMPLETE &&
           DSL_Shape_Facts_Equal(expected, inferred);
}

/* Keep syntax parsing separate from proof use. Verify the qualified owner
 * using current shared rows and the active PU's local formal when needed. */
BOOL
DSL_validate_shape_value_provenance (PU_Info *pu, DSL_IR_VALUE_ID value_id,
                                     TY_IDX proposed_ty)
{
    DSL_SHAPE_FACT fact;
    if (pu == NULL || PU_Info_tree_ptr(pu) == NULL ||
        !DSL_Shape_Fact_From_Type(proposed_ty, &fact))
        return FALSE;
    ST_IDX source;
    if (!DSL_shape_foreign_owner(fact, PU_Info_proc_sym(pu), &source))
        return FALSE;
    if (source == ST_IDX_ZERO)
        return TRUE;
    DSL_IR_VALUE_RECORD value;
    std::vector<DSL_IR_VALUE_ID> path;
    return Current_PU_Info == pu &&
           DSL_IR_Image_Current_PU_Is(PU_Info_proc_sym(pu)) &&
           WN_operator(PU_Info_tree_ptr(pu)) == OPR_FUNC_ENTRY &&
           DSL_IR_Image_Get_Value(value_id, &value) &&
           DSL_shape_value_has_source(pu, value, proposed_ty, source, &path);
}

/* Collect structural result stores/returns from one borrowed active tree.
 * Source tensor stores preserve exact RHS TY identity. A projected pointer
 * channel can consume a machine-typed preg or direct handle expression; its
 * zero-offset store descriptor/RHS width must match that pointer ABI. This is
 * not dominance or expression-provenance proof; owning phases retain those. */
static void
DSL_scan_native_result (WN *wn, ST_IDX st, TY_IDX ty,
                        BOOL *stored, BOOL *returned)
{
    if (wn == NULL || (*stored && *returned))
        return;
    const OPERATOR opr = WN_operator(wn);
    if (opr == OPR_RETURN || opr == OPR_RETURN_VAL)
        *returned = TRUE;
    if (opr == OPR_STID && WN_st_idx(wn) == st && WN_ty(wn) == ty &&
        WN_kid0(wn) != NULL) {
        if (TY_kind(ty) == KIND_POINTER) {
            if (WN_offset(wn) == 0 && WN_desc(wn) == TY_mtype(ty) &&
                WN_rtype(WN_kid0(wn)) == TY_mtype(ty))
                *stored = TRUE;
        } else if (WN_ty(WN_kid0(wn)) == ty) {
            *stored = TRUE;
        }
    }
    if (opr == OPR_BLOCK) {
        for (WN *stmt = WN_first(wn); stmt != NULL; stmt = WN_next(stmt))
            DSL_scan_native_result(stmt, st, ty, stored, returned);
    } else {
        for (INT32 i = 0; i < WN_kid_count(wn); ++i)
            DSL_scan_native_result(WN_kid(wn, i), st, ty, stored, returned);
    }
}

/* Validate the hidden-result suffix against its current physical channel.
 * Generic projected PUs must first satisfy the existing runtime ABI verifier;
 * preserved source identities do not require obsolete tensor stores. Complete
 * program-interface transactions retain their existing stronger verifier path.
 * Borrow only resident active-PU state; malformed/partial rows refuse without
 * mutation or using foreign projection/commit state as authority. */
static BOOL
DSL_verify_native_result_formals (PU_Info *pu, WN *entry, FILE *diagnostic)
{
    const ST_IDX owner = PU_Info_proc_sym(pu);
    if (DSL_Program_Interface_Image_Has_Records() &&
        DSL_Program_Interface_PU_Is_Committed(owner))
        return DSL_Program_Interface_Validate_PU(pu, diagnostic);
    BOOL projected = FALSE;
    for (UINT32 id = 1; id <= DSL_Runtime_Interface_Image_Value_Count(); ++id) {
        DSL_RUNTIME_VALUE_PROJECTION_RECORD row;
        if (!DSL_Runtime_Interface_Image_Get_Value(id, &row))
            return FALSE;
        if (row.owner_pu_st == owner)
            projected = TRUE;
    }
    if (projected && !DSL_Runtime_Interface_Validate_PU(pu, diagnostic))
        return FALSE;
    BOOL saw_result = FALSE;
    for (INT32 i = 0; i < WN_num_formals(entry); ++i) {
        DSL_PU_FORMAL_RECORD formal;
        if (!DSL_PU_Interface_Image_Find_Formal(owner, i, &formal))
            continue;
        DSL_RETIRED_FORMAL_RECORD retired;
        if (DSL_Program_Interface_Image_Find_Retired_Formal(formal.id, &retired))
            continue;
        BOOL result = ST_sclass(St_Table[formal.formal_st]) == SCLASS_FORMAL_REF;
        BOOL stored = FALSE;
        BOOL returned = FALSE;
        if (result) {
            ST_IDX physical_st = formal.formal_st;
            TY_IDX physical_ty = formal.formal_ty;
            if (projected) {
                DSL_RUNTIME_VALUE_PROJECTION_RECORD projection;
                if (!DSL_Runtime_Interface_Image_Find_Value
                        (owner, formal.formal_value_id, &projection) ||
                    projection.binding_kind != DSL_RUNTIME_BINDING_RESULT_FORMAL)
                    return FALSE;
                physical_st = projection.handle_st;
                physical_ty = projection.handle_ty;
            }
            DSL_scan_native_result(entry, physical_st, physical_ty,
                                   &stored, &returned);
        }
        if ((saw_result && !result) || (result && (!stored || !returned))) {
            if (diagnostic != NULL)
                fprintf(diagnostic, "DSL native result formal %u is invalid\n",
                        formal.id);
            return FALSE;
        }
        saw_result = saw_result || result;
    }
    return TRUE;
}

/* Establish local ST residency before inspecting represented boundaries.
 * Shape admission and rollback share source and projected-result verification;
 * the latter uses current physical slots, not process-local eligibility alone.
 * No tree, image, pool ownership or active-PU context is changed. */
BOOL
DSL_validate_active_pu_boundaries (PU_Info *pu, WN *tree, FILE *diagnostic)
{
    if (pu == NULL || tree == NULL || Current_PU_Info != pu ||
        PU_Info_tree_ptr(pu) != tree ||
        !DSL_IR_Image_Current_PU_Is(PU_Info_proc_sym(pu)) ||
        WN_operator(tree) != OPR_FUNC_ENTRY ||
        WN_st_idx(tree) != PU_Info_proc_sym(pu) ||
        CURRENT_SYMTAB <= GLOBAL_SYMTAB ||
        Scope_tab[CURRENT_SYMTAB].st == NULL ||
        ST_st_idx(Scope_tab[CURRENT_SYMTAB].st) != PU_Info_proc_sym(pu)) {
        if (diagnostic != NULL)
            fprintf(diagnostic, "DSL active PU boundary has invalid context\n");
        return FALSE;
    }
    return DSL_Call_ABI_Image_Validate_PU(pu, diagnostic) &&
           DSL_PU_Interface_Image_Validate_PU(pu, diagnostic) &&
           DSL_verify_native_result_formals(pu, tree, diagnostic) &&
           DSL_region_verify_active_pu(pu, diagnostic);
}

/*
 * Validate one persisted runtime value projection independently of an active
 * local symtab. Require safe shared core/type/string and global owner state;
 * check source ST/TY/owner metadata and local-level nonzero ST indices plus a
 * pointer handle TY. No local residency, binding role/flags or physical-handle
 * proof; those remain outer-validator/caller checks. Read-only, NULL rejects.
 */
BOOL
DSL_Runtime_Interface_Value_Record_Contract_Valid
        (const DSL_RUNTIME_VALUE_PROJECTION_RECORD *record)
{
    DSL_IR_VALUE_RECORD source;
    return record != NULL &&
           DSL_IR_Image_PU_ST_Valid(record->owner_pu_st) &&
           record->source_value_id != DSL_IR_VALUE_INVALID_ID &&
           DSL_IR_Image_Get_Value(record->source_value_id, &source) &&
           source.st == record->source_st && source.ty == record->source_ty &&
           DSL_Runtime_Interface_Value_Owner_Valid
               (record->owner_pu_st, source) &&
           TY_is_tensor_extension(record->source_ty) &&
           ST_IDX_level(record->source_st) > GLOBAL_SYMTAB &&
           ST_IDX_index(record->source_st) != 0 &&
           ST_IDX_level(record->handle_st) > GLOBAL_SYMTAB &&
           ST_IDX_index(record->handle_st) != 0 &&
           TY_IDX_index(record->handle_ty) != 0 &&
           TY_IDX_index(record->handle_ty) < TY_Table_Size() &&
           TY_kind(record->handle_ty) == KIND_POINTER;
}

/* Check a nonzero packed TY and its table-index bound, not kind or sealing. */
BOOL
DSL_Program_Interface_TY_Contract_Valid (TY_IDX ty)
{
    return ty != TY_IDX_ZERO && TY_IDX_index(ty) < TY_Table_Size();
}

/* Require an existing pointer TY without independently proving its pointee. */
BOOL
DSL_Program_Interface_Pointer_TY_Contract_Valid (TY_IDX ty)
{
    return DSL_Program_Interface_TY_Contract_Valid(ty) &&
           TY_kind(ty) == KIND_POINTER;
}

/* Require an existing tensor-extension TY without proving descriptor sealing. */
BOOL
DSL_Program_Interface_Tensor_TY_Contract_Valid (TY_IDX ty)
{
    return DSL_Program_Interface_TY_Contract_Valid(ty) &&
           TY_is_tensor_extension(ty);
}

/* Check nonzero TCON index bounds only; no tensor kind, storage or payload proof.
 * Shared storage is caller-initialized and no TCON/table is changed. */
BOOL
DSL_Program_Interface_TCON_Contract_Valid (TCON_IDX tcon)
{
    return tcon != TCON_IDX_ZERO && tcon < TCON_Table_Size();
}

/* Emit the stable per-PU call-ABI diagnostic shape and return FALSE. */
static BOOL
DSL_Call_ABI_PU_Report (FILE *diagnostic, const char *message, UINT32 id)
{
    if (diagnostic != NULL)
        fprintf(diagnostic, "DSL call ABI PU error: %s id=%u\n", message, id);
    return FALSE;
}

/*
 * Prove that a call-ABI value row names the exact active-PU ST and TY. This
 * owner-sensitive check prevents colliding local ST_IDX values from matching.
 */
static BOOL
DSL_Call_ABI_Value_Matches_ST
        (const DSL_IR_VALUE_RECORD &value, ST_IDX owner_pu_st, ST_IDX st)
{
    if (ST_IDX_level(st) != CURRENT_SYMTAB || ST_IDX_index(st) == 0 ||
        ST_IDX_index(st) >= ST_Table_Size(CURRENT_SYMTAB) ||
        value.st != st || value.ty != ST_type(St_Table[st]) ||
        value.metadata == STR_IDX_ZERO)
        return FALSE;
    std::string owner = "owner_pu=";
    owner += ST_name(St_Table[owner_pu_st]);
    return owner == Index_To_Str(value.metadata);
}

/*
 * Validate persisted call argument roles against one active caller/callee
 * physical ABI. It checks ordinals, directions, pointer contracts, and formal
 * identity without mutating the tree or mapped tables. Caller has validated
 * shared row/string/TY identities and established resident active locals and
 * canonical formal rows for represented callee arguments. This is not complete
 * runtime ABI, full type/row or handle-initialization validation. Retired rows
 * are skipped; first mismatch returns FALSE with optional diagnostics.
 */
BOOL
DSL_Call_ABI_Image_Validate_PU (PU_Info *pu, FILE *diagnostic)
{
    if (pu == NULL || PU_Info_tree_ptr(pu) == NULL ||
        ST_IDX_index(PU_Info_proc_sym(pu)) == 0 || Current_pu == NULL ||
        Current_pu != &Pu_Table[ST_pu(St_Table[PU_Info_proc_sym(pu)])])
        return DSL_Call_ABI_PU_Report(diagnostic, "missing program unit", 0);
    ST_IDX owner_pu_st = PU_Info_proc_sym(pu);
    WN *entry = PU_Info_tree_ptr(pu);

    for (UINT32 i = 1; i <= DSL_Call_ABI_Image_Argument_Count(); ++i) {
        DSL_CALL_ARGUMENT_RECORD argument;
        DSL_CALLSITE_METADATA_RECORD callsite;
        if (!DSL_Call_ABI_Image_Get_Argument(i, &argument) ||
            !DSL_Call_Image_Get_Callsite(argument.callsite_id, &callsite))
            return DSL_Call_ABI_PU_Report
                       (diagnostic, "missing relationship", i);

        DSL_RETIRED_CALL_ARGUMENT_RECORD retired_argument;
        BOOL retired = DSL_Program_Interface_Image_Find_Retired_Call
                           (argument.id, &retired_argument);
        if (retired)
            continue;

        /* Inspect only this active caller's actuals; callee identities remain
         * shared metadata, never permission to activate the opposite PU. */
        if (callsite.owner_pu_st == owner_pu_st) {
            const WN *call = DSL_Call_Image_Get_Call_WN(callsite.id);
            UINT32 effective_ordinal = argument.actual_ordinal;
            for (UINT32 retired_id = 1;
                 retired_id <=
                     DSL_Program_Interface_Image_Retired_Call_Count();
                 ++retired_id) {
                DSL_RETIRED_CALL_ARGUMENT_RECORD retired_call;
                if (DSL_Program_Interface_Image_Get_Retired_Call
                        (retired_id, &retired_call) &&
                    retired_call.callsite_id == callsite.id &&
                    retired_call.old_actual_ordinal <
                        argument.actual_ordinal)
                    --effective_ordinal;
            }
            if (call == NULL || effective_ordinal >= WN_kid_count(call))
                return DSL_Call_ABI_PU_Report
                           (diagnostic, "actual ordinal out of range",
                            argument.id);
            DSL_RUNTIME_CALL_PROJECTION_RECORD runtime_call;
            if (DSL_Runtime_Interface_Image_Find_Call
                    (callsite.id, argument.actual_ordinal, &runtime_call)) {
                DSL_RUNTIME_VALUE_PROJECTION_RECORD runtime_value = {};
                const WN *parm = WN_kid(call, effective_ordinal);
                const WN *actual = parm == NULL ||
                                   WN_operator(parm) != OPR_PARM ?
                                   NULL : WN_kid0(parm);
                if (runtime_call.direction != DSL_RUNTIME_CALL_INPUT ||
                    !DSL_Runtime_Interface_Image_Get_Value
                        (runtime_call.value_projection_id, &runtime_value) ||
                    actual == NULL || WN_operator(actual) != OPR_LDID ||
                    WN_st_idx(actual) != runtime_value.handle_st ||
                    WN_ty(parm) != runtime_value.handle_ty ||
                    !WN_Parm_By_Value(parm)) {
                    if (diagnostic != NULL && actual != NULL) {
                        fprintf(diagnostic,
                            "DSL call ABI: callsite=%u actual=%u expected_handle=%u "
                            "expected_ty=%u actual_op=%u actual_st=%u parm_ty=%u\n",
                            callsite.id, argument.actual_ordinal, runtime_value.handle_st,
                            runtime_value.handle_ty, (UINT32)WN_operator(actual),
                            OPERATOR_has_sym(WN_operator(actual)) ? WN_st_idx(actual) : 0,
                            WN_ty(parm));
                    }
                    return DSL_Call_ABI_PU_Report
                               (diagnostic, "runtime argument mismatch",
                                argument.id);
                }
                continue;
            }
            const WN *parm = WN_kid(call, effective_ordinal);
            const WN *address = parm == NULL || WN_operator(parm) != OPR_PARM ?
                                NULL : WN_kid0(parm);
            DSL_IR_VALUE_RECORD value;
            if (WN_st_idx(call) != callsite.callee_pu_st ||
                address == NULL ||
                (WN_operator(address) != OPR_LDA &&
                 WN_operator(address) != OPR_LDID) ||
                !DSL_IR_Image_Get_Value(argument.argument_value_id, &value) ||
                !DSL_Call_ABI_Value_Matches_ST
                    (value, owner_pu_st, WN_st_idx(address)))
                return DSL_Call_ABI_PU_Report
                           (diagnostic, "argument value mismatch", argument.id);
            BOOL tensor_reference = WN_operator(address) == OPR_LDA &&
                WN_Parm_By_Reference(parm) &&
                WN_ty(parm) == WN_ty(address) &&
                TY_kind(WN_ty(parm)) == KIND_POINTER &&
                TY_pointed(WN_ty(parm)) == value.ty;
            TYPE_ID scalar_mtype = TY_mtype(value.ty);
            BOOL scalar_value = WN_operator(address) == OPR_LDID &&
                WN_Parm_By_Value(parm) &&
                TY_kind(value.ty) == KIND_SCALAR &&
                (scalar_mtype == MTYPE_I4 ||
                 scalar_mtype == MTYPE_U4 ||
                 scalar_mtype == MTYPE_I8 ||
                 scalar_mtype == MTYPE_U8 ||
                 scalar_mtype == MTYPE_F4 ||
                 scalar_mtype == MTYPE_F8) &&
                WN_ty(address) == value.ty && WN_ty(parm) == value.ty;
            if ((!tensor_reference && !scalar_value) ||
                !WN_Parm_Read_Only(parm) || WN_Parm_Out(parm) ||
                !WN_Parm_Passed_Not_Saved(parm))
                return DSL_Call_ABI_PU_Report
                           (diagnostic, "argument value mismatch", argument.id);
        }

        /* The active callee side uses stored source ordinals minus retirements,
         * substituting only its already-established runtime projection. */
        if (callsite.callee_pu_st == owner_pu_st) {
            UINT32 effective_ordinal = argument.callee_formal_ordinal;
            for (UINT32 retired_id = 1;
                 retired_id <=
                     DSL_Program_Interface_Image_Retired_Formal_Count();
                 ++retired_id) {
                DSL_RETIRED_FORMAL_RECORD retired_formal;
                if (DSL_Program_Interface_Image_Get_Retired_Formal
                        (retired_id, &retired_formal) &&
                    retired_formal.owner_pu_st == owner_pu_st &&
                    retired_formal.old_formal_ordinal <
                        argument.callee_formal_ordinal)
                    --effective_ordinal;
            }
            if (entry == NULL || WN_operator(entry) != OPR_FUNC_ENTRY ||
                effective_ordinal >= WN_num_formals(entry))
                return DSL_Call_ABI_PU_Report
                           (diagnostic, "formal ordinal out of range",
                            argument.id);
            ST_IDX formal_st =
                WN_st_idx(WN_formal(entry, effective_ordinal));
            DSL_IR_VALUE_RECORD value;
            DSL_PU_FORMAL_RECORD formal;
            DSL_RUNTIME_VALUE_PROJECTION_RECORD runtime_formal;
            BOOL projected = FALSE;
            if (!DSL_IR_Image_Get_Value(argument.argument_value_id, &value) ||
                (DSL_PU_Interface_Image_Has_Records() &&
                 !DSL_PU_Interface_Image_Find_Formal
                      (owner_pu_st, argument.callee_formal_ordinal, &formal)))
                return DSL_Call_ABI_PU_Report
                           (diagnostic, "actual/formal type mismatch",
                            argument.id);
            projected = DSL_PU_Interface_Image_Has_Records() &&
                DSL_Runtime_Interface_Image_Find_Value
                    (owner_pu_st, formal.formal_value_id, &runtime_formal);
            if ((!projected &&
                 (formal.formal_st != formal_st ||
                  formal.formal_ty != value.ty)) ||
                (projected &&
                 (runtime_formal.handle_st != formal_st ||
                  runtime_formal.handle_ty != ST_type(St_Table[formal_st]))))
                return DSL_Call_ABI_PU_Report
                           (diagnostic, "actual/formal type mismatch",
                            argument.id);
        }
    }
    return TRUE;
}

/* Emit the stable PU-interface diagnostic shape and return FALSE. */
static BOOL
DSL_PU_Interface_PU_Report
        (FILE *diagnostic, const char *message, UINT32 id)
{
    if (diagnostic != NULL)
        fprintf(diagnostic, "DSL PU interface error: %s id=%u\n",
                message, id);
    return FALSE;
}

/*
 * Validate logical formal-row identity, ownership, uniqueness and matching
 * recorded ST/TY facts without a callee local symtab or physical tree proof.
 * Owner is a live global function; source value owner metadata/TY table bounds,
 * contiguous ordinal coverage and physical identity are not proved here.
 * Require safe shared rows; first error returns FALSE with optional diagnostics,
 * no table writes or PU activation.
 */
BOOL
DSL_PU_Interface_Image_Validate (FILE *diagnostic)
{
    for (UINT32 i = 1; i <= DSL_PU_Interface_Image_Formal_Count(); ++i) {
        DSL_PU_FORMAL_RECORD record;
        DSL_IR_VALUE_RECORD value;
        if (!DSL_PU_Interface_Image_Get_Formal(i, &record) ||
            record.id != i ||
            !DSL_IR_Image_PU_ST_Valid(record.owner_pu_st) ||
            record.formal_value_id == DSL_IR_VALUE_INVALID_ID ||
            !DSL_IR_Image_Get_Value(record.formal_value_id, &value) ||
            record.formal_ordinal == DSL_PU_FORMAL_INVALID_ORDINAL ||
            ST_IDX_level(record.formal_st) <= GLOBAL_SYMTAB ||
            ST_IDX_index(record.formal_st) == 0 ||
            TY_IDX_index(record.formal_ty) == 0 ||
            record.flags != 0 || record.reserved != 0 ||
            value.value_kind != DSL_IR_VALUE_SYMBOL ||
            value.producer_node_id != DSL_IR_NODE_INVALID_ID ||
            value.st != record.formal_st || value.ty != record.formal_ty)
            return DSL_PU_Interface_PU_Report
                       (diagnostic, "invalid image formal", i);
        for (UINT32 j = 1; j < i; ++j) {
            DSL_PU_FORMAL_RECORD previous;
            if (!DSL_PU_Interface_Image_Get_Formal(j, &previous))
                return DSL_PU_Interface_PU_Report
                           (diagnostic, "missing image formal", j);
            if (previous.owner_pu_st == record.owner_pu_st &&
                (previous.formal_ordinal == record.formal_ordinal ||
                 previous.formal_value_id == record.formal_value_id ||
                 previous.formal_st == record.formal_st))
                return DSL_PU_Interface_PU_Report
                           (diagnostic, "duplicate image formal", i);
        }
    }
    return TRUE;
}



/* Sort owned source rows by ordinal, skip retirements and compare remaining
 * physical IDNAME/ST/TY/class with canonical or projected formals. Add runtime
 * binding count for total coverage, without proving each binding's identity.
 * Empty formal storage succeeds even for NULL pu; otherwise caller establishes
 * active locals and valid shared/retirement/projection facts. No PU switch or
 * tree/table edits; FALSE diagnoses first mismatch, scratch allocations escape. */
BOOL
DSL_PU_Interface_Image_Validate_PU (PU_Info *pu, FILE *diagnostic)
{
    if (!DSL_PU_Interface_Image_Has_Records())
        return TRUE;
    if (pu == NULL || PU_Info_tree_ptr(pu) == NULL ||
        ST_IDX_index(PU_Info_proc_sym(pu)) == 0 ||
        !DSL_IR_Image_Current_PU_Is(PU_Info_proc_sym(pu)))
        return DSL_PU_Interface_PU_Report
                   (diagnostic, "missing program unit", 0);

    ST_IDX owner_pu_st = PU_Info_proc_sym(pu);
    WN *entry = PU_Info_tree_ptr(pu);
    UINT32 expected_ordinal = 0;
    if (WN_operator(entry) != OPR_FUNC_ENTRY)
        return DSL_PU_Interface_PU_Report
                   (diagnostic, "invalid function entry", 0);

    std::vector<DSL_PU_FORMAL_RECORD> ordered_formals;
    for (UINT32 i = 1; i <= DSL_PU_Interface_Image_Formal_Count(); ++i) {
        DSL_PU_FORMAL_RECORD formal;
        if (!DSL_PU_Interface_Image_Get_Formal(i, &formal))
            return DSL_PU_Interface_PU_Report
                       (diagnostic, "missing formal", i);
        if (formal.owner_pu_st != owner_pu_st)
            continue;
        ordered_formals.push_back(formal);
    }
    std::sort(ordered_formals.begin(), ordered_formals.end(),
              DSL_PU_FORMAL_ORDINAL_LESS());
    for (UINT32 i = 0; i < ordered_formals.size(); ++i) {
        const DSL_PU_FORMAL_RECORD &formal = ordered_formals[i];
        DSL_RETIRED_FORMAL_RECORD retired;
        if (DSL_Program_Interface_Image_Find_Retired_Formal
                (formal.id, &retired))
            continue;
        if (expected_ordinal >= WN_num_formals(entry))
            return DSL_PU_Interface_PU_Report
                       (diagnostic, "formal ordinal mismatch", formal.id);
        WN *idname = WN_formal(entry, expected_ordinal);
        DSL_IR_VALUE_RECORD value;
        DSL_RUNTIME_VALUE_PROJECTION_RECORD runtime_formal;
        BOOL projected = DSL_Runtime_Interface_Image_Find_Value
                             (owner_pu_st, formal.formal_value_id,
                              &runtime_formal);
        if (idname == NULL || WN_operator(idname) != OPR_IDNAME ||
            WN_st_idx(idname) !=
                (projected ? runtime_formal.handle_st : formal.formal_st) ||
            ST_IDX_level(WN_st_idx(idname)) != CURRENT_SYMTAB ||
            ST_IDX_index(WN_st_idx(idname)) >=
                ST_Table_Size(CURRENT_SYMTAB) ||
            (ST_sclass(St_Table[WN_st_idx(idname)]) != SCLASS_FORMAL &&
             ST_sclass(St_Table[WN_st_idx(idname)]) != SCLASS_FORMAL_REF) ||
            ST_type(St_Table[WN_st_idx(idname)]) !=
                (projected ? runtime_formal.handle_ty : formal.formal_ty) ||
            !DSL_IR_Image_Get_Value(formal.formal_value_id, &value) ||
            (!projected && !DSL_Call_ABI_Value_Matches_ST
                 (value, owner_pu_st, formal.formal_st)))
            return DSL_PU_Interface_PU_Report
                       (diagnostic, "formal value mismatch", formal.id);
        ++expected_ordinal;
    }
    UINT32 binding_count = 0;
    for (UINT32 i = 1;
         i <= DSL_Program_Interface_Image_Runtime_Binding_Count(); ++i) {
        DSL_RUNTIME_INPUT_BINDING_RECORD binding;
        if (DSL_Program_Interface_Image_Get_Runtime_Binding(i, &binding) &&
            binding.owner_pu_st == owner_pu_st)
            ++binding_count;
    }
    if (expected_ordinal + binding_count != WN_num_formals(entry))
        return DSL_PU_Interface_PU_Report
                   (diagnostic, "incomplete formal interface", 0);
    return TRUE;
}
