/* Copyright (C) 2026 Open64 Project */

/* Explicit offline driver for the DRR1-B same-PU query on retained images.
 * Establish ordinary reader/target/scope/pool lifetime and report every actual
 * managed boundary. No producer, IR, legacy row or disposition is repaired.
 * Optional entry mode checks DRR1-C admission on each selected PU without
 * changing the existing B query mode or inferring profiles from legacy code.
 * Optional cache mode reports DRR1-D state/value/grant preflight; missing
 * declarations in retained producers remain unsupported. Designs:
 * doc/AI-COMPILER-DSL-REGION-DRR1-B.md, doc/AI-COMPILER-DSL-REGION-DRR1-C.md
 * and doc/AI-COMPILER-DSL-REGION-DRR1-D.md. DRR2 structure mode validates
 * actual native definitions/uses/call ABI, complete tensor/symbol metadata and
 * separately inspects persisted REGION rows before reporting comparable facts:
 * doc/AI-COMPILER-DSL-REGION-DRR2.md. Projected mode independently collects
 * physical call operands before comparing source projection rows; it does not
 * apply the source-tensor gatekeeper to already projected operands. See
 * doc/AI-COMPILER-DRR3-FHE-JOINT-VALIDATION.md. */
#include <stdio.h>
#include <string.h>
#include <vector>
#include "defs.h"
#include "config.h"
#include "config_targ_opt.h"
#include "controls.h"
#include "dsl_executable_interface.h"
#include "dsl_entry_admission.h"
#include "dsl_cache_access.h"
#include "dsl_gatekeeper.h"
#include "dsl_ir_rewrite.h"
#include "dsl_pu_interface_verify.h"
#include "dsl_program_interface.h"
#include "../../../common/ir_image/dsl_image_service.h"
#include "strtab.h"
#include "dsl_region.h"
#include "dsl_region_internal.h"
#include "err_host.tab"
#include "errors.h"
#include "erglob.h"
#include "glob.h"
#include "ir_bread.h"
#include "ir_reader.h"
#include "mempool.h"
#include "symtab.h"
#include "wn.h"

BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;

/* This isolated reader publishes no compiler output needing signal cleanup. */
void Signal_Cleanup(INT) {}

/* Native diagnostics have no host-specific parameter expansion here. */
const char *Host_Format_Parm(INT, MEM_PTR) { return ""; }

/* Report derived source/physical facts only when the query produced them. */
static void
DSL_if_audit_facts(const DSL_EXECUTABLE_INTERFACE &facts)
{
    const DSL_INTERFACE_FACT *arrays[3] = {facts.inputs, facts.results, facts.escapes};
    UINT32 sizes[3] = {facts.input_count, facts.result_count, facts.escape_count};
    for (UINT32 kind = 0; kind < 3; ++kind)
        for (UINT32 i = 0; i < sizes[kind]; ++i) {
            const DSL_INTERFACE_FACT &fact = arrays[kind][i];
            printf("FACT kind=%u ordinal=%u st=%u physical=%u channel=%u ty=%u value=%u flags=%u source_ordinal=%u\n",
                kind, fact.ordinal, (UINT32)fact.st, (UINT32)fact.physical_st,
                (UINT32)fact.interface_st, (UINT32)fact.ty, fact.value_id, fact.flags, fact.source_ordinal);
        }
}

/* Walk only this driver's active body to enumerate legacy comparison targets.
 * The production derivation remains independently responsible for all facts. */
static void
DSL_if_audit_regions(PU_Info *pu, WN *wn, MEM_POOL *pool, UINT32 *count)
{
    if (wn == NULL) return;
    if (WN_operator(wn) == OPR_REGION) {
        if (DSL_Region_Is_Managed_WN(pu, wn)) {
            DSL_EXECUTABLE_INTERFACE facts = {};
            DSL_INTERFACE_STATUS status = DSL_executable_interface_compare_legacy
                (pu, wn, pool, 1000000, &facts, stderr);
            printf("REGION pu=%u index=%u status=%u derived=%u inputs=%u results=%u escapes=%u\n",
                (UINT32)PU_Info_proc_sym(pu), ++*count, (UINT32)status,
                facts.owner != 0, facts.input_count, facts.result_count, facts.escape_count);
            DSL_if_audit_facts(facts);
        }
        DSL_if_audit_regions(pu, WN_region_body(wn), pool, count);
    } else if (WN_operator(wn) == OPR_BLOCK) {
        for (WN *statement = WN_first(wn); statement != NULL; statement = WN_next(statement))
            DSL_if_audit_regions(pu, statement, pool, count);
    }
}

/* Read exact selected-PU value identity for a physical local reference. Names
 * are existing identity keys, never CNN recognition or grouping authority. */
static BOOL
DSL_if_audit_value(PU_Info *pu, ST_IDX st, DSL_IR_VALUE_RECORD *value)
{
    return DSL_IR_Image_Find_PU_Value(st, ST_name(St_Table[st]),
        ST_name(St_Table[PU_Info_proc_sym(pu)]), value) && value->st == st && value->ty == ST_type(St_Table[st]);
}

/* Report real executable definition/operand order after native integrity and
 * call-ABI checks. This audit is not an optimizer or a replacement graph. It
 * ignores descriptive notes and managed wrapper structure only in its report;
 * raw images/dumps remain the independent, unnormalized review artifacts. */
static BOOL
DSL_if_audit_structure(PU_Info *pu, WN *wn, UINT32 *visited)
{
    if (wn == NULL) return TRUE;
    if (++*visited > 1000000) return FALSE;
    if (WN_operator(wn) == OPR_COMMENT) return !DSL_WN_Has_Opcode(wn);
    if (WN_operator(wn) == OPR_BLOCK) {
        for (WN *stmt = WN_first(wn); stmt != NULL; stmt = WN_next(stmt))
            if (!DSL_if_audit_structure(pu, stmt, visited)) return FALSE;
        return TRUE;
    }
    if (WN_operator(wn) == OPR_REGION) {
        if (!DSL_Region_Is_Managed_WN(pu, wn)) {
            fprintf(stderr, "STRUCTURE: unmanaged REGION needs its owning-phase proof\n");
            return FALSE;
        }
        return DSL_if_audit_structure(pu, WN_region_body(wn), visited);
    }
    if (WN_operator(wn) == OPR_STID && DSL_WN_Is_Native(WN_kid0(wn))) {
        WN *expression = WN_kid0(wn); DSL_LOGICAL_OPCODE logical; DSL_IR_VALUE_RECORD result;
        if (!DSL_WN_Get_Logical_Opcode(expression, &logical, NULL)) return FALSE;
        BOOL source = logical.dsl_operator == OPR_DSLMODELINPUT || logical.dsl_operator == OPR_DSLTENSORCONST;
        if (source ? !DSL_if_audit_value(pu, WN_st_idx(wn), &result) :
            !DSL_IR_Image_Find_Definition_Value(pu, wn, &result)) return FALSE;
        DSL_IR_NODE_RECORD node;
        if (!DSL_IR_Image_Get_Node(result.producer_node_id, &node)) return FALSE;
        printf("NODE value=%u node=%u op=%s version=%u ty=%u kind=%u flags=%u name=%s\n",
            result.id, node.id, DSL_OPERATOR_name(logical.dsl_operator), logical.effective_version,
            result.ty, result.value_kind, result.flags, ST_name(St_Table[result.st]));
        printf("VALUE_METADATA %u %s\n", result.id, Index_To_Str(result.metadata));
        for (INT32 i = 0; i < WN_kid_count(expression); ++i) {
            WN *kid = WN_kid(expression, i); DSL_IR_VALUE_RECORD operand;
            if (kid == NULL || WN_operator(kid) != OPR_LDID || !DSL_if_audit_value(pu, WN_st_idx(kid), &operand)) return FALSE;
            printf("EDGE node=%u ordinal=%u value=%u ty=%u\n", node.id, (UINT32)i, operand.id, WN_ty(kid));
        }
        for (UINT32 i = 0; i < node.attribute_count; ++i) {
            DSL_IR_ATTRIBUTE_RECORD attribute;
            if (!DSL_IR_Image_Get_Attribute(node.first_attribute_id + i, &attribute)) return FALSE;
            printf("ATTRIBUTE %u %u %s=%s\n", node.id, attribute.value_kind, Index_To_Str(attribute.name), Index_To_Str(attribute.value));
        }
        return TRUE;
    }
    if (WN_operator(wn) == OPR_CALL) {
        DSL_CALLSITE_METADATA_RECORD call;
        if (!DSL_Call_Image_Find_Callsite(wn, &call)) return FALSE;
        printf("CALL id=%u callee=%s ordinal=%u class=%s instance=%s context=%s\n", call.id,
            ST_name(St_Table[call.callee_pu_st]), call.source_call_ordinal, Index_To_Str(call.canonical_class_name),
            Index_To_Str(call.instance_path), Index_To_Str(call.context_identity));
        for (UINT32 i = 0; i < DSL_Call_ABI_Image_Argument_Count(); ++i) {
            DSL_CALL_ARGUMENT_RECORD argument;
            if (!DSL_Call_ABI_Image_Get_Argument(i + 1, &argument)) return FALSE;
            if (argument.callsite_id != call.id) continue;
            printf("ARGUMENT call=%u actual=%u formal=%u value=%u role=%s\n", call.id,
                argument.actual_ordinal, argument.callee_formal_ordinal, argument.argument_value_id, Index_To_Str(argument.semantic_role));
        }
    }
    if (WN_operator(wn) == OPR_STID && WN_kid_count(wn) == 1 && WN_operator(WN_kid0(wn)) == OPR_LDID) {
        DSL_IR_VALUE_RECORD value;
        if (!DSL_if_audit_value(pu, WN_st_idx(WN_kid0(wn)), &value)) return FALSE;
        printf("TRANSPORT target=%s value=%u ty=%u\n", ST_name(St_Table[WN_st_idx(wn)]), value.id, WN_ty(wn));
    }
    if (WN_operator(wn) == OPR_RETURN || WN_operator(wn) == OPR_RETURN_VAL) printf("RETURN %s\n", OPERATOR_name(WN_operator(wn)));
    for (INT32 i = 0; i < WN_kid_count(wn); ++i)
        if (!DSL_if_audit_structure(pu, WN_kid(wn, i), visited)) return FALSE;
    return TRUE;
}

/* Inspect every real local variable's flags, complete tensor attributes and
 * persisted compiler metadata. CLASS_NAME notes/classifiers are intentionally
 * outside this semantic symbol census; raw dumps still retain all of them.
 * No local from another PU is opened and all strings remain borrowed. */
static BOOL
DSL_if_audit_symbols()
{
    for (UINT32 i = 1; i < ST_Table_Size(CURRENT_SYMTAB); ++i) {
        ST_IDX st = make_ST_IDX(i, CURRENT_SYMTAB);
        if (ST_class(St_Table[st]) != CLASS_VAR) continue;
        TY_IDX ty = ST_type(St_Table[st]);
        printf("SYMBOL name=%s ty=%u flags=%u flags_ext=%u position=%llu\n", ST_name(St_Table[st]), ty,
            (UINT32)St_Table[st].flags, (UINT32)St_Table[st].flags_ext, (unsigned long long)ST_Srcpos(St_Table[st]));
        if (TY_is_tensor_extension(ty)) {
            for (UINT32 j = 0; j < TY_tensor_attribute_count(ty); ++j) {
                const char *key = NULL, *value = NULL; TY_DSL_BIND_STATE state;
                if (!TY_tensor_attribute_at(ty, j, &key, &value, &state)) return FALSE;
                printf("TYPE_ATTRIBUTE %s %u %s=%s\n", ST_name(St_Table[st]), (UINT32)state,
                    key == NULL ? "<missing>" : key, value == NULL ? "<unbound>" : value);
            }
        }
        for (UINT32 j = 0; j < ST_tensor_metadata_count(st); ++j) {
            const char *key = NULL, *value = NULL; TY_DSL_BIND_STATE state;
            if (!ST_tensor_metadata_at(st, j, &key, &value, &state)) return FALSE;
            printf("SYMBOL_METADATA %s %u %s=%s\n", ST_name(St_Table[st]), (UINT32)state,
                key == NULL ? "<missing>" : key, value == NULL ? "<unbound>" : value);
        }
    }
    return TRUE;
}

/* Check/report one selected PU without owning any pool or changing context.
 * FALSE leaves cleanup to the reader driver's normal loop, including failed
 * integrity, metadata or bounded structure queries. */
static BOOL
DSL_if_audit_PU_structure(PU_Info *pu)
{
    if (!DSL_Gatekeeper_Verify_PU(pu, stderr, NULL) || !DSL_Call_ABI_Image_Validate_PU(pu, stderr)) return FALSE;
    printf("OWNER %s\n", ST_name(St_Table[PU_Info_proc_sym(pu)]));
    DSL_PU_SOURCE_IDENTITY_RECORD identity;
    if (DSL_Call_Image_Find_PU_Identity(PU_Info_proc_sym(pu), &identity))
        printf("SOURCE definition=%s module=%s file=%s line=%u flags=%u\n",
            Index_To_Str(identity.canonical_definition_name), Index_To_Str(identity.defining_module),
            Index_To_Str(identity.defining_file), identity.defining_line, identity.flags);
    for (INT32 i = 0; i < WN_num_formals(PU_Info_tree_ptr(pu)); ++i) {
        ST_IDX st = WN_st_idx(WN_formal(PU_Info_tree_ptr(pu), i));
        printf("FORMAL ordinal=%u name=%s ty=%u\n", (UINT32)i, ST_name(St_Table[st]), ST_type(St_Table[st]));
    }
    if (!DSL_if_audit_symbols()) return FALSE;
    UINT32 visited = 0;
    if (!DSL_if_audit_structure(pu, WN_func_body(PU_Info_tree_ptr(pu)), &visited)) return FALSE;
    return TRUE;
}

/* One physical operand discovered without consulting projection rows. Scratch
 * is owned by the selected-PU audit invocation and never escapes its vector. */
struct DSL_AUDIT_PROJECTED_ARGUMENT {
    const WN *call;
    UINT32 ordinal;
    UINT32 direction;
    ST_IDX st;
    TY_IDX ty;
};

/* Collect bounded physical call facts before consulting managed call metadata.
 * The projected ABI accepts direct input handles and address-passed results.
 * Scalar specialization inputs and control flow need a different audit; refuse
 * them rather than treating an unsupported shape as proof. Never mutate WNs. */
static BOOL
DSL_if_audit_collect_projected(const WN *wn, UINT32 *visited,
    std::vector<DSL_AUDIT_PROJECTED_ARGUMENT> *arguments)
{
    if (wn == NULL) return TRUE;
    if (++*visited > 1000000) return FALSE;
    if (WN_operator(wn) == OPR_BLOCK) {
        for (const WN *stmt = WN_first(wn); stmt != NULL; stmt = WN_next(stmt))
            if (!DSL_if_audit_collect_projected(stmt, visited, arguments)) return FALSE;
        return TRUE;
    }
    if (WN_operator(wn) == OPR_IF || WN_operator(wn) == OPR_DO_LOOP ||
        WN_operator(wn) == OPR_WHILE_DO || WN_operator(wn) == OPR_DO_WHILE ||
        WN_operator(wn) == OPR_GOTO || WN_operator(wn) == OPR_TRUEBR ||
        WN_operator(wn) == OPR_FALSEBR || WN_operator(wn) == OPR_SWITCH ||
        WN_operator(wn) == OPR_COMPGOTO || WN_operator(wn) == OPR_AGOTO ||
        WN_operator(wn) == OPR_ICALL || WN_operator(wn) == OPR_PICCALL ||
        WN_operator(wn) == OPR_INTRINSIC_CALL) return FALSE;
    if (WN_operator(wn) == OPR_CALL) {
        for (INT32 ordinal = 0; ordinal < WN_kid_count(wn); ++ordinal) {
            if (++*visited > 1000000) return FALSE;
            const WN *parm = WN_kid(wn, ordinal);
            if (parm == NULL || WN_operator(parm) != OPR_PARM ||
                WN_kid0(parm) == NULL) return FALSE;
            const WN *value = WN_kid0(parm);
            UINT32 direction;
            if (WN_operator(value) == OPR_LDID &&
                (WN_parm_flag(parm) & WN_PARM_BY_VALUE) != 0)
                direction = DSL_RUNTIME_CALL_INPUT;
            else if (WN_operator(value) == OPR_LDA &&
                (WN_parm_flag(parm) & (WN_PARM_BY_REFERENCE | WN_PARM_OUT)) ==
                    (WN_PARM_BY_REFERENCE | WN_PARM_OUT))
                direction = DSL_RUNTIME_CALL_RESULT;
            else return FALSE;
            DSL_AUDIT_PROJECTED_ARGUMENT fact = {
                wn, (UINT32)ordinal, direction, WN_st_idx(value), WN_ty(parm)};
            arguments->push_back(fact);
        }
        return TRUE;
    }
    for (INT32 kid = 0; kid < WN_kid_count(wn); ++kid)
        if (!DSL_if_audit_collect_projected(WN_kid(wn, kid), visited, arguments)) return FALSE;
    return TRUE;
}

/* Compare independently discovered actuals with source projections only after
 * collection completes. Join exact handle/direction identity independently of
 * old source ordinals; the existing program ABI verifier checks final positions
 * after retirement and added resource inputs. Repeated ambiguous handle actuals
 * refuse in this bounded audit. Require
 * exact owner/slot/type/direction and one physical witness per stored row.
 * Refusal leaves compiler state unchanged; all scratch dies before PU turnover. */
static BOOL
DSL_if_audit_projected(PU_Info *pu)
{
    std::vector<DSL_AUDIT_PROJECTED_ARGUMENT> arguments;
    UINT32 visited = 0;
    if (!DSL_if_audit_collect_projected(WN_func_body(PU_Info_tree_ptr(pu)),
            &visited, &arguments)) return FALSE;
    ST_IDX owner = PU_Info_proc_sym(pu);
    UINT32 inputs = 0, results = 0;
    for (size_t i = 0; i < arguments.size(); ++i) {
        const DSL_AUDIT_PROJECTED_ARGUMENT &fact = arguments[i];
        DSL_CALLSITE_METADATA_RECORD call;
        if (!DSL_Call_Image_Find_Callsite(fact.call, &call)) return FALSE;
        printf("PHYSICAL_ACTUAL owner=%u call=%u actual=%u direction=%u handle=%u ty=%u\n",
            (UINT32)owner, call.id, fact.ordinal, fact.direction,
            (UINT32)fact.st, (UINT32)fact.ty);
    }
    for (UINT32 id = 1; id <= DSL_Runtime_Interface_Image_Call_Count(); ++id) {
        DSL_RUNTIME_CALL_PROJECTION_RECORD row;
        if (!DSL_Runtime_Interface_Image_Get_Call(id, &row)) return FALSE;
        if (row.owner_pu_st != owner) continue;
        DSL_RUNTIME_VALUE_PROJECTION_RECORD value;
        if (!DSL_Runtime_Interface_Image_Get_Value(row.value_projection_id, &value) ||
            value.owner_pu_st != owner || value.source_value_id != row.source_value_id)
            return FALSE;
        UINT32 matches = 0;
        for (size_t i = 0; i < arguments.size(); ++i) {
            const DSL_AUDIT_PROJECTED_ARGUMENT &fact = arguments[i];
            DSL_CALLSITE_METADATA_RECORD call;
            if (!DSL_Call_Image_Find_Callsite(fact.call, &call)) return FALSE;
            if (call.id != row.callsite_id || fact.st != value.handle_st) continue;
            if (call.owner_pu_st != owner || fact.direction != row.direction ||
                fact.st != value.handle_st ||
                (fact.direction == DSL_RUNTIME_CALL_INPUT ? fact.ty != value.handle_ty :
                 TY_kind(fact.ty) != KIND_POINTER || TY_pointed(fact.ty) != value.handle_ty))
                return FALSE;
            ++matches;
        }
        if (matches != 1) return FALSE;
        if (row.direction == DSL_RUNTIME_CALL_INPUT) ++inputs;
        else if (row.direction == DSL_RUNTIME_CALL_RESULT) ++results;
        else return FALSE;
        printf("PROJECTED_JOIN owner=%u call=%u actual=%u direction=%u value=%u handle=%u\n",
            (UINT32)owner, row.callsite_id, row.actual_ordinal, row.direction,
            row.source_value_id, (UINT32)value.handle_st);
    }
    if (!DSL_Program_Interface_Validate_PU(pu, stderr)) return FALSE;
    printf("PROJECTED owner=%u physical_actuals=%u source_inputs=%u source_results=%u\n",
        (UINT32)owner, (UINT32)arguments.size(), inputs, results);
    return TRUE;
}

/* Read a matching-target artifact without generation or modification. Exit
 * zero means audit execution completed, not that every reported proof matched;
 * the companion runner must check the explicit disposition oracle. Optional
 * entry/cache modes invoke their selected-PU services, never the legacy
 * comparison or a producer/region-derived permission. Structure mode performs
 * native/call-ABI integrity, flags, attributes/metadata and definition/use order;
 * it returns nonzero when proof fails. Regions mode reports actual persisted
 * subsection/interface facts separately, not semantic acceptance. Projected
 * mode checks straight-line projected call ABI after deriving physical actuals;
 * it does not claim source-tensor or terminal control-flow verification. */
int
main(int argc, char **argv)
{
    if (argc != 2 && (argc != 3 || (strcmp(argv[2], "entry") != 0 && strcmp(argv[2], "cache") != 0 && strcmp(argv[2], "structure") != 0 && strcmp(argv[2], "regions") != 0 && strcmp(argv[2], "projected") != 0))) return 2;
    const BOOL entry_mode = argc == 3 && strcmp(argv[2], "entry") == 0;
    const BOOL cache_mode = argc == 3 && strcmp(argv[2], "cache") == 0;
    const BOOL structure_mode = argc == 3 && strcmp(argv[2], "structure") == 0;
    const BOOL regions_mode = argc == 3 && strcmp(argv[2], "regions") == 0;
    const BOOL projected_mode = argc == 3 && strcmp(argv[2], "projected") == 0;
    setvbuf(stdout, NULL, _IOLBF, 0);
    MEM_Initialize(); Set_Error_Tables(Phases, host_errlist); Init_Error_Handler(10);
    Set_Error_File(NULL); Set_Error_Line(ERROR_LINE_UNKNOWN);
    Preconfigure(); Init_Controls_Tbl();
#ifdef TARG_RISCV64
    static char abi[] = "lp64d", isa[] = "rv64gc";
    ABI_Name = abi; ISA_Name = isa;
#else
    static char abi[] = "n64";
    ABI_Name = abi;
#endif
#ifdef TARG_X8664
    puts("AUDIT TARGET x8664 frontend-n64");
#elif defined(TARG_MIPS)
    puts("AUDIT TARGET mips n64");
#elif defined(TARG_RISCV64)
    puts("AUDIT TARGET riscv64 lp64d");
#else
    puts("AUDIT TARGET unqualified");
#endif
    Configure(); IR_reader_init();
    if (Open_Input_Info(argv[1]) == NULL) return 1;
    Initialize_Symbol_Tables(FALSE); New_Scope(GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);
    PU_Info *program = Read_Global_Info(NULL);
    if (program == NULL) return 1;
    Initialize_Special_Global_Symbols();
    MEM_POOL facts_pool;
    MEM_POOL_Initialize(&facts_pool, "executable interface corpus facts", TRUE);
    MEM_POOL_Push(&facts_pool);
    UINT32 pu_count = 0, region_count = 0;
    BOOL structure_valid = TRUE;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        if (PU_Info_child(pu) != NULL) return 1;
        WN_Mem_Push(); MEM_POOL_Push(MEM_pu_nz_pool_ptr); MEM_POOL_Push(MEM_pu_pool_ptr);
        Read_Local_Info(MEM_pu_nz_pool_ptr, pu);
        Current_PU_Info = pu; Current_pu = &PU_Info_pu(pu); Current_Map_Tab = PU_Info_maptab(pu);
        if (projected_mode) {
            if (!DSL_if_audit_projected(pu)) structure_valid = FALSE;
            ++pu_count;
        } else if (regions_mode) {
            printf("REGION_ROWS owner=%s bytes=%llu interfaces=%u\n", ST_name(St_Table[PU_Info_proc_sym(pu)]),
                (unsigned long long)PU_Info_subsect_size(pu, WT_REGIONS), DSL_Region_Interface_Count(pu));
            DSL_Region_Print_PU(stdout, pu);
            ++pu_count;
        } else if (structure_mode) {
            if (!DSL_if_audit_PU_structure(pu)) structure_valid = FALSE;
            ++pu_count;
        } else if (cache_mode) {
            VHO_DSL_CACHE_ACCESS_RESULT facts = {};
            DSL_INTERFACE_STATUS status = VHO_DSL_cache_access_check(pu, &facts_pool, 1000000, &facts, stderr);
            printf("CACHE owner=%u index=%u status=%u bindings=%u reads=%u effects=%u\n",
                (UINT32)PU_Info_proc_sym(pu), ++pu_count, (UINT32)status,
                facts.binding_count, facts.read_count, facts.effect_count);
        } else if (entry_mode) {
            DSL_INTERFACE_STATUS status = VHO_DSL_entry_admit(pu, stderr);
            printf("ENTRY owner=%u index=%u status=%u\n",
                (UINT32)PU_Info_proc_sym(pu), ++pu_count, (UINT32)status);
        } else {
            DSL_EXECUTABLE_INTERFACE facts = {};
            DSL_INTERFACE_STATUS status = DSL_executable_interface_derive
                (pu, WN_func_body(PU_Info_tree_ptr(pu)), &facts_pool, 1000000, &facts, stderr);
            printf("PU owner=%u index=%u status=%u derived=%u inputs=%u results=%u escapes=%u\n",
                (UINT32)PU_Info_proc_sym(pu), ++pu_count, (UINT32)status, facts.owner != 0,
                facts.input_count, facts.result_count, facts.escape_count);
            DSL_if_audit_facts(facts);
            DSL_if_audit_regions(pu, WN_func_body(PU_Info_tree_ptr(pu)), &facts_pool, &region_count);
        }
        DSL_Region_Discard_PU_Store(pu); Free_Local_Info(pu);
        MEM_POOL_Pop(MEM_pu_pool_ptr); MEM_POOL_Pop(MEM_pu_nz_pool_ptr); WN_Mem_Pop();
    }
    MEM_POOL_Pop(&facts_pool); MEM_POOL_Delete(&facts_pool); Free_Input_Info();
    printf("AUDIT COMPLETE pus=%u regions=%u\n", pu_count, region_count);
    return structure_valid ? 0 : 1;
}
