/* Copyright (C) 2026 Open64 Project */

/* State-to-tensor authority tests use real native and mapped PUs, typed
 * declarations and actual operand/effect/result accesses. Read-only component
 * success never certifies functional append or full decoder admission.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-D.md. */
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <sys/wait.h>
#include "defs.h"
#include "config.h"
#include "config_targ_opt.h"
#include "controls.h"
#include "dsl_builder.h"
#include "dsl_entry_declarations.h"
#include "dsl_executable_interface.h"
#include "dsl_entry_admission.h"
#include "dsl_cache_access.h"
#include "dsl_gatekeeper.h"
#include "dsl_opcode.h"
#include "dsl_domain.h"
#include "../../../common/ir_image/dsl_image_service.h"
#include "dsl_ir_image.h"
#include "ir_bread.h"
#include "wn_pragmas.h"
#include "strtab.h"
#include "dsl_pu_transaction.h"
#include "dsl_region.h"
#include "dwarf_DST_mem.h"
#include "erglob.h"
#include "err_host.tab"
#include "errors.h"
#include "glob.h"
#include "ir_bwrite.h"
#include "ir_reader.h"
#include "pu_info_storage.h"
#include "srcpos.h"
#include "symtab_utils.h"
#include "wn_util.h"
#include "wn_map.h"

BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;

/* This standalone fixture has no interrupted backend publication to clean. */
void Signal_Cleanup(INT) {}

/* Native test diagnostics need no host-specific argument formatting. */
const char *Host_Format_Parm(INT, MEM_PTR) { return ""; }

/* Initialize the real target. Producers create symbols/DST; mapped readers
 * establish their own tables through Read_Global_Info, exactly once. */
static void
VHO_DSL_cache_test_context(BOOL producer)
{
    MEM_Initialize();
    Set_Error_Tables(Phases, host_errlist);
    Init_Error_Handler(10);
    Set_Error_File(NULL);
    Set_Error_Line(ERROR_LINE_UNKNOWN);
    Preconfigure();
    Init_Controls_Tbl();
#ifdef TARG_RISCV64
    static char abi[] = "lp64d", isa[] = "rv64gc";
    ABI_Name = abi; ISA_Name = isa;
#else
    static char abi[] = "n64";
    ABI_Name = abi;
#endif
    Configure();
    IR_reader_init();
    if (producer) {
        Initialize_Symbol_Tables(TRUE);
        DST_Init(NULL, 0);
    }
}

/* Select only a caller-supplied resident PU and its live saved scope. */
static void
VHO_DSL_cache_test_select(PU_Info *pu)
{
    Current_scope = PU_lexical_level(PU_Info_pu(pu));
    Restore_Local_Symtab(pu);
    Current_pu = &PU_Info_pu(pu);
    Current_PU_Info = pu;
    Current_Map_Tab = PU_Info_maptab(pu);
}

/* Write real PUs with no-replace publication. This deliberately consumes the
 * original PU_Info writer state, so later cleanup must use owner records. */
static BOOL
VHO_DSL_cache_test_write(PU_Info *program, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    Irb_File_Name = temporary;
    if (Open_Output_Info(Irb_File_Name) == NULL)
        return FALSE;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        VHO_DSL_cache_test_select(pu);
        Write_PU_Info(pu);
    }
    Write_Global_Info(program);
    Close_Output_Info();
    return link(temporary, path) == 0 && unlink(temporary) == 0;
}

/* Capture the before boundary in a child, preserving parent native state.
 * The after boundary below is written in the parent before actual release. */
static BOOL
VHO_DSL_cache_test_snapshot(PU_Info *program, const char *path)
{
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0)
        _exit(VHO_DSL_cache_test_write(program, path) ? 0 : 1);
    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    return waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0;
}



#define VHO_DSL_CACHE_REQUIRE(condition, reason) \
    do { if (!(condition)) { fprintf(stderr, "CACHE FAIL %s\n", reason); return FALSE; } \
         printf("CACHE PASS %s\n", reason); } while (0)

/* Fixture-owned references, not a substitute state/value or permission model. */
struct VHO_DSL_CACHE_FIXTURE {
    PU_Info *pu;
    DSL_BUILDER_VALUE inputs[6];
    DSL_BUILDER_VALUE attention;
    DSL_BUILDER_STATE states[4];
    DSL_CACHE_BINDING bindings[4];
    DSL_CACHE_GRANT grants[8];
    DSL_CACHE_DECLARATION_REQUEST request;
};

/* Create a true native Attention and ordered tensor formals. Legacy v2 keeps
 * exactly three operands and two MODIFY rows; no append semantics are added. */
static BOOL
VHO_DSL_cache_test_build(VHO_DSL_CACHE_FIXTURE *fixture, UINT32 version, BOOL swapped, UINT32 layers = 1)
{
    memset(fixture, 0, sizeof(*fixture));
    PU_Info *pu = DSL_Builder_Create_Minimal_PU("cache_access");
    VHO_DSL_CACHE_REQUIRE(pu != NULL, "native_pu");
    fixture->pu = pu;
    UINT32 file = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_PU_SOURCE_IDENTITY identity = {};
    identity.canonical_definition_name = "cache_access";
    identity.defining_module = "dsl.cache.access.contract";
    identity.defining_file = __FILE__;
    identity.defining_line = __LINE__;
    VHO_DSL_CACHE_REQUIRE(file && DSL_Builder_Set_PU_Source_Identity(pu, &identity), "source_identity");
    USRCPOS position; USRCPOS_clear(position);
    USRCPOS_filenum(position) = file; USRCPOS_linenum(position) = __LINE__;
    SRCPOS srcpos = USRCPOS_srcpos(position);
    Set_ST_Srcpos(St_Table[PU_Info_proc_sym(pu)], srcpos);
    DSL_BUILDER_SOURCE_POSITION formal_position = {};
    formal_position.file_id = file; formal_position.line = __LINE__;
    formal_position.column = 1; formal_position.statement_begin = 1;
    for (UINT32 i = 0; i < 2 + 2 * layers; ++i) {
        DSL_BUILDER_TENSOR_DESCRIPTOR descriptor = {};
        descriptor.type_core.kind = "tensor";
        descriptor.type_core.dtype = i == 1 ? "int64" : "float32";
        descriptor.type_core.rank = i == 1 ? 1 : 4;
        descriptor.type_core.logical_shape = i == 1 ? "[1]" :
            (version == 2 ? (i == 0 ? "[1,1,1,4]" : "[1,1,3,4]") : "[1,1,2,4]");
        TY_IDX ty = DSL_Builder_Intern_Tensor_Type("cache_test_tensor",
            MTYPE_To_TY(i == 1 ? MTYPE_I8 : MTYPE_F4), &descriptor);
        const char *names[] = {"activation", "position", "tensor_a", "tensor_b", "tensor_c", "tensor_d"};
        fixture->inputs[i] = DSL_Builder_Declare_PU_Formal(pu, names[i], i, ty, &formal_position);
        VHO_DSL_CACHE_REQUIRE(ty && fixture->inputs[i], "ordered_typed_formal");
    }
    WN_Set_Linenum(PU_Info_tree_ptr(pu), srcpos);
    DSL_Opcode_Register_Transformer_Domain();
    DSL_OPCODE_ID opcode = DSL_Opcode_Find(DSL_Domain_Find("transformer"), "transformer.attention", version);
    DSL_BUILDER_OPERATOR_ATTRIBUTE attrs[11] = {
        {"attr.execution_mode", version == 2 ? "single_token_decode" : "full_sequence"},
        {"attr.mask_mode", version == 2 ? "implicit_prefix_causal" : "causal"},
        {"attr.head_layout", "BHSD"}, {"attr.query_heads", "1"},
        {"attr.kv_heads", "1"}, {"attr.head_dim", "4"},
        {"attr.scale_mode", "inverse_sqrt_head_dim"}, {"attr.softmax_axis", "-1"},
        {"attr.softmax_accum_dtype", "float32"},
        {"attr.cache_mode", version == 2 ? "functional_append" : "none"},
        {"attr.cache_sequence_axis", "2"}
    };
    for (UINT32 layer = 0; layer < layers; ++layer) {
        UINT32 key = 2 + 2 * layer, value = key + 1;
        if (swapped && layer == 0) {
            if (layers == 1) { key = 3; value = 2; }
            else value = 5;
        }
        DSL_BUILDER_VALUE kids[] = {fixture->inputs[0], fixture->inputs[key], fixture->inputs[value]};
        char name[32]; snprintf(name, sizeof(name), "attention_%u", layer);
        DSL_BUILDER_VALUE attention = DSL_Builder_Create_Operator_With_Result(opcode, version, kids, 3,
            attrs, version == 2 ? 11 : 10, name, DSL_Builder_Get_Value_Type(fixture->inputs[0]));
        VHO_DSL_CACHE_REQUIRE(attention && DSL_Builder_Append_PU_Value(pu, attention), "native_attention");
        VHO_DSL_CACHE_REQUIRE(DSL_Builder_Set_Value_Source_Position(attention, &formal_position), "operation_source");
        if (layer == 0) fixture->attention = attention;
    }
    WN *ret = WN_CreateReturn(); WN_Set_Linenum(ret, srcpos);
    WN_INSERT_BlockLast(WN_func_body(PU_Info_tree_ptr(pu)), ret);
    for (UINT32 i = 0; i < 2 * layers; ++i) {
        fixture->states[i] = DSL_Builder_Declare_State_Object_With_Flags(pu,
            i == 0 ? "buffer_a" : i == 1 ? "buffer_b" : i == 2 ? "buffer_c" : "buffer_d", DSL_STATE_KIND_MUTABLE_BUFFER,
            version == 2 ? DSL_STATE_OBJECT_UNIQUE_OWNERSHIP : 0);
        VHO_DSL_CACHE_REQUIRE(fixture->states[i], "native_state");
        ST_IDX state = DSL_Builder_Get_State_Symbol(fixture->states[i]);
        Set_ST_Srcpos(St_Table[state], srcpos);
        ST_IDX value = DSL_Builder_Get_Value_Result_Symbol(fixture->inputs[2 + i]);
        DSL_CACHE_BINDING binding = {state, value, value, i / 2,
            i % 2 ? DSL_ENTRY_ROLE_VALUE_CACHE : DSL_ENTRY_ROLE_KEY_CACHE};
        fixture->bindings[i] = binding;
        DSL_CACHE_GRANT grant = {state, DSL_STATE_EFFECT_READ, DSL_CACHE_GRANTEE_ATTENTION};
        fixture->grants[i] = grant;
        grant.access = DSL_STATE_EFFECT_MODIFY; fixture->grants[2 * layers + i] = grant;
        if (version == 2) VHO_DSL_CACHE_REQUIRE(DSL_Builder_Add_State_Effect(fixture->attention,
            fixture->states[i], DSL_STATE_EFFECT_MODIFY), "legacy_modify_effect");
    }
    DSL_ENTRY_BINDING inputs[6], results[5];
    for (UINT32 i = 0; i < 2 + 2 * layers; ++i) {
        ST_IDX value = DSL_Builder_Get_Value_Result_Symbol(fixture->inputs[i]);
        DSL_ENTRY_BINDING binding = {value, value, i, i == 0 ? DSL_ENTRY_ROLE_ACTIVATION :
            i == 1 ? DSL_ENTRY_ROLE_POSITION : i % 2 == 0 ? DSL_ENTRY_ROLE_KEY_CACHE : DSL_ENTRY_ROLE_VALUE_CACHE};
        inputs[i] = binding;
    }
    ST_IDX activation = DSL_Builder_Get_Value_Result_Symbol(fixture->attention);
    DSL_ENTRY_BINDING result = {activation, activation, 0, DSL_ENTRY_ROLE_ACTIVATION}; results[0] = result;
    for (UINT32 i = 0; i < 2 * layers; ++i) { results[i + 1] = inputs[i + 2]; results[i + 1].ordinal = i + 1; }
    DSL_ENTRY_DECLARATION_REQUEST entry_request = {PU_Info_proc_sym(pu), DSL_ENTRY_DECLARATION_VERSION,
        layers == 1 ? DSL_ENTRY_PROFILE_DECODE_CALLEE : DSL_ENTRY_PROFILE_DECODE, (INT32)layers,
        inputs, 2 + 2 * layers, results, 1 + 2 * layers, srcpos};
    VHO_DSL_CACHE_REQUIRE(DSL_entry_declarations_attach(pu, &entry_request, stderr), "entry_roles");
    DSL_CACHE_DECLARATION_REQUEST request = {DSL_ENTRY_DECLARATION_VERSION, fixture->bindings, 2 * layers,
        fixture->grants, (version == 2 ? 4U : 2U) * layers, srcpos};
    fixture->request = request;
    return TRUE;
}

/* Snapshot a genuine image without consuming the live PU writer ownership. */
static BOOL
VHO_DSL_cache_test_image(PU_Info *pu, const char *directory, const char *stem)
{
    char path[4096];
    return snprintf(path, sizeof(path), "%s/%s.B", directory, stem) < sizeof(path) &&
        VHO_DSL_cache_test_snapshot(pu, path);
}

/* Check exact status and successful facts, and preserve poisoned output on
 * every refusal. Fresh real scratch storage never leaks a result across calls. */
static BOOL
VHO_DSL_cache_test_query(PU_Info *pu, DSL_INTERFACE_STATUS expected, UINT32 reads)
{
    PU_INFO_STORAGE storage("cache test result");
    VHO_DSL_CACHE_REQUIRE(storage.Begin(), "real_result_pool");
    VHO_DSL_CACHE_ACCESS_RESULT result, poison;
    memset(&poison, 0xa5, sizeof(poison)); result = poison;
    UINT32 locals = ST_Table_Size(CURRENT_SYMTAB), globals = ST_Table_Size(GLOBAL_SYMTAB), types = TY_Table_Size();
    DSL_INTERFACE_STATUS status = VHO_DSL_cache_access_check(pu, storage.Pool(), 100000, &result, stderr);
    VHO_DSL_CACHE_REQUIRE(locals == ST_Table_Size(CURRENT_SYMTAB) && globals == ST_Table_Size(GLOBAL_SYMTAB) &&
        types == TY_Table_Size(), "query_preserves_symbol_types");
    if (status != expected) fprintf(stderr, "CACHE status actual=%u expected=%u\n", status, expected);
    VHO_DSL_CACHE_REQUIRE(status == expected, "exact_query_disposition");
    if (status != DSL_INTERFACE_OK)
        VHO_DSL_CACHE_REQUIRE(memcmp(&result, &poison, sizeof(poison)) == 0, "refusal_preserves_output");
    else {
        VHO_DSL_CACHE_REQUIRE(result.owner == PU_Info_proc_sym(pu) && result.binding_count == 2 &&
            result.read_count == reads && result.effect_count == 0, "independent_access_census");
        VHO_DSL_CACHE_REQUIRE(result.bindings[0].input_value == result.bindings[0].result_value &&
            result.bindings[0].grantee_node && result.bindings[0].grantee_node == result.bindings[1].grantee_node,
            "actual_identity_grantee_join");
    }
    return TRUE;
}

/* Find only a fixture-owned private directive in the native entry block. */
static WN *
VHO_DSL_cache_test_directive(PU_Info *pu, INT32 id)
{
    for (WN *wn = WN_first(WN_func_pragmas(PU_Info_tree_ptr(pu))); wn; wn = WN_next(wn))
        if ((WN_operator(wn) == OPR_PRAGMA || WN_operator(wn) == OPR_XPRAGMA) && WN_pragma(wn) == id) return wn;
    return NULL;
}

/* Install an actual tensor return ABI and body transport. Four input TYLIST
 * entries preserve the existing formal contract; declaration kids are not uses. */
static void
VHO_DSL_cache_test_return(VHO_DSL_CACHE_FIXTURE &fixture)
{
    PU_Info *pu = fixture.pu; WN *entry = PU_Info_tree_ptr(pu), *body = WN_func_body(entry);
    WN *old = WN_EXTRACT_FromBlock(body, WN_last(body)); WN_DELETE_Tree(old);
    TY_IDX returned = DSL_Builder_Get_Value_Type(fixture.inputs[2]), prototype;
    TY &type = New_TY(prototype);
    TY_Init(type, 0, KIND_FUNCTION, MTYPE_UNKNOWN, Save_Str("cache_return"));
    Set_TY_align(prototype, 1); Set_TY_has_prototype(type);
    TYLIST_IDX first, next;
    Set_TYLIST_type(New_TYLIST(first), returned); Set_TY_tylist(type, first);
    for (UINT32 i = 0; i < 4; ++i) Set_TYLIST_type(New_TYLIST(next), DSL_Builder_Get_Value_Type(fixture.inputs[i]));
    Set_TYLIST_type(New_TYLIST(next), 0); Set_PU_prototype(PU_Info_pu(pu), prototype);
    WN *read = WN_CreateLdid(OPR_LDID, MTYPE_M, MTYPE_M, 0, fixture.bindings[0].input, returned);
    WN *ret = WN_CreateReturn_Val(OPR_RETURN_VAL, MTYPE_M, MTYPE_V, read);
    WN_Set_Linenum(ret, WN_Get_Linenum(entry)); WN_INSERT_BlockLast(body, ret);
}

/* Prove malformed requests fail before mutation, then audit independent reads,
 * effect-free sharing, lifetime changes, actual escapes and clone refusal. */
static BOOL
VHO_DSL_cache_test_readonly(VHO_DSL_CACHE_FIXTURE &fixture, const char *directory)
{
    PU_Info *pu = fixture.pu; WN *entry = PU_Info_tree_ptr(pu), *block = WN_func_pragmas(entry), *body = WN_func_body(entry);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "attachment.before"), "attachment_before");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_UNSUPPORTED, 0), "no_inferred_authority");
    UINT32 locals = ST_Table_Size(CURRENT_SYMTAB), globals = ST_Table_Size(GLOBAL_SYMTAB), types = TY_Table_Size();
    UINT32 states = DSL_Effect_Image_State_Object_Count(), effects = DSL_Effect_Image_State_Effect_Count();
    DSL_CACHE_DECLARATION_REQUEST bad = fixture.request; bad.version = 99;
    VHO_DSL_CACHE_REQUIRE(!DSL_cache_declarations_attach(pu, &bad, stderr), "unknown_request_version");
    bad = fixture.request; bad.binding_count = 1;
    VHO_DSL_CACHE_REQUIRE(!DSL_cache_declarations_attach(pu, &bad, stderr), "incomplete_slots");
    DSL_CACHE_BINDING saved = fixture.bindings[1]; fixture.bindings[1] = fixture.bindings[0];
    VHO_DSL_CACHE_REQUIRE(!DSL_cache_declarations_attach(pu, &fixture.request, stderr), "duplicate_owner_request"); fixture.bindings[1] = saved;
    DSL_CACHE_GRANT saved_grant = fixture.grants[1]; fixture.grants[1] = fixture.grants[0];
    VHO_DSL_CACHE_REQUIRE(!DSL_cache_declarations_attach(pu, &fixture.request, stderr), "duplicate_grant_request"); fixture.grants[1] = saved_grant;
    fixture.grants[1].grantee = (DSL_CACHE_GRANTEE_ROLE)99;
    VHO_DSL_CACHE_REQUIRE(!DSL_cache_declarations_attach(pu, &fixture.request, stderr), "unknown_grantee_request"); fixture.grants[1] = saved_grant;
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "attachment.refused"), "attachment_refused");
    VHO_DSL_CACHE_REQUIRE(DSL_cache_declarations_attach(pu, &fixture.request, stderr), "cache_attachment");
    VHO_DSL_CACHE_REQUIRE(!DSL_cache_declarations_attach(pu, &fixture.request, stderr), "no_second_attachment");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "attachment.after"), "attachment_after");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "readonly.before"), "readonly_before");
    VHO_DSL_CACHE_REQUIRE(DSL_Gatekeeper_Verify_PU(pu, stderr, NULL), "gatekeeper_separates_entry_references");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_OK, 2), "readonly_without_unique_or_noalias");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "readonly.after"), "readonly_after");
    DSL_CACHE_DECLARATION records[2], poison[2]; memset(poison, 0xa5, sizeof(poison)); memcpy(records, poison, sizeof(records));
    UINT32 count = 77;
    VHO_DSL_CACHE_REQUIRE(!DSL_cache_declarations_read(pu, records, 1, &count, stderr) && count == 77 &&
        memcmp(records, poison, sizeof(records)) == 0, "capacity_refusal_atomic");
    VHO_DSL_CACHE_REQUIRE(DSL_cache_declarations_read(pu, records, 2, &count, stderr) && count == 2 &&
        records[0].binding.role == DSL_ENTRY_ROLE_KEY_CACHE && records[1].binding.role == DSL_ENTRY_ROLE_VALUE_CACHE,
        "ordered_native_bindings");
    WN *grant = VHO_DSL_cache_test_directive(pu, WN_PRAGMA_DSL_CACHE_GRANT);
    WN *owner = VHO_DSL_cache_test_directive(pu, WN_PRAGMA_DSL_CACHE_OWNER);
    WN *reference = VHO_DSL_cache_test_directive(pu, WN_PRAGMA_DSL_CACHE_INPUT);
    VHO_DSL_CACHE_REQUIRE(grant && owner && reference, "native_cache_directives");
    {
        VHO_DSL_ENTRY_GUARD guard;
        VHO_DSL_CACHE_REQUIRE(guard.Capture(pu, stderr) == DSL_INTERFACE_OK, "cache_obligations_captured");
        WN_pragma_arg2(grant) = DSL_CACHE_GRANTEE_RESULT;
        FILE *diagnostic = tmpfile();
        VHO_DSL_CACHE_REQUIRE(diagnostic, "diagnostic_stream");
        DSL_INTERFACE_STATUS changed = guard.Revalidate(pu, diagnostic);
        rewind(diagnostic); char text[2048] = {}; fread(text, 1, sizeof(text) - 1, diagnostic); fclose(diagnostic);
        VHO_DSL_CACHE_REQUIRE(changed == DSL_INTERFACE_MISMATCH && strstr(text, "cache state/value/type/grant changed"),
            "grant_lifetime_checked_independently");
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_MISMATCH, 0), "wrong_role_is_not_permission");
        WN_pragma_arg2(grant) = DSL_CACHE_GRANTEE_ATTENTION;
        WN_EXTRACT_FromBlock(block, grant);
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "denied.before"), "denied_before");
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_MISMATCH, 0), "missing_read_grant");
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "denied.after"), "denied_after");
        WN_INSERT_BlockLast(block, grant);
        WN *saved_cache = WN_CreateBlock();
        for (WN *wn = WN_first(block), *next; wn != NULL; wn = next) {
            next = WN_next(wn);
            if ((WN_operator(wn) == OPR_PRAGMA || WN_operator(wn) == OPR_XPRAGMA) &&
                WN_pragma(wn) >= WN_PRAGMA_DSL_CACHE_OWNER && WN_pragma(wn) <= WN_PRAGMA_DSL_CACHE_GRANT)
                WN_INSERT_BlockLast(saved_cache, WN_EXTRACT_FromBlock(block, wn));
        }
        diagnostic = tmpfile(); VHO_DSL_CACHE_REQUIRE(diagnostic, "removed_obligations_stream");
        changed = guard.Revalidate(pu, diagnostic); rewind(diagnostic); memset(text, 0, sizeof(text));
        fread(text, 1, sizeof(text) - 1, diagnostic); fclose(diagnostic);
        VHO_DSL_CACHE_REQUIRE(changed == DSL_INTERFACE_MISMATCH && strstr(text, "cache ownership/grant obligations disappeared"),
            "removed_cache_obligations_never_downgrade");
        WN_INSERT_BlockLast(block, saved_cache);
        VHO_DSL_CACHE_REQUIRE(guard.Revalidate(pu, stderr) != DSL_INTERFACE_OK, "readonly_component_does_not_admit_decoder");
    }
    ST_IDX state = WN_st_idx(owner); WN_st_idx(owner) = PU_Info_proc_sym(pu);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "foreign_owner_state");
    WN_st_idx(owner) = state;
    ST_IDX granted = WN_st_idx(grant); WN_st_idx(grant) = fixture.bindings[0].input;
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "orphan_grant");
    WN_st_idx(grant) = granted;
    TY_IDX reference_ty = WN_ty(WN_kid0(reference)); WN_set_ty(WN_kid0(reference), MTYPE_To_TY(MTYPE_U8));
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "state_type_cannot_substitute_tensor_type");
    WN_set_ty(WN_kid0(reference), reference_ty);
    WN *profile = VHO_DSL_cache_test_directive(pu, WN_PRAGMA_DSL_ENTRY_PROFILE);
    WN_pragma_arg1(profile) = 99;
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "unknown_mapped_schema");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "malformed.schema"), "mapped_malformed_schema");
    WN_pragma_arg1(profile) = DSL_ENTRY_DECLARATION_VERSION;
    WN_pragma_arg1(owner) = 1;
    VHO_DSL_CACHE_REQUIRE(!DSL_Gatekeeper_Verify_PU(pu, stderr, NULL), "gatekeeper_rejects_malformed_entry_references");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "bad_owner_layer");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "malformed.layer"), "mapped_malformed_layer");
    WN_pragma_arg1(owner) = 0;
    WN *duplicate = WN_COPY_Tree(grant); WN_INSERT_BlockLast(block, duplicate);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "duplicate_native_grant");
    WN_EXTRACT_FromBlock(block, duplicate); WN_DELETE_Tree(duplicate);
    WN_EXTRACT_FromBlock(block, reference); WN_INSERT_BlockFirst(body, reference);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "displaced_reference");
    WN_EXTRACT_FromBlock(body, reference); WN_INSERT_BlockLast(block, reference);
    WN_pragma_arg2(grant) = 99;
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "unknown_native_grantee");
    WN_pragma_arg2(grant) = DSL_CACHE_GRANTEE_ATTENTION;
    WN *note = WN_CreateComment("transformer.decode layer 99 grants all"); WN_Set_Linenum(note, WN_Get_Linenum(entry));
    WN_INSERT_BlockFirst(body, note);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_OK, 2), "comments_cannot_grant");
    WN_EXTRACT_FromBlock(body, note); WN_DELETE_Tree(note);
    ST *extra = New_ST(CURRENT_SYMTAB);
    ST_Init(extra, Save_Str("ungranted_copy"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, ST_type(St_Table[fixture.bindings[0].input]));
    Set_ST_Srcpos(*extra, WN_Get_Linenum(entry));
    TY_IDX ty = ST_type(*extra);
    WN *read = WN_CreateLdid(OPR_LDID, MTYPE_M, MTYPE_M, 0, fixture.bindings[0].input, ty);
    WN *copy = WN_CreateStid(OPR_STID, MTYPE_V, MTYPE_M, 0, ST_st_idx(*extra), ty, read);
    WN_Set_Linenum(copy, WN_Get_Linenum(entry)); WN_INSERT_BlockBefore(body, WN_last(body), copy);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_MISMATCH, 0), "second_consumer_needs_own_grant");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "extra.use"), "mapped_extra_use");
    WN_EXTRACT_FromBlock(body, copy); WN_DELETE_Tree(copy);
    WN *branch = WN_CreateIf(WN_CreateIntconst(OPC_I4INTCONST, 1), WN_CreateBlock(), WN_CreateBlock());
    WN_Set_Linenum(branch, WN_Get_Linenum(entry)); WN_INSERT_BlockFirst(body, branch);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_UNSUPPORTED, 0), "cfg_proof_unavailable");
    WN_EXTRACT_FromBlock(body, branch); WN_DELETE_Tree(branch);
    UINT32 address_types = TY_Table_Size();
    WN *address = WN_CreateLda(OPR_LDA, Pointer_Mtype, MTYPE_V, 0,
        Make_Pointer_Type(ST_type(St_Table[fixture.bindings[0].input])), fixture.bindings[0].input, 0);
    WN *escape = WN_CreateEval(address); WN_Set_Linenum(escape, WN_Get_Linenum(entry));
    WN_INSERT_BlockBefore(body, WN_last(body), escape);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_UNSUPPORTED, 0), "address_alias_proof_unavailable");
    WN_EXTRACT_FromBlock(body, escape); WN_DELETE_Tree(escape);
    UINT32 address_type_additions = TY_Table_Size() - address_types;
    WN_MAP_TAB *map = Current_Map_Tab; Current_Map_Tab = NULL;
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_INVALID, 0), "foreign_map"); Current_Map_Tab = map;
    PU_INFO_STORAGE clones("cache clone refusal"); VHO_DSL_CACHE_REQUIRE(clones.Begin(), "clone_pool");
    PU_Info *clone = NULL; UINT32 cloned = 0; DSL_PU_CLONE_VALUE_PAIR pairs[32];
    UINT32 clone_locals = ST_Table_Size(CURRENT_SYMTAB), clone_globals = ST_Table_Size(GLOBAL_SYMTAB), clone_types = TY_Table_Size();
    VHO_DSL_CACHE_REQUIRE(!DSL_PU_Transaction_Clone_Active(clones, pu, "no_state_clone", pairs, 32, &cloned, &clone, stderr) &&
        clone == NULL && cloned == 0 && clone_locals == ST_Table_Size(CURRENT_SYMTAB) &&
        clone_globals == ST_Table_Size(GLOBAL_SYMTAB) && clone_types == TY_Table_Size(), "state_clone_refuses_before_allocation");
    for (UINT32 i = 0; i < 32; ++i)
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_OK, 2), "repeat_fresh_pool");
    /* A test-only copy ST and WN_CreateComment name ST are intentional. */
    fprintf(stderr, "CACHE TABLES before=%u,%u,%u,%u,%u after=%u,%u,%u,%u,%u\n", locals, globals, types, states, effects, ST_Table_Size(CURRENT_SYMTAB), ST_Table_Size(GLOBAL_SYMTAB), TY_Table_Size(), DSL_Effect_Image_State_Object_Count(), DSL_Effect_Image_State_Effect_Count());
    VHO_DSL_CACHE_REQUIRE(locals + 2 == ST_Table_Size(CURRENT_SYMTAB) && globals == ST_Table_Size(GLOBAL_SYMTAB) &&
        types + address_type_additions == TY_Table_Size() && states == DSL_Effect_Image_State_Object_Count() &&
        effects == DSL_Effect_Image_State_Effect_Count(), "services_preserve_tables");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "stress.after"), "stress_after");
    VHO_DSL_cache_test_return(fixture);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_MISMATCH, 0), "attention_grant_does_not_authorize_return");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "return.denied"), "mapped_return_denied");
    WN *result_grant = WN_CreatePragma(WN_PRAGMA_DSL_CACHE_GRANT, fixture.bindings[0].state,
        DSL_STATE_EFFECT_READ, DSL_CACHE_GRANTEE_RESULT);
    WN_Set_Linenum(result_grant, WN_Get_Linenum(entry)); WN_INSERT_BlockLast(block, result_grant);
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_OK, 3), "actual_return_requires_separate_grant");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "return.allowed"), "mapped_return_allowed");
    WN *output = VHO_DSL_cache_test_directive(pu, WN_PRAGMA_DSL_CACHE_RESULT);
    WN *entry_output = NULL;
    for (WN *wn = WN_first(block); wn; wn = WN_next(wn))
        if (WN_operator(wn) == OPR_XPRAGMA && WN_pragma(wn) == WN_PRAGMA_DSL_ENTRY_RESULT_VALUE &&
            WN_st_idx(wn) == fixture.bindings[0].result) entry_output = wn;
    VHO_DSL_CACHE_REQUIRE(entry_output, "entry_result_reference");
    ST_IDX prior = WN_st_idx(WN_kid0(output));
    ST_IDX distinct = DSL_Builder_Get_Value_Result_Symbol(fixture.attention);
    WN_st_idx(WN_kid0(output)) = distinct; WN_st_idx(WN_kid0(entry_output)) = distinct;
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, DSL_INTERFACE_UNSUPPORTED, 0), "new_result_is_not_append_proof");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(pu, directory, "result.unproved"), "mapped_result_unproved");
    WN_st_idx(WN_kid0(output)) = prior; WN_st_idx(WN_kid0(entry_output)) = prior;
    VHO_DSL_CACHE_ACCESS_RESULT untouched, poison_result; memset(&poison_result, 0xa5, sizeof(poison_result)); untouched = poison_result;
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_access_check(pu, Malloc_Mem_Pool, 1000, &untouched, stderr) == DSL_INTERFACE_INVALID &&
        memcmp(&untouched, &poison_result, sizeof(untouched)) == 0, "malloc_sentinel_is_not_an_arena");
    PU_INFO_STORAGE budget("cache budget test"); VHO_DSL_CACHE_REQUIRE(budget.Begin(), "budget_pool");
    VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_access_check(pu, budget.Pool(), 1, &untouched, stderr) == DSL_INTERFACE_UNSUPPORTED &&
        memcmp(&untouched, &poison_result, sizeof(untouched)) == 0, "bounded_query_no_partial_result");
    return TRUE;
}

/* Reopen real image rows in a separate process, with explicit caller-owned
 * PU selection and pool lifetimes. Never obtain permission from serialized effects. */
static BOOL
VHO_DSL_cache_test_read(const char *path, DSL_INTERFACE_STATUS expected, UINT32 reads)
{
    VHO_DSL_CACHE_REQUIRE(Open_Input_Info(const_cast<char *>(path)) != NULL, "mapped_open");
    Initialize_Symbol_Tables(FALSE); New_Scope(GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);
    PU_Info *program = Read_Global_Info(NULL);
    VHO_DSL_CACHE_REQUIRE(program, "mapped_globals"); Initialize_Special_Global_Symbols();
    WN_Mem_Push(); MEM_POOL_Push(MEM_pu_nz_pool_ptr); MEM_POOL_Push(MEM_pu_pool_ptr);
    VHO_DSL_CACHE_REQUIRE(DSL_PU_Transaction_Load_Mapped_Program(program, MEM_pu_nz_pool_ptr, stderr), "mapped_locals");
    UINT32 count = 0;
    for (PU_Info *pu = program; pu; pu = PU_Info_next(pu)) {
        VHO_DSL_cache_test_select(pu);
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(pu, expected, reads), "mapped_cache_status");
        ++count;
    }
    VHO_DSL_CACHE_REQUIRE(count, "mapped_census");
    for (PU_Info *pu = program; pu; pu = PU_Info_next(pu)) DSL_Region_Discard_PU_Store(pu);
    MEM_POOL_Pop(MEM_pu_pool_ptr); MEM_POOL_Pop(MEM_pu_nz_pool_ptr); WN_Mem_Pop();
    return TRUE;
}

/* Exercise separate builder lifetimes so state/value IDs cannot survive turnover. */
static BOOL
VHO_DSL_cache_test_produce(const char *directory)
{
    VHO_DSL_CACHE_REQUIRE(DSL_Builder_Begin_Program(), "program_begin");
    VHO_DSL_CACHE_FIXTURE fixture;
    BOOL passed = VHO_DSL_cache_test_build(&fixture, 1, FALSE) && VHO_DSL_cache_test_readonly(fixture, directory);
    DSL_Builder_Abort_Program(); if (!passed) return FALSE;
    for (UINT32 variant = 0; variant < 6; ++variant) {
        VHO_DSL_CACHE_REQUIRE(DSL_Builder_Begin_Program(), "turnover_program");
        BOOL legacy = variant == 1 || variant == 2 || variant == 5;
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_build(&fixture, legacy ? 2 : 1, variant == 0 || variant == 4, (variant == 3 || variant == 4) ? 2 : 1), "turnover_fixture");
        if (variant == 5) {
            DSL_BUILDER_STATE extra = DSL_Builder_Declare_State_Object(fixture.pu, "unbound_buffer", DSL_STATE_KIND_MUTABLE_BUFFER);
            VHO_DSL_CACHE_REQUIRE(extra && DSL_Builder_Add_State_Effect(fixture.attention, extra, DSL_STATE_EFFECT_MODIFY),
                "unbound_effect_fixture");
            Set_ST_Srcpos(St_Table[DSL_Builder_Get_State_Symbol(extra)], WN_Get_Linenum(PU_Info_tree_ptr(fixture.pu)));
        }
        if (variant == 2) fixture.request.grant_count = 2;
        VHO_DSL_CACHE_REQUIRE(DSL_cache_declarations_attach(fixture.pu, &fixture.request, stderr), "turnover_attachment");
        const char *stem = legacy ? (variant == 2 ? "legacy.denied" : variant == 5 ? "legacy.unbound" : "legacy.before") : variant == 0 ? "swapped" : variant == 3 ? "multilayer" : "crosslayer";
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(fixture.pu, directory, stem), "turnover_before");
        VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_query(fixture.pu, (variant == 1 || variant == 3) ? DSL_INTERFACE_UNSUPPORTED : DSL_INTERFACE_MISMATCH, 0),
            "legacy_never_reinterpreted_or_effect_authorized");
        if (variant == 1) VHO_DSL_CACHE_REQUIRE(VHO_DSL_cache_test_image(fixture.pu, directory, "legacy.after"), "legacy_after");
        DSL_Builder_Abort_Program();
    }
    return TRUE;
}

/* Native/mapped modes share real target configuration; no GPU or timing claim. */
int
main(int argc, char **argv)
{
    if (argc < 3) return 2;
    BOOL producer = strcmp(argv[1], "produce") == 0;
    VHO_DSL_cache_test_context(producer); setvbuf(stdout, NULL, _IOLBF, 0);
    BOOL passed = producer ? VHO_DSL_cache_test_produce(argv[2]) :
        (argc == 5 && strcmp(argv[1], "read") == 0 && VHO_DSL_cache_test_read(argv[2], (DSL_INTERFACE_STATUS)atoi(argv[3]), atoi(argv[4])));
    if (!passed) return 1;
    puts("CACHE ALL PASS"); return 0;
}
