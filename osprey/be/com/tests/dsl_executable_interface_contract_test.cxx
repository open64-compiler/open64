/* Copyright (C) 2026 Open64 Project */

/* Same-PU executable derivation and legacy comparison through real WHIRL.
 * Query-only before/after images, actual result ABI, native/mapped clones and
 * malformed/unsupported proofs exercise production services.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-B.md. */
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
#include "dsl_domain.h"
#include "dsl_region_internal.h"
#include "../../../common/ir_image/dsl_image_service.h"
#include "dsl_ir_rewrite.h"
#include "dsl_runtime_interface.h"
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
DSL_if_test_context(BOOL producer)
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
DSL_if_test_select(PU_Info *pu)
{
    Current_scope = PU_lexical_level(PU_Info_pu(pu));
    Restore_Local_Symtab(pu);
    Current_pu = &PU_Info_pu(pu);
    Current_PU_Info = pu;
    Current_Map_Tab = PU_Info_maptab(pu);
}

/* Build an admitted managed tensor formal plus a native RETURN, with real
 * source identity/positions for independent -src reopening. An empty native
 * PU alone is not an admitted logical-value clone input. */
static PU_Info *
DSL_if_test_pu(const char *name, DSL_BUILDER_VALUE *input)
{
    PU_Info *pu = DSL_Builder_Create_Minimal_PU(name);
    if (pu == NULL)
        return NULL;
    UINT32 file = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_PU_SOURCE_IDENTITY identity = {};
    identity.canonical_definition_name = name;
    identity.defining_module = "dsl.executable.interface.contract";
    identity.defining_file = __FILE__;
    identity.defining_line = __LINE__;
    if (file == 0 || !DSL_Builder_Set_PU_Source_Identity(pu, &identity))
        return NULL;
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor = {};
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[2]";
    TY_IDX tensor_ty = DSL_Builder_Intern_Tensor_Type
        ("entry_tensor", MTYPE_To_TY(MTYPE_F4), &descriptor);
    DSL_BUILDER_SOURCE_POSITION formal_position = {};
    formal_position.file_id = file;
    formal_position.line = __LINE__;
    formal_position.column = 1;
    formal_position.statement_begin = 1;
    DSL_BUILDER_VALUE formal = DSL_Builder_Declare_PU_Formal
        (pu, "input", 0, tensor_ty, &formal_position);
    if (tensor_ty == TY_IDX_ZERO || formal == NULL)
        return NULL;
    if (input != NULL)
        *input = formal;
    USRCPOS position;
    USRCPOS_clear(position);
    USRCPOS_filenum(position) = file;
    USRCPOS_linenum(position) = __LINE__;
    WN *entry = PU_Info_tree_ptr(pu);
    WN_Set_Linenum(entry, USRCPOS_srcpos(position));
    Set_ST_Srcpos(St_Table[PU_Info_proc_sym(pu)], USRCPOS_srcpos(position));
    WN *statement = WN_CreateReturn();
    WN_Set_Linenum(statement, USRCPOS_srcpos(position));
    WN_INSERT_BlockLast(WN_func_body(entry), statement);
    return pu;
}

/* Write real PUs with no-replace publication. This deliberately consumes the
 * original PU_Info writer state, so later cleanup must use owner records. */
static BOOL
DSL_if_test_write(PU_Info *program, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    Irb_File_Name = temporary;
    if (Open_Output_Info(Irb_File_Name) == NULL)
        return FALSE;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        DSL_if_test_select(pu);
        Write_PU_Info(pu);
    }
    Write_Global_Info(program);
    Close_Output_Info();
    return link(temporary, path) == 0 && unlink(temporary) == 0;
}

/* Capture the before boundary in a child, preserving parent native state.
 * The after boundary below is written in the parent before actual release. */
static BOOL
DSL_if_test_snapshot(PU_Info *program, const char *path)
{
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0)
        _exit(DSL_if_test_write(program, path) ? 0 : 1);
    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    return waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0;
}



#define DSL_IF_TEST_REQUIRE(condition, reason) \
    do { if (!(condition)) { fprintf(stderr, "INTERFACE FAIL %s\n", reason); return FALSE; } \
         printf("INTERFACE PASS %s\n", reason); } while (0)

/* Create a source-positioned typed local in the fixture's already active PU. */
static ST_IDX
DSL_if_test_local(const char *name, TY_IDX ty, SRCPOS position)
{
    ST *st = New_ST(CURRENT_SYMTAB);
    ST_Init(st, Save_Str(name), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, ty);
    Set_ST_Srcpos(*st, position);
    return ST_st_idx(*st);
}

/* Construct a fresh direct read; never share an executable/declaration kid. */
static WN *
DSL_if_test_load(ST_IDX st)
{
    TYPE_ID mtype = TY_mtype(ST_type(St_Table[st]));
    return WN_CreateLdid(OPR_LDID, Mtype_comparison(mtype), mtype, 0, st,
                          ST_type(St_Table[st]));
}

/* Construct one typed direct definition with a real source witness. */
static WN *
DSL_if_test_store(ST_IDX st, WN *value, SRCPOS position)
{
    TY_IDX ty = ST_type(St_Table[st]);
    WN *store = WN_CreateStid(OPR_STID, MTYPE_V, TY_mtype(ty), 0, st, ty, value);
    WN_Set_Linenum(store, position);
    return store;
}

/* Verify a refused derivation leaves caller output, selected context and all
 * native symbol/type counts unchanged. Facts are deliberately poisoned first. */
static BOOL
DSL_if_test_refusal(PU_Info *pu, const WN *boundary, MEM_POOL *pool,
                     DSL_INTERFACE_STATUS expected, UINT32 budget)
{
    DSL_EXECUTABLE_INTERFACE facts, before;
    memset(&facts, 0xa5, sizeof(facts)); before = facts;
    PU_Info *current = Current_PU_Info;
    WN_MAP_TAB *map = Current_Map_Tab;
    PU *current_pu = Current_pu;
    SYMTAB_IDX scope = CURRENT_SYMTAB;
    UINT32 globals = ST_Table_Size(GLOBAL_SYMTAB), locals = ST_Table_Size(CURRENT_SYMTAB);
    UINT32 types = TY_Table_Size();
    return DSL_executable_interface_derive(pu, boundary, pool, budget, &facts, stderr) == expected &&
        memcmp(&facts, &before, sizeof(facts)) == 0 && Current_PU_Info == current &&
        Current_Map_Tab == map && Current_pu == current_pu && CURRENT_SYMTAB == scope &&
        globals == ST_Table_Size(GLOBAL_SYMTAB) && locals == ST_Table_Size(scope) &&
        types == TY_Table_Size();
}

/* Record human-readable derived facts with both physical and logical identity. */
static void
DSL_if_test_print(const char *label, const DSL_EXECUTABLE_INTERFACE &facts)
{
    printf("INTERFACE FACTS %s owner=%u inputs=%u results=%u escapes=%u\n",
        label, (UINT32)facts.owner, facts.input_count, facts.result_count, facts.escape_count);
    const DSL_INTERFACE_FACT *arrays[3] = {facts.inputs, facts.results, facts.escapes};
    UINT32 counts[3] = {facts.input_count, facts.result_count, facts.escape_count};
    for (UINT32 kind = 0; kind < 3; ++kind)
        for (UINT32 i = 0; i < counts[kind]; ++i) {
            const DSL_INTERFACE_FACT &fact = arrays[kind][i];
            printf("INTERFACE ROW %u ordinal=%u st=%u physical=%u channel=%u ty=%u flags=0x%x source_ordinal=%u\n",
                kind, fact.ordinal, (UINT32)fact.st, (UINT32)fact.physical_st,
                (UINT32)fact.interface_st, (UINT32)fact.ty, fact.flags, fact.source_ordinal);
        }
}

/* Write genuine paired mapped checkpoints immediately around the query. Both
 * writers are child-isolated so the read-only query sees the same live PU. */
static BOOL
DSL_if_test_pair(PU_Info *pu, WN *region, MEM_POOL *pool,
                  const char *directory, const char *stem)
{
    char before[4096], after[4096];
    DSL_IF_TEST_REQUIRE(snprintf(before, sizeof(before), "%s/%s.before.B", directory, stem) < sizeof(before) &&
        snprintf(after, sizeof(after), "%s/%s.after.B", directory, stem) < sizeof(after), "paired_paths");
    DSL_IF_TEST_REQUIRE(DSL_if_test_snapshot(pu, before), "paired_before");
    DSL_EXECUTABLE_INTERFACE facts;
    DSL_INTERFACE_STATUS status = region != NULL ?
        DSL_executable_interface_compare_legacy(pu, region, pool, 100000, &facts, stderr) :
        DSL_executable_interface_derive(pu, WN_func_body(PU_Info_tree_ptr(pu)), pool, 100000, &facts, stderr);
    DSL_IF_TEST_REQUIRE(status == DSL_INTERFACE_OK, "paired_analysis");
    DSL_if_test_print(stem, facts);
    DSL_IF_TEST_REQUIRE(DSL_if_test_snapshot(pu, after), "paired_after");
    return TRUE;
}

/* Create a fixed native function type without sharing or mutating an old TY.
 * The fixture caller supplies the result and single input ABI types. */
static TY_IDX
DSL_if_test_function_type(TY_IDX result, TY_IDX argument)
{
    TY_IDX prototype;
    TY &type = New_TY(prototype);
    TY_Init(type, 0, KIND_FUNCTION, MTYPE_UNKNOWN, Save_Str("interface_test_function"));
    Set_TY_align(prototype, 1); Set_TY_has_prototype(type);
    TYLIST_IDX first, next;
    Set_TYLIST_type(New_TYLIST(first), result); Set_TY_tylist(type, first);
    Set_TYLIST_type(New_TYLIST(next), argument); Set_TYLIST_type(New_TYLIST(next), 0);
    return prototype;
}

/* Build a native, exactly typed external scalar call, without foreign-PU
 * traversal. The scalar actual leaves the selected boundary by value. */
static WN *
DSL_if_test_call(ST_IDX value, SRCPOS position)
{
    TY_IDX prototype = DSL_if_test_function_type(MTYPE_To_TY(MTYPE_V), ST_type(St_Table[value]));
    PU_IDX index;
    PU &pu = New_PU(index);
    PU_Init(pu, prototype, CURRENT_SYMTAB);
    ST *callee = New_ST(GLOBAL_SYMTAB);
    ST_Init(callee, Save_Str("scalar_sink"), CLASS_FUNC, SCLASS_EXTERN, EXPORT_PREEMPTIBLE, index);
    Set_ST_Srcpos(*callee, position);
    WN *call = WN_Create(OPR_CALL, MTYPE_V, MTYPE_V, 1);
    WN_st_idx(call) = ST_st_idx(*callee);
    WN_kid0(call) = WN_CreateParm(MTYPE_I4, DSL_if_test_load(value), ST_type(St_Table[value]), WN_PARM_BY_VALUE);
    WN_Set_Linenum(call, position);
    return call;
}

/* An earlier definition is the live-out even when the last definition is dead.
 * Old rows, entry declarations and misleading comments cannot seed the proof. */
static BOOL
DSL_if_test_basic(MEM_POOL *pool, const char *directory)
{
    DSL_IF_TEST_REQUIRE(DSL_Builder_Begin_Program(), "basic_begin");
    DSL_BUILDER_VALUE input;
    PU_Info *pu = DSL_if_test_pu("interface_basic", &input);
    DSL_IF_TEST_REQUIRE(pu != NULL, "basic_pu");
    WN *entry = PU_Info_tree_ptr(pu), *body = WN_func_body(entry);
    WN *ret = WN_last(body);
    WN_EXTRACT_FromBlock(body, ret);
    SRCPOS position = WN_Get_Linenum(entry);
    ST_IDX x = DSL_Builder_Get_Value_Result_Symbol(input);
    TY_IDX ty = ST_type(St_Table[x]);
    ST_IDX y = DSL_if_test_local("live_value", ty, position);
    ST_IDX dead = DSL_if_test_local("last_dead_value", ty, position);
    ST_IDX z = DSL_if_test_local("outside_consumer", ty, position);
    ST_IDX q = DSL_if_test_local("second_consumer", ty, position);
    ST_IDX pointer = DSL_if_test_local("address_sink", Make_Pointer_Type(ty), position);
    ST_IDX scalar = DSL_if_test_local("call_value", MTYPE_To_TY(MTYPE_I4), position);
    DSL_REGION handle = DSL_Region_Create(pu, NULL, "test.drr1b", 1);
    DSL_IF_TEST_REQUIRE(handle != NULL, "basic_region");
    WN *region = DSL_Region_WN(handle), *boundary = WN_region_body(region);
    WN *definition = DSL_if_test_store(y, DSL_if_test_load(x), position);
    DSL_IF_TEST_REQUIRE(DSL_Region_Append_Statement(handle, definition) &&
        DSL_Region_Append_Statement(handle, DSL_if_test_store(dead, DSL_if_test_load(x), position)) &&
        DSL_Region_Append_To_PU(handle) && DSL_Region_Declare_Symbol(handle, x, DSL_REGION_VALUE_INPUT, 0, 0) &&
        DSL_Region_Declare_Symbol(handle, y, DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT, 1, 0), "basic_rows_nonzero_result");
    WN *outside = DSL_if_test_store(z, DSL_if_test_load(y), position);
    WN_INSERT_BlockLast(body, outside);
    WN_INSERT_BlockLast(body, ret);
    DSL_ENTRY_BINDING in = {x, x, 0, DSL_ENTRY_ROLE_ACTIVATION};
    DSL_ENTRY_BINDING out = {dead, dead, 0, DSL_ENTRY_ROLE_ACTIVATION};
    DSL_ENTRY_DECLARATION_REQUEST request = {PU_Info_proc_sym(pu), 1,
        DSL_ENTRY_PROFILE_PREFILL_CALLEE, 1, &in, 1, &out, 1, position};
    DSL_IF_TEST_REQUIRE(DSL_entry_declarations_attach(pu, &request, stderr), "unproved_entry_declarations");
    WN *misleading = WN_CreateComment("BEGIN result=last_dead_value; INPUT nonexistent; END");
    WN_Set_Linenum(misleading, position); WN_INSERT_BlockFirst(boundary, misleading);
    DSL_EXECUTABLE_INTERFACE facts;
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_compare_legacy(pu, region, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.input_count == 1 && facts.inputs[0].st == x && facts.result_count == 1 && facts.results[0].st == y &&
        facts.escape_count == 1 && (facts.escapes[0].flags & DSL_INTERFACE_OUTSIDE_USE), "earlier_live_result_not_last_store");
    WN_EXTRACT_FromBlock(boundary, misleading);
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_compare_legacy(pu, region, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.result_count == 1 && facts.results[0].st == y, "comment_independence");
    WN_INSERT_BlockFirst(boundary, misleading);
    DSL_IF_TEST_REQUIRE(DSL_Region_Redirect_Symbol(pu, x, dead), "redirect_legacy_input_only");
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, boundary, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.inputs[0].st == x && DSL_executable_interface_compare_legacy(pu, region, pool, 100000, &facts, stderr) == DSL_INTERFACE_MISMATCH,
        "legacy_rows_do_not_seed_inputs");
    DSL_IF_TEST_REQUIRE(DSL_Region_Redirect_Symbol(pu, dead, x) &&
        DSL_Region_Redirect_Symbol(pu, y, dead), "redirect_legacy_result_only");
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_compare_legacy(pu, region, pool, 100000, &facts, stderr) == DSL_INTERFACE_MISMATCH &&
        facts.results[0].st == y, "legacy_rows_do_not_seed_results");
    DSL_IF_TEST_REQUIRE(DSL_Region_Redirect_Symbol(pu, dead, y), "restore_legacy_rows");
    ST_IDX permission_value = DSL_if_test_local("permission_value", ty, position);
    DSL_REGION permission = DSL_Region_Create(pu, NULL, "test.permission", 1);
    WN *permission_wn = DSL_Region_WN(permission);
    DSL_IF_TEST_REQUIRE(permission != NULL && DSL_Region_Append_Statement(permission,
        DSL_if_test_store(permission_value, DSL_if_test_load(x), position)) &&
        DSL_Region_Declare_Symbol(permission, x, DSL_REGION_VALUE_INPUT, 0,
            DSL_REGION_INTERFACE_UNIQUE_OWNERSHIP), "legacy_permission_fixture");
    WN_INSERT_BlockBefore(body, ret, permission_wn);
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, WN_region_body(permission_wn), pool, 100000,
        &facts, stderr) == DSL_INTERFACE_OK && DSL_executable_interface_compare_legacy(pu, permission_wn,
        pool, 100000, &facts, stderr) == DSL_INTERFACE_UNSUPPORTED, "legacy_permission_not_proof");
    WN_EXTRACT_FromBlock(body, permission_wn);
    DSL_IF_TEST_REQUIRE(DSL_Region_Consume_WN(pu, permission_wn), "permission_fixture_retirement");
    WN_DELETE_Tree(permission_wn);
    WN *second = DSL_if_test_store(q, DSL_if_test_load(dead), position);
    WN_INSERT_BlockBefore(body, ret, second);
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_compare_legacy(pu, region, pool, 100000, &facts, stderr) == DSL_INTERFACE_MISMATCH &&
        facts.result_count == 2 && facts.results[1].st == dead, "omitted_second_consumer_detected");
    WN_EXTRACT_FromBlock(body, second); WN_DELETE_Tree(second);
    WN *address = DSL_if_test_store(pointer, WN_CreateLda(OPR_LDA, Pointer_Mtype, MTYPE_V, 0,
        ST_type(St_Table[pointer]), y, 0), position);
    WN_INSERT_BlockBefore(body, ret, address);
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, boundary, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        (facts.escapes[0].flags & DSL_INTERFACE_ADDRESS), "address_escape_detected");
    WN_EXTRACT_FromBlock(body, address); WN_DELETE_Tree(address);
    WN *scalar_definition = DSL_if_test_store(scalar, WN_CreateIntconst(OPC_I4INTCONST, 7), position);
    WN_INSERT_BlockLast(boundary, scalar_definition);
    WN *call = DSL_if_test_call(scalar, position); WN_INSERT_BlockBefore(body, ret, call);
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, boundary, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.result_count == 2 && (facts.escapes[1].flags & DSL_INTERFACE_CALL), "native_actual_escape");
    WN_Set_Parm_By_Reference(WN_kid0(call));
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_UNSUPPORTED, 100000), "call_alias_refusal_atomic");
    WN_EXTRACT_FromBlock(body, call); WN_DELETE_Tree(call);
    WN_EXTRACT_FromBlock(boundary, scalar_definition); WN_DELETE_Tree(scalar_definition);
    WN_EXTRACT_FromBlock(body, outside); WN_INSERT_BlockFirst(body, outside);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_INVALID, 100000), "definition_before_use_required");
    WN_EXTRACT_FromBlock(body, outside); WN_INSERT_BlockBefore(body, ret, outside);
    WN *duplicate = DSL_if_test_store(y, DSL_if_test_load(x), position);
    WN_INSERT_BlockBefore(body, ret, duplicate);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_UNSUPPORTED, 100000), "ambiguous_definition_refused");
    WN_EXTRACT_FromBlock(body, duplicate); WN_DELETE_Tree(duplicate);
    WN *load = WN_kid0(definition);
    WN_st_idx(load) = PU_Info_proc_sym(pu);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_INVALID, 100000), "foreign_symbol_refused");
    WN_st_idx(load) = x;
    WN_set_ty(load, MTYPE_To_TY(MTYPE_F8));
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_INVALID, 100000), "typed_load_required");
    WN_set_ty(load, ty);
    WN *branch = WN_CreateIf(WN_CreateIntconst(OPC_I4INTCONST, 1), WN_CreateBlock(), WN_CreateBlock());
    WN_INSERT_BlockBefore(body, ret, branch);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_UNSUPPORTED, 100000), "control_flow_not_guessed");
    WN_EXTRACT_FromBlock(body, branch); WN_DELETE_Tree(branch);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_UNSUPPORTED, 1), "bounded_traversal");
    WN *detached = WN_CreateBlock();
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, detached, pool, DSL_INTERFACE_INVALID, 100000), "detached_boundary_refused");
    WN_DELETE_Tree(detached);
    PU_Info *active = Current_PU_Info;
    Current_PU_Info = NULL;
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_INVALID, 100000), "inactive_owner_refused");
    Current_PU_Info = active;
    ST_IDX owner = PU_Info_proc_sym(pu);
    PU_Info_proc_sym(pu) = make_ST_IDX(ST_Table_Size(GLOBAL_SYMTAB), GLOBAL_SYMTAB);
    BOOL bad_owner = DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_INVALID, 100000);
    PU_Info_proc_sym(pu) = owner;
    DSL_IF_TEST_REQUIRE(bad_owner, "out_of_range_owner_refused");
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, Malloc_Mem_Pool, DSL_INTERFACE_INVALID, 100000), "real_owner_pool_required");
    WN *dead_definition = WN_last(boundary), *dead_read = WN_kid0(dead_definition);
    WN_kid0(dead_definition) = WN_kid0(definition);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_INVALID, 100000), "shared_executable_kid_refused");
    WN_kid0(dead_definition) = dead_read;
    DSL_REGION child = DSL_Region_Create(pu, handle, "test.nested", 1);
    DSL_IF_TEST_REQUIRE(child != NULL, "nested_region");
    WN_EXTRACT_FromBlock(boundary, definition); WN_EXTRACT_FromBlock(boundary, dead_definition);
    DSL_IF_TEST_REQUIRE(DSL_Region_Append_Statement(child, definition) && DSL_Region_Append_Statement(child, dead_definition) &&
        DSL_Region_Append_Child(handle, child) && DSL_Region_Declare_Symbol(child, x, DSL_REGION_VALUE_INPUT, 0, 0) &&
        DSL_Region_Declare_Symbol(child, y, DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT, 1, 0), "nested_rows");
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_compare_legacy(pu, DSL_Region_WN(child), pool, 100000,
        &facts, stderr) == DSL_INTERFACE_OK && DSL_executable_interface_compare_legacy(pu, region, pool, 100000,
        &facts, stderr) == DSL_INTERFACE_OK, "nested_same_pu_boundaries");
    WN *child_wn = DSL_Region_WN(child), *child_body = WN_region_body(child_wn);
    WN_EXTRACT_FromBlock(child_body, definition); WN_EXTRACT_FromBlock(child_body, dead_definition);
    WN_EXTRACT_FromBlock(boundary, child_wn);
    DSL_IF_TEST_REQUIRE(DSL_Region_Consume_WN(pu, child_wn), "nested_retirement");
    WN_DELETE_Tree(child_wn);
    WN_INSERT_BlockLast(boundary, definition); WN_INSERT_BlockLast(boundary, dead_definition);
    WN *unreachable = DSL_if_test_store(q, DSL_if_test_load(y), position);
    WN_INSERT_BlockLast(body, unreachable);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_UNSUPPORTED, 100000), "post_return_work_refused");
    WN_EXTRACT_FromBlock(body, unreachable); WN_DELETE_Tree(unreachable);
    WN *exits = WN_region_exits(region);
    WN *bad_exits = WN_CreateIntconst(OPC_I4INTCONST, 0);
    WN_region_exits(region) = bad_exits;
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, boundary, pool, DSL_INTERFACE_INVALID, 100000), "malformed_region_exits_refused");
    WN_region_exits(region) = exits; WN_DELETE_Tree(bad_exits);
    DSL_IF_TEST_REQUIRE(DSL_if_test_pair(pu, region, pool, directory, "basic"), "basic_no_mutation_pair");
    PU_INFO_STORAGE clones("executable interface native clone");
    DSL_IF_TEST_REQUIRE(clones.Begin(), "clone_frame");
    PU_Info *clone = NULL; UINT32 count = 0; DSL_PU_CLONE_VALUE_PAIR pairs[32];
    DSL_IF_TEST_REQUIRE(DSL_PU_Transaction_Clone_Active(clones, pu, "interface_basic_clone", pairs, 32,
        &count, &clone, stderr) && clone != NULL, "actual_native_clone");
    DSL_if_test_select(clone);
    WN *cloned_region = WN_first(WN_func_body(PU_Info_tree_ptr(clone)));
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_compare_legacy(clone, cloned_region, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.owner == PU_Info_proc_sym(clone), "clone_scope_and_rows");
    DSL_if_test_select(pu);
    char path[4096]; snprintf(path, sizeof(path), "%s/basic.clone.B", directory);
    DSL_IF_TEST_REQUIRE(DSL_if_test_snapshot(pu, path), "native_clone_image");
    clones.Release(); DSL_Builder_Abort_Program();
    return TRUE;
}

/* Prove an actual hidden-result store reaches RETURN; missing stores/returns
 * fail rather than accepting the existence of some unrelated STID. */
static BOOL
DSL_if_test_result(MEM_POOL *pool, const char *directory)
{
    DSL_IF_TEST_REQUIRE(DSL_Builder_Begin_Program(), "result_begin");
    DSL_BUILDER_VALUE input;
    PU_Info *pu = DSL_if_test_pu("interface_result", &input);
    DSL_IF_TEST_REQUIRE(pu != NULL, "result_pu");
    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    WN *old_return = WN_last(body); WN_EXTRACT_FromBlock(body, old_return); WN_DELETE_Tree(old_return);
    DSL_BUILDER_SOURCE_POSITION position = {}; position.file_id = 1; position.line = __LINE__; position.column = 1;
    DSL_BUILDER_VALUE output = DSL_Builder_Declare_PU_Result(pu, "output", 0,
        DSL_Builder_Get_Value_Type(input), DSL_PU_RESULT_TENSOR, &position);
    DSL_IF_TEST_REQUIRE(output != NULL && DSL_Builder_Return_PU_Values(pu, &input, 1), "real_hidden_result_abi");
    body = WN_func_body(PU_Info_tree_ptr(pu));
    DSL_EXECUTABLE_INTERFACE facts;
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, body, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.input_count == 1 && facts.result_count == 1 &&
        facts.results[0].st == DSL_Builder_Get_Value_Result_Symbol(input) &&
        facts.results[0].interface_st == DSL_Builder_Get_Value_Result_Symbol(output), "bound_result_not_last_store");
    WN *store = WN_first(body), *ret = WN_last(body);
    WN_EXTRACT_FromBlock(body, store);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, body, pool, DSL_INTERFACE_INVALID, 100000), "missing_result_store");
    WN_INSERT_BlockFirst(body, store);
    WN_EXTRACT_FromBlock(body, ret);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, body, pool, DSL_INTERFACE_INVALID, 100000), "missing_result_return");
    WN_INSERT_BlockLast(body, ret);
    ST_IDX post = DSL_if_test_local("post_publication", DSL_Builder_Get_Value_Type(input),
        WN_Get_Linenum(PU_Info_tree_ptr(pu)));
    WN *post_store = DSL_if_test_store(post, DSL_if_test_load(DSL_Builder_Get_Value_Result_Symbol(input)),
        WN_Get_Linenum(PU_Info_tree_ptr(pu)));
    WN_INSERT_BlockBefore(body, ret, post_store);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, body, pool, DSL_INTERFACE_UNSUPPORTED, 100000),
        "post_publication_alias_proof_required");
    WN_EXTRACT_FromBlock(body, post_store); WN_DELETE_Tree(post_store);
    DSL_IF_TEST_REQUIRE(DSL_if_test_pair(pu, NULL, pool, directory, "result"), "result_no_mutation_pair");
    DSL_Builder_Abort_Program();
    return TRUE;
}

/* A real RETURN_VAL uses the selected function prototype, not a guessed last
 * store. Reject an ABI mismatch and preserve an unchanged mapped pair. */
static BOOL
DSL_if_test_return_value(MEM_POOL *pool, const char *directory)
{
    DSL_IF_TEST_REQUIRE(DSL_Builder_Begin_Program(), "return_value_begin");
    DSL_BUILDER_VALUE input;
    PU_Info *pu = DSL_if_test_pu("interface_return_value", &input);
    DSL_IF_TEST_REQUIRE(pu != NULL, "return_value_pu");
    WN *body = WN_func_body(PU_Info_tree_ptr(pu)), *old = WN_last(body);
    WN_EXTRACT_FromBlock(body, old); WN_DELETE_Tree(old);
    TY_IDX ty = DSL_Builder_Get_Value_Type(input);
    Set_PU_prototype(PU_Info_pu(pu), DSL_if_test_function_type(ty, ty));
    WN *ret = WN_CreateReturn_Val(OPR_RETURN_VAL, MTYPE_M, MTYPE_V,
        DSL_if_test_load(DSL_Builder_Get_Value_Result_Symbol(input)));
    WN_Set_Linenum(ret, WN_Get_Linenum(PU_Info_tree_ptr(pu))); WN_INSERT_BlockLast(body, ret);
    DSL_EXECUTABLE_INTERFACE facts;
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, body, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.result_count == 1 && facts.results[0].st == DSL_Builder_Get_Value_Result_Symbol(input) &&
        (facts.results[0].flags & DSL_INTERFACE_RETURN), "explicit_return_value");
    WN_set_rtype(ret, MTYPE_F8);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, body, pool, DSL_INTERFACE_INVALID, 100000), "return_abi_type_required");
    WN_set_rtype(ret, MTYPE_M);
    DSL_IF_TEST_REQUIRE(DSL_if_test_pair(pu, NULL, pool, directory, "return_value"), "return_value_no_mutation_pair");
    DSL_Builder_Abort_Program();
    return TRUE;
}

/* Validate native model-input/operand joins and refuse a state-effect row
 * whose permission/value binding has not been established by DRR1-D. */
static BOOL
DSL_if_test_logical(MEM_POOL *pool, const char *directory)
{
    DSL_IF_TEST_REQUIRE(DSL_Builder_Begin_Program(), "logical_begin");
    DSL_Opcode_Register_Common_Substrate();
    DSL_BUILDER_VALUE unused;
    PU_Info *pu = DSL_if_test_pu("interface_logical", &unused);
    DSL_IF_TEST_REQUIRE(pu != NULL, "logical_pu");
    WN *body = WN_func_body(PU_Info_tree_ptr(pu)), *ret = WN_last(body);
    WN_EXTRACT_FromBlock(body, ret);
    DSL_BUILDER_VALUE input = DSL_Builder_Create_Model_Input("source_input", DSL_Builder_Get_Value_Type(unused), 7);
    DSL_OPCODE_ID id = DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2);
    DSL_BUILDER_VALUE value = DSL_Builder_Create_Operator_With_Result(id, 2, &input, 1, NULL, 0,
        "logical_relu", DSL_Builder_Get_Value_Type(unused));
    DSL_IF_TEST_REQUIRE(input != NULL && value != NULL && DSL_Builder_Append_PU_Value(pu, value), "actual_logical_materialization");
    DSL_BUILDER_VALUE constant = DSL_Builder_Create_Tensor_Constant("source_constant",
        DSL_Builder_Get_Value_Type(unused), "float32", 1, "[2]", "splat", "0");
    DSL_IF_TEST_REQUIRE(constant != NULL && DSL_Builder_Append_PU_Value(pu, constant), "constant_kind_preserved");
    WN_INSERT_BlockLast(body, ret);
    DSL_EXECUTABLE_INTERFACE facts;
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, body, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.input_count == 1 && facts.inputs[0].source_ordinal == 7 && facts.result_count == 0,
        "model_ordinal_without_fake_result");
    WN *definition = WN_next(WN_first(body));
    WN *operand = WN_kid0(WN_kid0(definition));
    ST_IDX saved_operand = WN_st_idx(operand);
    WN_st_idx(operand) = DSL_Builder_Get_Value_Result_Symbol(unused);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, body, pool, DSL_INTERFACE_INVALID, 100000), "logical_physical_operand_agreement");
    WN_st_idx(operand) = saved_operand;
    WN *semantic_note = DSL_WN_Create_Opcode_Comment_Projection(WN_kid0(definition));
    DSL_IF_TEST_REQUIRE(semantic_note != NULL, "legacy_semantic_carrier");
    WN_INSERT_BlockBefore(body, ret, semantic_note);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, body, pool, DSL_INTERFACE_UNSUPPORTED, 100000), "legacy_semantic_carrier_not_a_hint");
    WN_EXTRACT_FromBlock(body, semantic_note); WN_DELETE_Tree(semantic_note);
    DSL_IF_TEST_REQUIRE(DSL_if_test_pair(pu, NULL, pool, directory, "logical"), "logical_no_mutation_pair");
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor = {};
    descriptor.type_core.kind = "tensor"; descriptor.type_core.dtype = "int32";
    descriptor.type_core.rank = 1; descriptor.type_core.logical_shape = "[2]";
    TY_IDX state_ty = DSL_Builder_Intern_Tensor_Type("state_tensor", MTYPE_To_TY(MTYPE_I4), &descriptor);
    DSL_BUILDER_VALUE state_input = DSL_Builder_Create_Model_Input("state_input", state_ty, 8);
    DSL_BUILDER_VALUE kids[3] = {state_input, state_input, state_input};
    DSL_BUILDER_OPERATOR_ATTRIBUTE axis = {"attr.axis", "0"};
    DSL_BUILDER_VALUE scatter = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.scatter", 1), 1,
         kids, 3, &axis, 1, "stateful_value", state_ty);
    DSL_BUILDER_STATE state = DSL_Builder_Declare_State_Object(pu, "unbound_state", DSL_STATE_KIND_MUTABLE_BUFFER);
    WN_EXTRACT_FromBlock(body, ret);
    DSL_IF_TEST_REQUIRE(scatter != NULL && state != NULL &&
        DSL_Builder_Add_State_Effect(scatter, state, DSL_STATE_EFFECT_MODIFY) &&
        DSL_Builder_Append_PU_Value(pu, scatter), "actual_state_effect_materialization");
    WN_INSERT_BlockLast(body, ret);
    DSL_IF_TEST_REQUIRE(DSL_if_test_refusal(pu, body, pool, DSL_INTERFACE_UNSUPPORTED, 100000),
        "state_observation_not_authority");
    DSL_Builder_Abort_Program();
    return TRUE;
}

/* Reuse the production input-formal projector, then derive the physical handle
 * read as its explicit logical source identity, without inventing an alias fact. */
static BOOL
DSL_if_test_projection(MEM_POOL *pool, const char *directory)
{
    DSL_IF_TEST_REQUIRE(DSL_Builder_Begin_Program(), "projection_begin");
    DSL_BUILDER_VALUE input;
    PU_Info *pu = DSL_if_test_pu("interface_projection", &input);
    DSL_IF_TEST_REQUIRE(pu != NULL, "projection_pu");
    TY_IDX handle_ty = Make_Pointer_Type(MTYPE_To_TY(MTYPE_U1));
    DSL_RUNTIME_VALUE_PROJECTION_REQUEST request = {};
    request.owner_pu_st = PU_Info_proc_sym(pu);
    request.source_value_id = DSL_Builder_Get_Value_Image_Id(input);
    request.expected_source_st = DSL_Builder_Get_Value_Result_Symbol(input);
    request.expected_source_ty = DSL_Builder_Get_Value_Type(input);
    request.handle_ty = handle_ty; request.binding_kind = DSL_RUNTIME_BINDING_INPUT_FORMAL;
    request.formal_ordinal = 0;
    DSL_RUNTIME_INTERFACE_PLAN plan = {}; plan.values = &request; plan.value_count = 1;
    DSL_RUNTIME_INTERFACE_RESULT projected;
    DSL_IF_TEST_REQUIRE(DSL_Runtime_Interface_Apply_PU(pu, &plan, stderr, &projected), "production_runtime_projection");
    DSL_RUNTIME_VALUE_PROJECTION_RECORD row;
    DSL_IF_TEST_REQUIRE(DSL_Runtime_Interface_Image_Find_Value(PU_Info_proc_sym(pu),
        request.source_value_id, &row), "projection_row");
    WN *body = WN_func_body(PU_Info_tree_ptr(pu)), *ret = WN_last(body);
    ST_IDX sink = DSL_if_test_local("handle_sink", handle_ty, WN_Get_Linenum(PU_Info_tree_ptr(pu)));
    WN_INSERT_BlockBefore(body, ret, DSL_if_test_store(sink, DSL_if_test_load(row.handle_st),
        WN_Get_Linenum(PU_Info_tree_ptr(pu))));
    DSL_EXECUTABLE_INTERFACE facts;
    DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, body, pool, 100000, &facts, stderr) == DSL_INTERFACE_OK &&
        facts.input_count == 1 && facts.inputs[0].st == request.expected_source_st &&
        facts.inputs[0].physical_st == row.handle_st && facts.inputs[0].ty == request.expected_source_ty &&
        (facts.inputs[0].flags & DSL_INTERFACE_PROJECTED), "physical_handle_logical_identity");
    DSL_IF_TEST_REQUIRE(DSL_if_test_pair(pu, NULL, pool, directory, "projection"), "projection_no_mutation_pair");
    DSL_Builder_Abort_Program();
    return TRUE;
}

/* Mapped reader owns symbol/DST setup, loads only explicit caller-selected PU
 * locals, then reruns the same production query on saved native images. */
static BOOL
DSL_if_test_read(const char *path, MEM_POOL *pool)
{
    DSL_IF_TEST_REQUIRE(Open_Input_Info(const_cast<char *>(path)) != NULL, "mapped_open");
    Initialize_Symbol_Tables(FALSE); New_Scope(GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);
    PU_Info *program = Read_Global_Info(NULL);
    DSL_IF_TEST_REQUIRE(program != NULL, "mapped_globals");
    Initialize_Special_Global_Symbols();
    WN_Mem_Push(); MEM_POOL_Push(MEM_pu_nz_pool_ptr); MEM_POOL_Push(MEM_pu_pool_ptr);
    DSL_IF_TEST_REQUIRE(DSL_PU_Transaction_Load_Mapped_Program(program, MEM_pu_nz_pool_ptr, stderr), "mapped_locals");
    UINT32 count = 0;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        DSL_if_test_select(pu);
        DSL_EXECUTABLE_INTERFACE facts;
        WN *first = WN_first(WN_func_body(PU_Info_tree_ptr(pu)));
        if (first != NULL && WN_operator(first) == OPR_REGION && DSL_Region_Is_Managed_WN(pu, first)) {
            DSL_IF_TEST_REQUIRE(DSL_executable_interface_compare_legacy(pu, first,
                pool, 100000, &facts, stderr) == DSL_INTERFACE_OK, "mapped_legacy_comparison");
            DSL_if_test_print("mapped_region", facts);
        } else {
            DSL_IF_TEST_REQUIRE(DSL_executable_interface_derive(pu, WN_func_body(PU_Info_tree_ptr(pu)),
                pool, 100000, &facts, stderr) == DSL_INTERFACE_OK, "mapped_native_interface");
            DSL_if_test_print("mapped_pu", facts);
        }
        ++count;
    }
    DSL_IF_TEST_REQUIRE(count != 0, "mapped_pu_census");
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) DSL_Region_Discard_PU_Store(pu);
    MEM_POOL_Pop(MEM_pu_pool_ptr); MEM_POOL_Pop(MEM_pu_nz_pool_ptr); WN_Mem_Pop();
    return TRUE;
}

/* Dispatch producer/mapped processes; report completion only on real success. */
int
main(int argc, char **argv)
{
    if (argc != 3) return 2;
    BOOL producer = strcmp(argv[1], "produce") == 0;
    DSL_if_test_context(producer); setvbuf(stdout, NULL, _IOLBF, 0);
    PU_INFO_STORAGE facts("executable interface test facts");
    if (!facts.Begin()) return 1;
    BOOL passed = producer ? DSL_if_test_basic(facts.Pool(), argv[2]) &&
        DSL_if_test_result(facts.Pool(), argv[2]) && DSL_if_test_return_value(facts.Pool(), argv[2]) &&
        DSL_if_test_logical(facts.Pool(), argv[2]) &&
        DSL_if_test_projection(facts.Pool(), argv[2]) :
        strcmp(argv[1], "read") == 0 && DSL_if_test_read(argv[2], facts.Pool());
    facts.Release();
    if (!passed) return 1;
    puts("INTERFACE ALL PASS");
    return 0;
}
