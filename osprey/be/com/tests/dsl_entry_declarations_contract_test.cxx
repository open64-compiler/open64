/* Copyright (C) 2026 Open64 Project */

/* Typed entry declaration contracts through real native construction, mapped
 * loading and IPO cloning. Negative cases separate structural admission from
 * later graph/result/authority proofs. Design: doc/AI-COMPILER-DSL-REGION-DRR1-A.md. */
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
#include "dsl_ir_image.h"
#include "ir_bread.h"
#include "wn_pragmas.h"
#include "strtab.h"
#include <vector>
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
DSL_entry_test_context(BOOL producer)
{
    MEM_Initialize();
    Set_Error_Tables(Phases, host_errlist);
    Init_Error_Handler(10);
    Set_Error_File(NULL);
    Set_Error_Line(ERROR_LINE_UNKNOWN);
    Preconfigure();
    Init_Controls_Tbl();
#ifdef TARG_RISCV64
    ABI_Name = "lp64d";
    ISA_Name = "rv64gc";
#else
    ABI_Name = "n64";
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
DSL_entry_test_select(PU_Info *pu)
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
DSL_entry_test_pu(const char *name)
{
    PU_Info *pu = DSL_Builder_Create_Minimal_PU(name);
    if (pu == NULL)
        return NULL;
    UINT32 file = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_PU_SOURCE_IDENTITY identity = {};
    identity.canonical_definition_name = name;
    identity.defining_module = "dsl.entry.declarations.contract";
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
    if (tensor_ty == TY_IDX_ZERO || DSL_Builder_Declare_PU_Formal
            (pu, "input", 0, tensor_ty, &formal_position) == NULL)
        return NULL;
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
DSL_entry_test_write(PU_Info *program, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    Irb_File_Name = temporary;
    if (Open_Output_Info(Irb_File_Name) == NULL)
        return FALSE;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        DSL_entry_test_select(pu);
        Write_PU_Info(pu);
    }
    Write_Global_Info(program);
    Close_Output_Info();
    return link(temporary, path) == 0 && unlink(temporary) == 0;
}

/* Capture the before boundary in a child, preserving parent native state.
 * The after boundary below is written in the parent before actual release. */
static BOOL
DSL_entry_test_snapshot(PU_Info *program, const char *path)
{
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0)
        _exit(DSL_entry_test_write(program, path) ? 0 : 1);
    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    return waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0;
}


/* The legacy image API is implemented by ir_reader but lacks a public header
 * declaration. Exercise its stream path independently of the FILE printer. */
extern char *image_wn(MEM_POOL *pool, WN *wn);

#define DSL_ENTRY_TEST_REQUIRE(condition, reason) \
    do { if (!(condition)) { fprintf(stderr, "ENTRY FAIL %s\n", reason); return FALSE; } \
         printf("ENTRY PASS %s\n", reason); } while (0)

/* Find only direct native declarations, without interpreting executable uses. */
static WN *
DSL_entry_test_find(PU_Info *pu, INT32 id)
{
    for (WN *wn = WN_first(WN_func_pragmas(PU_Info_tree_ptr(pu)));
         wn != NULL; wn = WN_next(wn))
        if ((WN_operator(wn) == OPR_PRAGMA || WN_operator(wn) == OPR_XPRAGMA) &&
            WN_pragma(wn) == id)
            return wn;
    return NULL;
}

/* Prove rejected caller input leaves entry identity and native tables intact. */
static BOOL
DSL_entry_test_refused(PU_Info *pu, const DSL_ENTRY_DECLARATION_REQUEST &request)
{
    WN *block = WN_func_pragmas(PU_Info_tree_ptr(pu));
    WN *first = WN_first(block), *last = WN_last(block);
    UINT32 globals = ST_Table_Size(GLOBAL_SYMTAB);
    UINT32 locals = ST_Table_Size(CURRENT_SYMTAB), types = TY_Table_Size();
    return !DSL_entry_declarations_attach(pu, &request, stderr) &&
        WN_first(block) == first && WN_last(block) == last &&
        ST_Table_Size(GLOBAL_SYMTAB) == globals &&
        ST_Table_Size(CURRENT_SYMTAB) == locals && TY_Table_Size() == types;
}

/* Mutate one structural obligation at a time, restore it, and require a valid
 * original after each test. No malformed image is accepted as a baseline. */
static BOOL
DSL_entry_test_malformed(PU_Info *pu)
{
    WN *entry = PU_Info_tree_ptr(pu), *block = WN_func_pragmas(entry);
    WN *profile = DSL_entry_test_find(pu, WN_PRAGMA_DSL_ENTRY_PROFILE);
    WN *layers = DSL_entry_test_find(pu, WN_PRAGMA_DSL_ENTRY_LAYERS);
    WN *role = DSL_entry_test_find(pu, WN_PRAGMA_DSL_ENTRY_INPUT);
    WN *binding = DSL_entry_test_find(pu, WN_PRAGMA_DSL_ENTRY_INPUT_VALUE);
    WN *value = WN_kid0(binding);
    ST_IDX value_symbol = WN_st_idx(value);
#define DSL_ENTRY_TEST_REFUSE_MUTATION(change, restore, reason) \
    do { change; BOOL refused = !DSL_entry_declarations_validate(pu, FALSE, stderr); \
         restore; DSL_ENTRY_TEST_REQUIRE(refused && DSL_entry_declarations_validate(pu, TRUE, stderr), reason); } while (0)
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg1(profile) = 99,
        WN_pragma_arg1(profile) = DSL_ENTRY_DECLARATION_VERSION, "unknown_schema");
    INT64 saved = WN_pragma_arg2(profile);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg2(profile) = 99,
        WN_pragma_arg2(profile) = saved, "unknown_profile");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg1(layers) = 0,
        WN_pragma_arg1(layers) = 1, "zero_layers");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg1(layers) = 2,
        WN_pragma_arg1(layers) = 1, "callee_layer_count");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg2(layers) = 1,
        WN_pragma_arg2(layers) = 0, "unknown_parameter_field");
    ST_IDX owner = WN_st_idx(profile);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_st_idx(profile) = WN_st_idx(role),
        WN_st_idx(profile) = owner, "foreign_owner");
    SRCPOS position = WN_Get_Linenum(profile);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_Set_Linenum(profile, 0),
        WN_Set_Linenum(profile, position), "missing_source");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_flags(profile) = 1,
        WN_pragma_flags(profile) = 0, "unknown_flags");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg1(role) = 9,
        WN_pragma_arg1(role) = 0, "non_dense_ordinal");
    saved = WN_pragma_arg2(role);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg2(role) = DSL_ENTRY_ROLE_LOGITS,
        WN_pragma_arg2(role) = saved, "wrong_direction_role");
    ST_IDX symbol = WN_st_idx(role);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_st_idx(role) = owner,
        WN_st_idx(role) = symbol, "global_binding");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_st_idx(role) = make_ST_IDX(ST_Table_Size(CURRENT_SYMTAB), CURRENT_SYMTAB),
        WN_st_idx(role) = symbol, "out_of_range_symbol");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg2(binding) = 1,
        WN_pragma_arg2(binding) = 0, "xpragma_scalar_field");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_offset(value) = 4,
        WN_offset(value) = 0, "reference_offset");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_st_idx(value) = owner,
        WN_st_idx(value) = value_symbol, "foreign_value_reference");
    TY_IDX ty = WN_ty(value);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_set_ty(value, MTYPE_To_TY(MTYPE_F8)),
        WN_set_ty(value, ty), "reference_type_mismatch");
    TYPE_ID desc = WN_desc(value), rtype = WN_rtype(value);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_set_desc(value, MTYPE_F8),
        WN_set_desc(value, desc), "reference_desc_mismatch");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_set_rtype(value, MTYPE_F8),
        WN_set_rtype(value, rtype), "reference_rtype_mismatch");
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_set_field_id(value, 1),
        WN_set_field_id(value, 0), "reference_field_selection");
    WN *replacement = WN_CreateIntconst(OPC_I4INTCONST, 1);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_kid0(binding) = replacement,
        WN_kid0(binding) = value, "non_reference_kid");
    WN_DELETE_Tree(replacement);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_kid0(binding) = NULL,
        WN_kid0(binding) = value, "missing_reference_kid");
    WN *second = WN_next(WN_next(role));
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_pragma_arg1(second) = 0,
        WN_pragma_arg1(second) = 1, "duplicate_ordinal");
    ST_IDX second_symbol = WN_st_idx(second);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_st_idx(second) = symbol,
        WN_st_idx(second) = second_symbol, "duplicate_interface_symbol");
    WN *second_binding = WN_next(second), *second_value = WN_kid0(second_binding);
    DSL_ENTRY_TEST_REFUSE_MUTATION(WN_kid0(second_binding) = value,
        WN_kid0(second_binding) = second_value, "shared_reference_kid");
    WN *duplicate = WN_COPY_Tree(profile);
    WN_INSERT_BlockLast(block, duplicate);
    DSL_ENTRY_TEST_REQUIRE(!DSL_entry_declarations_validate(pu, FALSE, stderr), "duplicate_profile");
    WN_EXTRACT_FromBlock(block, duplicate);
    WN_DELETE_Tree(duplicate);
    WN_EXTRACT_FromBlock(block, profile);
    DSL_ENTRY_TEST_REQUIRE(!DSL_entry_declarations_validate(pu, FALSE, stderr), "missing_profile_is_not_legacy");
    WN_INSERT_BlockFirst(block, profile);
    WN_EXTRACT_FromBlock(block, binding);
    DSL_ENTRY_TEST_REQUIRE(!DSL_entry_declarations_validate(pu, FALSE, stderr), "missing_value_pair");
    WN_INSERT_BlockAfter(block, role, binding);
    WN_EXTRACT_FromBlock(block, profile);
    WN_INSERT_BlockFirst(WN_func_body(entry), profile);
    DSL_ENTRY_TEST_REQUIRE(!DSL_entry_declarations_validate(pu, FALSE, stderr), "body_placement");
    WN_EXTRACT_FromBlock(WN_func_body(entry), profile);
    WN_INSERT_BlockFirst(block, profile);
    WN_EXTRACT_FromBlock(block, profile);
    WN_INSERT_BlockFirst(WN_func_varrefs(entry), profile);
    DSL_ENTRY_TEST_REQUIRE(!DSL_entry_declarations_validate(pu, FALSE, stderr), "varrefs_placement");
    WN_EXTRACT_FromBlock(WN_func_varrefs(entry), profile);
    WN_INSERT_BlockFirst(block, profile);
    for (INT32 kind = DSL_ENTRY_PROFILE_PREFILL; kind <= DSL_ENTRY_PROFILE_DECODE_CALLEE; ++kind) {
        WN_pragma_arg2(profile) = kind;
        WN_pragma_arg1(layers) = kind <= DSL_ENTRY_PROFILE_DECODE ? 2 : 1;
        DSL_ENTRY_TEST_REQUIRE(DSL_entry_declarations_validate(pu, TRUE, stderr), "profile_domain");
    }
    WN_pragma_arg2(profile) = DSL_ENTRY_PROFILE_PREFILL_CALLEE;
    WN_pragma_arg1(layers) = 1;
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_declarations_validate(pu, TRUE, stderr), "restored_structural_contract");
#undef DSL_ENTRY_TEST_REFUSE_MUTATION
    return TRUE;
}

/* Unknown directives must be inspectable through both native printer paths,
 * while structural admission still rejects them. Keep the invalid WNs local. */
static BOOL
DSL_entry_test_printing(PU_Info *pu)
{
    for (INT32 xpragma = 0; xpragma != 2; ++xpragma) {
        WN *invalid = xpragma ? WN_CreateXpragma((WN_PRAGMA_ID)(MAX_WN_PRAGMA + 17), (ST_IDX)0, 1) :
            WN_CreatePragma((WN_PRAGMA_ID)(MAX_WN_PRAGMA + 17), (ST_IDX)0, 0, 0);
        if (xpragma)
            WN_kid0(invalid) = WN_CreateIntconst(OPC_I4INTCONST, 1);
        char *stream = image_wn(Malloc_Mem_Pool, invalid);
        DSL_ENTRY_TEST_REQUIRE(stream != NULL && strstr(stream, "<invalid-pragma>") != NULL, "bounded_stream_printer");
        FILE *file = tmpfile();
        DSL_ENTRY_TEST_REQUIRE(file != NULL, "file_printer_open");
        fdump_wn(file, invalid);
        rewind(file);
        char buffer[1024] = {};
        size_t size = fread(buffer, 1, sizeof(buffer) - 1, file);
        fclose(file);
        DSL_ENTRY_TEST_REQUIRE(size != 0 && strstr(buffer, "<invalid-pragma>") != NULL, "bounded_file_printer");
        WN *block = WN_func_pragmas(PU_Info_tree_ptr(pu));
        WN_INSERT_BlockLast(block, invalid);
        DSL_ENTRY_TEST_REQUIRE(!DSL_entry_declarations_validate(pu, FALSE, stderr), "unknown_pragma_rejected");
        WN_EXTRACT_FromBlock(block, invalid);
        WN_DELETE_Tree(invalid);
    }
    return TRUE;
}

/* Check an actual IPO_CLONE result using physical scope and WN identity. Local
 * ST_IDX values may be numerically equal across distinct PU scopes. */
static BOOL
DSL_entry_test_clone(PU_INFO_STORAGE &storage, PU_Info *source, const char *name)
{
    DSL_entry_test_select(source);
    ST_IDX original_owner = PU_Info_proc_sym(source);
    WN *original_binding = DSL_entry_test_find(source, WN_PRAGMA_DSL_ENTRY_INPUT_VALUE);
    ST *original_symbol = ST_ptr(WN_st_idx(original_binding));
    WN *original_value = WN_kid0(original_binding);
    ST *original_value_symbol = ST_ptr(WN_st_idx(original_value));
    DSL_PU_CLONE_VALUE_PAIR pairs[32];
    UINT32 count = 99;
    PU_Info *clone = NULL;
    DSL_ENTRY_TEST_REQUIRE(DSL_PU_Transaction_Clone_Active(storage, source, name, pairs, 32,
        &count, &clone, stderr) && clone != NULL && count != 0, "native_clone");
    DSL_entry_test_select(clone);
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_declarations_validate(clone, TRUE, stderr), "clone_declarations");
    WN *profile = DSL_entry_test_find(clone, WN_PRAGMA_DSL_ENTRY_PROFILE);
    WN *binding = DSL_entry_test_find(clone, WN_PRAGMA_DSL_ENTRY_INPUT_VALUE);
    DSL_ENTRY_TEST_REQUIRE(PU_Info_proc_sym(clone) != original_owner &&
        WN_st_idx(profile) == PU_Info_proc_sym(clone), "clone_owner_remapped");
    DSL_ENTRY_TEST_REQUIRE(ST_ptr(WN_st_idx(binding)) != original_symbol &&
        strcmp(ST_name(St_Table[WN_st_idx(binding)]), ST_name(*original_symbol)) == 0 &&
        WN_kid0(binding) != original_value &&
        ST_ptr(WN_st_idx(WN_kid0(binding))) != original_value_symbol &&
        strcmp(ST_name(St_Table[WN_st_idx(WN_kid0(binding))]),
               ST_name(*original_value_symbol)) == 0 &&
        WN_st_idx(WN_kid0(binding)) != WN_st_idx(binding), "clone_local_reference_remapped");
    DSL_ENTRY_TEST_REQUIRE(WN_Get_Linenum(profile) == WN_Get_Linenum(DSL_entry_test_find(source,
        WN_PRAGMA_DSL_ENTRY_PROFILE)), "clone_source_position");
    DSL_entry_test_select(source);
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_declarations_validate(source, TRUE, stderr) &&
        WN_st_idx(DSL_entry_test_find(source, WN_PRAGMA_DSL_ENTRY_PROFILE)) == original_owner &&
        ST_ptr(WN_st_idx(original_binding)) == original_symbol, "source_unchanged_after_clone");
    return TRUE;
}

/* Produce matched legacy/declared/clone images; all source computation stays
 * a RETURN. Structural declaration success makes no model-completeness claim. */
static BOOL
DSL_entry_test_produce(const char *directory)
{
    DSL_ENTRY_TEST_REQUIRE(DSL_Builder_Begin_Program(), "begin_program");
    PU_Info *source = DSL_entry_test_pu("entry_source");
    DSL_ENTRY_TEST_REQUIRE(source != NULL, "source_pu");
    WN *entry = PU_Info_tree_ptr(source);
    ST_IDX input = WN_st_idx(WN_kid(entry, 0));
    ST *cache = New_ST(CURRENT_SYMTAB);
    ST_Init(cache, Save_Str("cache"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL,
        ST_type(St_Table[input]));
    Set_ST_Srcpos(*cache, WN_Get_Linenum(entry));
    ST_IDX cache_idx = ST_st_idx(*cache);
    PU_Info *legacy = DSL_entry_test_pu("entry_legacy");
    DSL_ENTRY_TEST_REQUIRE(legacy != NULL && DSL_Builder_Select_PU(source), "legacy_pu");
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_declarations_validate(source, FALSE, stderr) &&
        !DSL_entry_declarations_validate(source, TRUE, stderr), "legacy_absence");
    char before[4096], declared[4096], after[4096];
    DSL_ENTRY_TEST_REQUIRE(snprintf(before, sizeof(before), "%s/entry.before.B", directory) < sizeof(before) &&
        snprintf(declared, sizeof(declared), "%s/entry.declared.B", directory) < sizeof(declared) &&
        snprintf(after, sizeof(after), "%s/entry.after.B", directory) < sizeof(after), "output_paths");
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_snapshot(source, before), "legacy_image");
    DSL_ENTRY_BINDING inputs[2] = {
        {input, cache_idx, 0, DSL_ENTRY_ROLE_ACTIVATION},
        {cache_idx, cache_idx, 1, DSL_ENTRY_ROLE_KEY_CACHE}
    };
    DSL_ENTRY_BINDING result = {input, input, 0, DSL_ENTRY_ROLE_ACTIVATION};
    DSL_ENTRY_DECLARATION_REQUEST request = {
        PU_Info_proc_sym(source), DSL_ENTRY_DECLARATION_VERSION,
        DSL_ENTRY_PROFILE_PREFILL_CALLEE, 1, inputs, 2, &result, 1,
        WN_Get_Linenum(entry)
    };
    DSL_ENTRY_DECLARATION_REQUEST bad = request;
    bad.version = 99;
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, bad), "construction_version_atomic");
    bad = request; bad.owner = PU_Info_proc_sym(legacy);
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, bad), "construction_owner_atomic");
    bad = request; bad.profile = (DSL_ENTRY_PROFILE)99;
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, bad), "construction_profile_atomic");
    bad = request; bad.layer_count = 0;
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, bad), "construction_layer_atomic");
    bad = request; bad.source_position = 0;
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, bad), "construction_source_atomic");
    bad = request; bad.inputs = NULL;
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, bad), "construction_array_atomic");
    inputs[1].ordinal = 0;
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, request), "construction_ordinal_atomic");
    inputs[1].ordinal = 1; inputs[1].symbol = input;
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, request), "construction_duplicate_atomic");
    inputs[1].symbol = cache_idx;
    DSL_ENTRY_TEST_REQUIRE(DSL_Builder_Select_PU(legacy) && DSL_entry_test_refused(source, request) &&
        DSL_Builder_Select_PU(source), "foreign_selected_scope");
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_declarations_attach(source, &request, stderr), "attach");
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_refused(source, request), "duplicate_attachment_atomic");
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_malformed(source) && DSL_entry_test_printing(source), "malformed_matrix");
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_snapshot(source, declared), "declared_image");
    PU_INFO_STORAGE storage("typed entry clone metadata");
    DSL_ENTRY_TEST_REQUIRE(storage.Begin(), "clone_frame");
    WN *profile = DSL_entry_test_find(source, WN_PRAGMA_DSL_ENTRY_PROFILE);
    WN_pragma_arg1(profile) = 99;
    UINT32 globals = ST_Table_Size(GLOBAL_SYMTAB), count = 99;
    PU_Info *clone = NULL;
    DSL_PU_CLONE_VALUE_PAIR pairs[32];
    BOOL refused = !DSL_PU_Transaction_Clone_Active(storage, source, "entry_invalid_clone",
        pairs, 32, &count, &clone, stderr);
    WN_pragma_arg1(profile) = DSL_ENTRY_DECLARATION_VERSION;
    DSL_ENTRY_TEST_REQUIRE(refused && clone == NULL && count == 0 && storage.Owned_PU_Count() == 0 &&
        ST_Table_Size(GLOBAL_SYMTAB) == globals, "clone_preallocation_refusal");
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_clone(storage, source, "entry_clone"), "clone_matrix");
    DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_write(source, after), "cloned_image");
    storage.Release();
    DSL_Builder_Abort_Program();
    return TRUE;
}

/* Reopen in a separate process with real PU-local mapped state. Optionally
 * clone the mapped source and publish another checkpoint before releasing it. */
static BOOL
DSL_entry_test_read(const char *path, UINT32 expected, const char *output)
{
    DSL_ENTRY_TEST_REQUIRE(Open_Input_Info(const_cast<char *>(path)) != NULL, "open_mapped");
    Initialize_Symbol_Tables(FALSE);
    New_Scope(GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);
    PU_Info *program = Read_Global_Info(NULL);
    DSL_ENTRY_TEST_REQUIRE(program != NULL && PU_Info_state(program, WT_TREE) == Subsect_Exists, "fresh_mapped");
    WN_Mem_Push();
    MEM_POOL_Push(MEM_pu_nz_pool_ptr);
    MEM_POOL_Push(MEM_pu_pool_ptr);
    DSL_ENTRY_TEST_REQUIRE(DSL_PU_Transaction_Load_Mapped_Program(program, MEM_pu_nz_pool_ptr, stderr), "load_mapped");
    PU_INFO_STORAGE storage("mapped entry clone metadata");
    DSL_ENTRY_TEST_REQUIRE(storage.Begin(), "mapped_clone_frame");
    if (output != NULL)
        DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_clone(storage, program, "entry_mapped_clone"), "mapped_clone_matrix");
    UINT32 count = 0, legacy = 0;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        DSL_entry_test_select(pu);
        DSL_ENTRY_TEST_REQUIRE(DSL_entry_declarations_validate(pu, FALSE, stderr), "mapped_structural_validation");
        if (DSL_entry_test_find(pu, WN_PRAGMA_DSL_ENTRY_PROFILE) != NULL) {
            DSL_ENTRY_TEST_REQUIRE(DSL_entry_declarations_validate(pu, TRUE, stderr), "mapped_required_declaration");
            DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_malformed(pu), "mapped_negative_matrix");
            ++count;
        } else {
            DSL_ENTRY_TEST_REQUIRE(!DSL_entry_declarations_validate(pu, TRUE, stderr), "mapped_legacy_absence");
            ++legacy;
        }
    }
    DSL_ENTRY_TEST_REQUIRE(count == expected && legacy != 0, "mapped_census");
    if (output != NULL)
        DSL_ENTRY_TEST_REQUIRE(DSL_entry_test_write(program, output), "mapped_clone_output");
    storage.Release();
    MEM_POOL_Pop(MEM_pu_pool_ptr);
    MEM_POOL_Pop(MEM_pu_nz_pool_ptr);
    WN_Mem_Pop();
    printf("ENTRY MAPPED declared=%u legacy=%u\n", count, legacy);
    return TRUE;
}

/* Dispatch isolated producer/mapped lanes; a failure never prints completion. */
int
main(int argc, char **argv)
{
    if (argc < 3)
        return 2;
    DSL_entry_test_context(strcmp(argv[1], "produce") == 0);
    setvbuf(stdout, NULL, _IOLBF, 0);
    BOOL passed = FALSE;
    if (strcmp(argv[1], "produce") == 0 && argc == 3)
        passed = DSL_entry_test_produce(argv[2]);
    else if (strcmp(argv[1], "read") == 0 && (argc == 4 || argc == 5))
        passed = DSL_entry_test_read(argv[2], (UINT32)atoi(argv[3]), argc == 5 ? argv[4] : NULL);
    else
        return 2;
    if (!passed)
        return 1;
    puts("ENTRY ALL PASS");
    return 0;
}
