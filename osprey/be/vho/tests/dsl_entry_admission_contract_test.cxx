/* Copyright (C) 2026 Open64 Project */

/* Mandatory entry admission/lifetime tests use real native and mapped PUs,
 * typed declarations, actual return ABI and native cloning. Unsupported strict
 * profiles never gain execution/consumption permission from test metadata.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-C.md. */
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
#include "dsl_lower.h"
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
VHO_DSL_admission_test_context(BOOL producer)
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
VHO_DSL_admission_test_select(PU_Info *pu)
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
VHO_DSL_admission_test_pu(const char *name, DSL_BUILDER_VALUE *input)
{
    PU_Info *pu = DSL_Builder_Create_Minimal_PU(name);
    if (pu == NULL)
        return NULL;
    UINT32 file = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_PU_SOURCE_IDENTITY identity = {};
    identity.canonical_definition_name = name;
    identity.defining_module = "dsl.entry.admission.contract";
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
VHO_DSL_admission_test_write(PU_Info *program, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    Irb_File_Name = temporary;
    if (Open_Output_Info(Irb_File_Name) == NULL)
        return FALSE;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        VHO_DSL_admission_test_select(pu);
        Write_PU_Info(pu);
    }
    Write_Global_Info(program);
    Close_Output_Info();
    return link(temporary, path) == 0 && unlink(temporary) == 0;
}

/* Capture the before boundary in a child, preserving parent native state.
 * The after boundary below is written in the parent before actual release. */
static BOOL
VHO_DSL_admission_test_snapshot(PU_Info *program, const char *path)
{
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0)
        _exit(VHO_DSL_admission_test_write(program, path) ? 0 : 1);
    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    return waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0;
}



#define VHO_DSL_ADMISSION_REQUIRE(condition, reason) \
    do { if (!(condition)) { fprintf(stderr, "ENTRY FAIL %s\n", reason); return FALSE; } \
         printf("ENTRY PASS %s\n", reason); } while (0)

/* Give the fixture its actual tensor RETURN_VAL ABI; no result is inferred
 * from a last store or a declaration reference. */
static void
VHO_DSL_admission_test_return(PU_Info *pu, DSL_BUILDER_VALUE input)
{
    WN *entry = PU_Info_tree_ptr(pu), *body = WN_func_body(entry);
    WN *old = WN_EXTRACT_FromBlock(body, WN_last(body)); WN_DELETE_Tree(old);
    TY_IDX ty = DSL_Builder_Get_Value_Type(input), prototype;
    TY &type = New_TY(prototype);
    TY_Init(type, 0, KIND_FUNCTION, MTYPE_UNKNOWN, Save_Str("entry_test_return"));
    Set_TY_align(prototype, 1); Set_TY_has_prototype(type);
    TYLIST_IDX first, next;
    Set_TYLIST_type(New_TYLIST(first), ty); Set_TY_tylist(type, first);
    Set_TYLIST_type(New_TYLIST(next), ty); Set_TYLIST_type(New_TYLIST(next), 0);
    Set_PU_prototype(PU_Info_pu(pu), prototype);
    WN *read = WN_CreateLdid(OPR_LDID, MTYPE_M, MTYPE_M, 0,
        DSL_Builder_Get_Value_Result_Symbol(input), ty);
    WN *ret = WN_CreateReturn_Val(OPR_RETURN_VAL, MTYPE_M, MTYPE_V, read);
    WN_Set_Linenum(ret, WN_Get_Linenum(entry)); WN_INSERT_BlockLast(body, ret);
}

/* Capture genuine images in forked writers without changing the live owner. */
static BOOL
VHO_DSL_admission_test_image(PU_Info *pu, const char *directory, const char *stem)
{
    char path[4096];
    return snprintf(path, sizeof(path), "%s/%s.B", directory, stem) < sizeof(path) &&
        VHO_DSL_admission_test_snapshot(pu, path);
}

/* Find a fixture-owned directive without interpreting descriptive comments. */
static WN *
VHO_DSL_admission_test_directive(PU_Info *pu, INT32 id)
{
    for (WN *wn = WN_first(WN_func_pragmas(PU_Info_tree_ptr(pu))); wn != NULL; wn = WN_next(wn))
        if ((WN_operator(wn) == OPR_PRAGMA || WN_operator(wn) == OPR_XPRAGMA) && WN_pragma(wn) == id)
            return wn;
    return NULL;
}

/* Exercise retained obligations against real mutations/restoration. Nothing
 * turns the intentionally incomplete passthrough into a strict decoder. */
static BOOL
VHO_DSL_admission_test_lifetime(PU_Info *pu, DSL_BUILDER_VALUE input,
                                 const char *directory)
{
    WN *entry = PU_Info_tree_ptr(pu), *body = WN_func_body(entry);
    WN *pragmas = WN_func_pragmas(entry);
    VHO_DSL_ENTRY_GUARD ordinary;
    VHO_DSL_ADMISSION_REQUIRE(ordinary.Capture(pu, stderr) == DSL_INTERFACE_OK &&
        ordinary.Revalidate(pu, stderr) == DSL_INTERFACE_OK, "ordinary_admission");
    VHO_DSL_ADMISSION_REQUIRE(ordinary.Capture(pu, stderr) == DSL_INTERFACE_INVALID, "guard_not_reused");
    VHO_DSL_ADMISSION_REQUIRE(ordinary.Check_consumption(pu, entry, stderr) == DSL_INTERFACE_OK,
        "ordinary_terminal_check");
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_admission_test_image(pu, directory, "ordinary.before"), "ordinary_before");
    VHO_DSL_LOWER_RESULT lowering;
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_Lower_Verified_Program_Unit(pu, entry, stderr, &lowering), "ordinary_direct_lowering");
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_admission_test_image(pu, directory, "ordinary.after"), "ordinary_after");

    ST_IDX value = DSL_Builder_Get_Value_Result_Symbol(input);
    DSL_ENTRY_BINDING in = {value, value, 0, DSL_ENTRY_ROLE_ACTIVATION};
    DSL_ENTRY_BINDING out = {value, value, 0, DSL_ENTRY_ROLE_ACTIVATION};
    DSL_ENTRY_DECLARATION_REQUEST request = {PU_Info_proc_sym(pu), DSL_ENTRY_DECLARATION_VERSION,
        DSL_ENTRY_PROFILE_PREFILL_CALLEE, 1, &in, 1, &out, 1, WN_Get_Linenum(entry)};
    VHO_DSL_ADMISSION_REQUIRE(DSL_entry_declarations_attach(pu, &request, stderr), "typed_obligations");
    VHO_DSL_ADMISSION_REQUIRE(ordinary.Revalidate(pu, stderr) == DSL_INTERFACE_MISMATCH &&
        ordinary.Check_consumption(pu, entry, stderr) == DSL_INTERFACE_MISMATCH, "uncaptured_obligations_refused");
    VHO_DSL_ENTRY_GUARD strict;
    VHO_DSL_ADMISSION_REQUIRE(strict.Capture(pu, stderr) == DSL_INTERFACE_OK, "structural_capture_is_not_proof");
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_UNSUPPORTED,
        "matching_interfaces_do_not_prove_decoder");
    VHO_DSL_ADMISSION_REQUIRE(strict.Check_consumption(pu, entry, stderr) == DSL_INTERFACE_UNSUPPORTED,
        "no_unproved_consumption");
    WN *profile = VHO_DSL_admission_test_directive(pu, WN_PRAGMA_DSL_ENTRY_PROFILE);
    WN *layers = VHO_DSL_admission_test_directive(pu, WN_PRAGMA_DSL_ENTRY_LAYERS);
    WN *binding = VHO_DSL_admission_test_directive(pu, WN_PRAGMA_DSL_ENTRY_INPUT_VALUE);
    WN *role = VHO_DSL_admission_test_directive(pu, WN_PRAGMA_DSL_ENTRY_INPUT);
    VHO_DSL_ADMISSION_REQUIRE(profile && layers && binding && role, "fixture_directives");

    WN *note = WN_CreateComment("BEGIN misleading transformer.decode layer 99");
    WN_Set_Linenum(note, WN_Get_Linenum(entry)); WN_INSERT_BlockFirst(body, note);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_UNSUPPORTED, "misleading_comment_independence");
    WN_EXTRACT_FromBlock(body, note); WN_DELETE_Tree(note);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_UNSUPPORTED, "stripped_comments_independence");

    WN_EXTRACT_FromBlock(pragmas, profile);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_INVALID, "missing_profile_never_downgrades");
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_admission_test_image(pu, directory, "malformed.missing"), "mapped_missing_input");
    WN_INSERT_BlockFirst(pragmas, profile);
    WN *saved = WN_CreateBlock();
    while (WN_first(pragmas) != NULL) WN_INSERT_BlockLast(saved, WN_EXTRACT_FromBlock(pragmas, WN_first(pragmas)));
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_INVALID &&
        strict.Check_consumption(pu, entry, stderr) == DSL_INTERFACE_UNSUPPORTED, "all_declarations_removed_still_required");
    WN_INSERT_BlockLast(pragmas, saved);

    WN_pragma_arg1(profile) = 99;
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_entry_admit(pu, stderr) == DSL_INTERFACE_INVALID, "unknown_schema_refused");
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_admission_test_image(pu, directory, "malformed.unknown"), "mapped_unknown_input");
    WN_pragma_arg1(profile) = DSL_ENTRY_DECLARATION_VERSION;
    WN *duplicate = WN_COPY_Tree(profile); WN_INSERT_BlockLast(pragmas, duplicate);
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_entry_admit(pu, stderr) == DSL_INTERFACE_INVALID, "duplicate_profile_refused");
    WN_EXTRACT_FromBlock(pragmas, duplicate); WN_DELETE_Tree(duplicate);
    WN_EXTRACT_FromBlock(pragmas, binding); WN_INSERT_BlockFirst(body, binding);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_INVALID, "displaced_binding_refused");
    WN_EXTRACT_FromBlock(body, binding); WN_INSERT_BlockLast(pragmas, binding);

    WN_pragma_arg2(profile) = DSL_ENTRY_PROFILE_DECODE_CALLEE;
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_MISMATCH, "profile_retarget_refused");
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_entry_admit(pu, stderr) == DSL_INTERFACE_MISMATCH, "decode_missing_roles_refused");
    WN_pragma_arg2(profile) = DSL_ENTRY_PROFILE_PREFILL_CALLEE;
    WN_pragma_arg2(role) = DSL_ENTRY_ROLE_PARAMETER;
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_MISMATCH, "changed_role_refused");
    WN_pragma_arg2(role) = DSL_ENTRY_ROLE_ACTIVATION;

    ST *other = New_ST(CURRENT_SYMTAB);
    ST_Init(other, Save_Str("same_shape_wrong_value"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, ST_type(St_Table[value]));
    Set_ST_Srcpos(*other, WN_Get_Linenum(entry));
    WN_st_idx(WN_kid0(binding)) = ST_st_idx(*other);
    VHO_DSL_ADMISSION_REQUIRE(DSL_entry_declarations_validate(pu, TRUE, stderr) &&
        strict.Revalidate(pu, stderr) == DSL_INTERFACE_MISMATCH, "same_shape_substitution_needs_correspondence");
    WN_st_idx(WN_kid0(binding)) = value;
    WN *ret = WN_last(body);
    WN_st_idx(WN_kid0(ret)) = ST_st_idx(*other);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_INVALID,
        "changed_executable_use_rederived");
    WN_st_idx(WN_kid0(ret)) = value;
    WN *read = WN_CreateLdid(OPR_LDID, MTYPE_M, MTYPE_M, 0, value, ST_type(*other));
    WN *dead = WN_CreateStid(OPR_STID, MTYPE_V, MTYPE_M, 0, ST_st_idx(*other), ST_type(*other), read);
    WN_Set_Linenum(dead, WN_Get_Linenum(entry)); WN_INSERT_BlockBefore(body, ret, dead);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_UNSUPPORTED,
        "no_original_statement_count_reimposed");
    WN_EXTRACT_FromBlock(body, dead); WN_DELETE_Tree(dead);
    WN_EXTRACT_FromBlock(body, ret);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) != DSL_INTERFACE_OK &&
        strict.Revalidate(pu, stderr) != DSL_INTERFACE_UNSUPPORTED, "missing_actual_result_refused");
    WN_INSERT_BlockLast(body, ret);
    WN *branch = WN_CreateIf(WN_CreateIntconst(OPC_I4INTCONST, 1), WN_CreateBlock(), WN_CreateBlock());
    WN_Set_Linenum(branch, WN_Get_Linenum(entry)); WN_INSERT_BlockFirst(body, branch);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_UNSUPPORTED, "unsupported_cfg_explicit");
    WN_EXTRACT_FromBlock(body, branch); WN_DELETE_Tree(branch);
    WN_MAP_TAB *map = Current_Map_Tab; Current_Map_Tab = NULL;
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_INVALID, "foreign_map_refused");
    Current_Map_Tab = map;

    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_admission_test_image(pu, directory, "strict.before"), "strict_before");
    UINT32 locals = ST_Table_Size(CURRENT_SYMTAB), globals = ST_Table_Size(GLOBAL_SYMTAB), types = TY_Table_Size();
    VHO_DSL_ADMISSION_REQUIRE(!VHO_DSL_Lower_Verified_Program_Unit(pu, entry, stderr, &lowering) &&
        lowering.unsupported_node_count == 1 && lowering.malformed_node_count == 0 &&
        PU_Info_tree_ptr(pu) == entry && locals == ST_Table_Size(CURRENT_SYMTAB) &&
        globals == ST_Table_Size(GLOBAL_SYMTAB) && types == TY_Table_Size(), "direct_lowering_refuses_before_mutation");
    DSL_TILE_PLAN_RECORD tile = {};
    WN *tree = entry;
    VHO_DSL_ADMISSION_REQUIRE(!VHO_DSL_Lower_Verified_Program_Unit_With_Generated_Tile(pu, &tree,
        &tile, stderr, &lowering) && tree == entry && PU_Info_tree_ptr(pu) == entry,
        "copied_lowering_refusal_preserves_source");
    for (UINT32 i = 0; i < 32; ++i)
        VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_UNSUPPORTED, "repeat_fresh_scratch");
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_admission_test_image(pu, directory, "strict.after"), "strict_after");

    PU_INFO_STORAGE clones("entry guard clone metadata");
    VHO_DSL_ADMISSION_REQUIRE(clones.Begin(), "clone_storage");
    DSL_PU_CLONE_VALUE_PAIR pairs[32]; UINT32 count = 0; PU_Info *clone = NULL;
    VHO_DSL_ADMISSION_REQUIRE(DSL_PU_Transaction_Clone_Active(clones, pu, "entry_guard_clone", pairs, 32,
        &count, &clone, stderr) && clone != NULL, "native_clone");
    VHO_DSL_admission_test_select(clone);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(clone, stderr) == DSL_INTERFACE_INVALID, "guard_cannot_follow_clone");
    {
        VHO_DSL_ENTRY_GUARD clone_guard;
        VHO_DSL_ADMISSION_REQUIRE(clone_guard.Capture(clone, stderr) == DSL_INTERFACE_OK &&
            clone_guard.Revalidate(clone, stderr) == DSL_INTERFACE_UNSUPPORTED, "clone_fresh_owned_obligations");
    }
    VHO_DSL_admission_test_select(pu);
    VHO_DSL_ADMISSION_REQUIRE(strict.Revalidate(pu, stderr) == DSL_INTERFACE_UNSUPPORTED, "original_guard_after_clone_turnover");
    VHO_DSL_ADMISSION_REQUIRE(VHO_DSL_admission_test_image(pu, directory, "strict.clone"), "clone_image");
    clones.Release();
    return TRUE;
}

/* Reopen real images in a separate process. Caller explicitly owns PU
 * traversal/scope selection; each PU gets an independent fresh guard. */
static BOOL
VHO_DSL_admission_test_read(const char *path, DSL_INTERFACE_STATUS expected)
{
    VHO_DSL_ADMISSION_REQUIRE(Open_Input_Info(const_cast<char *>(path)) != NULL, "mapped_open");
    Initialize_Symbol_Tables(FALSE); New_Scope(GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);
    PU_Info *program = Read_Global_Info(NULL);
    VHO_DSL_ADMISSION_REQUIRE(program != NULL, "mapped_globals");
    Initialize_Special_Global_Symbols();
    WN_Mem_Push(); MEM_POOL_Push(MEM_pu_nz_pool_ptr); MEM_POOL_Push(MEM_pu_pool_ptr);
    VHO_DSL_ADMISSION_REQUIRE(DSL_PU_Transaction_Load_Mapped_Program(program, MEM_pu_nz_pool_ptr, stderr), "mapped_locals");
    UINT32 count = 0;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        VHO_DSL_admission_test_select(pu);
        VHO_DSL_ENTRY_GUARD guard;
        DSL_INTERFACE_STATUS status = guard.Capture(pu, stderr);
        if (status == DSL_INTERFACE_OK) status = guard.Revalidate(pu, stderr);
        VHO_DSL_ADMISSION_REQUIRE(status == expected, "mapped_disposition");
        ++count;
    }
    VHO_DSL_ADMISSION_REQUIRE(count != 0, "mapped_census");
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) DSL_Region_Discard_PU_Store(pu);
    MEM_POOL_Pop(MEM_pu_pool_ptr); MEM_POOL_Pop(MEM_pu_nz_pool_ptr); WN_Mem_Pop();
    return TRUE;
}

/* Preserve direct lowerer's native-fragment scope without letting that API
 * authorize private declarations in a detached/ownerless working tree. */
static BOOL
VHO_DSL_admission_test_fragment()
{
    PU_Info pu; memset(&pu, 0, sizeof(pu));
    WN *body = WN_CreateBlock();
    VHO_DSL_ENTRY_GUARD guard;
    VHO_DSL_ADMISSION_REQUIRE(guard.Capture_lowering(&pu, body, stderr) == DSL_INTERFACE_OK &&
        guard.Revalidate(&pu, stderr) == DSL_INTERFACE_OK &&
        guard.Check_consumption(&pu, body, stderr) == DSL_INTERFACE_OK, "unprofiled_native_fragment");
    WN *profile = WN_CreatePragma(WN_PRAGMA_DSL_ENTRY_PROFILE, ST_IDX_ZERO, 1, DSL_ENTRY_PROFILE_PREFILL);
    WN_INSERT_BlockFirst(body, profile);
    VHO_DSL_ADMISSION_REQUIRE(guard.Check_consumption(&pu, body, stderr) == DSL_INTERFACE_MISMATCH,
        "fragment_cannot_acquire_obligations");
    VHO_DSL_ENTRY_GUARD declared;
    VHO_DSL_ADMISSION_REQUIRE(declared.Capture_lowering(&pu, body, stderr) == DSL_INTERFACE_INVALID,
        "ownerless_private_profile_refused");
    WN_EXTRACT_FromBlock(body, profile); WN_DELETE_Tree(profile); WN_DELETE_Tree(body);
    return TRUE;
}

/* Run native/mapped cases with real target and single-owner builder lifetime. */
int
main(int argc, char **argv)
{
    if (argc < 3) return 2;
    BOOL producer = strcmp(argv[1], "produce") == 0;
    VHO_DSL_admission_test_context(producer); setvbuf(stdout, NULL, _IOLBF, 0);
    BOOL passed = FALSE;
    if (producer) {
        if (!VHO_DSL_admission_test_fragment() || !DSL_Builder_Begin_Program()) return 1;
        DSL_BUILDER_VALUE input;
        PU_Info *pu = VHO_DSL_admission_test_pu("entry_guard", &input);
        if (pu != NULL) {
            VHO_DSL_admission_test_return(pu, input);
            passed = VHO_DSL_admission_test_lifetime(pu, input, argv[2]);
        }
        DSL_Builder_Abort_Program();
    } else if (argc == 4 && strcmp(argv[1], "read") == 0) {
        passed = VHO_DSL_admission_test_read(argv[2], (DSL_INTERFACE_STATUS)atoi(argv[3]));
    }
    if (!passed) return 1;
    puts("ENTRY ALL PASS");
    return 0;
}
