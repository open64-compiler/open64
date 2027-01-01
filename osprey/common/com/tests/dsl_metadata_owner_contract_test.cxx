/* Copyright (C) 2026 Open64 Project */

/* Exercise PU-qualified symbol metadata with real scopes, cloning and mapped
 * images. Existing fixed rows/sections and legacy unqualified lookups remain
 * compatible. Design: doc/AI-COMPILER-DSL-METADATA-PU-OWNERSHIP.md. */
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
DSL_metadata_owner_test_context(BOOL producer)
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
DSL_metadata_owner_test_select(PU_Info *pu)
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
DSL_metadata_owner_test_write(PU_Info *program, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    Irb_File_Name = temporary;
    if (Open_Output_Info(Irb_File_Name) == NULL)
        return FALSE;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        DSL_metadata_owner_test_select(pu);
        Write_PU_Info(pu);
    }
    Write_Global_Info(program);
    Close_Output_Info();
    return link(temporary, path) == 0 && unlink(temporary) == 0;
}

/* Capture the before boundary in a child, preserving parent native state.
 * The after boundary below is written in the parent before actual release. */
static BOOL
DSL_metadata_owner_test_snapshot(PU_Info *program, const char *path)
{
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0)
        _exit(DSL_metadata_owner_test_write(program, path) ? 0 : 1);
    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    return waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0;
}

#define DSL_METADATA_REQUIRE(condition, reason) \
    do { if (!(condition)) { fprintf(stderr, "OWNER FAIL %s\n", reason); return FALSE; } \
         printf("OWNER PASS %s\n", reason); } while (0)

/* Compare borrowed text without accepting missing or foreign bindings. */
static BOOL
DSL_metadata_owner_test_text(ST_IDX st, const char *key, const char *expected)
{
    const char *value = ST_tensor_metadata(st, key);
    return value != NULL && strcmp(value, expected) == 0;
}

/* Construct an actual historical, unqualified native row using the unchanged
 * schema. This is a legacy representation fixture, not textual WHIRL repair. */
static void
DSL_metadata_owner_test_legacy(ST_IDX st)
{
    ST_TENSOR_METADATA_STORE row;
    row.st = st;
    const char *keys[] = {"legacy-shared", "role", "pending"};
    const char *values[] = {"historical", "historical-role", "historical-pending"};
    for (UINT32 i = 0; i < 3; ++i) {
        TY_DSL_KV binding;
        binding.key = Save_Str(keys[i]); binding.value = Save_Str(values[i]);
        binding.state = TY_DSL_BIND_BOUND; binding.next = row.metadata_head;
        row.metadata_head = Tensor_dsl_kv_table.Insert(binding) + 1;
        ++row.metadata_count;
    }
    St_tensor_metadata.Insert(row);
}

/* Verify the selected owner's public view, including pending state and hidden
 * transport. This same oracle runs in native and fresh mapped reader processes. */
static BOOL
DSL_metadata_owner_test_view(ST_IDX st, const char *role, UINT32 expected_count)
{
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_text(st, "role", role), "owner_role");
    DSL_METADATA_REQUIRE(ST_tensor_metadata(st, "__open64.tensor_metadata.owner") == NULL,
                         "owner_transport_hidden");
    if (ST_tensor_metadata_count(st) != expected_count) {
        fprintf(stderr, "OWNER count actual=%u expected=%u\n", ST_tensor_metadata_count(st), expected_count);
        for (UINT32 i = 0; i < ST_tensor_metadata_count(st); ++i) {
            const char *key = NULL, *value = NULL;
            ST_tensor_metadata_at(st, i, &key, &value, NULL);
            fprintf(stderr, "OWNER binding %s=%s\n", key ? key : "<missing>", value ? value : "<pending>");
        }
    }
    DSL_METADATA_REQUIRE(ST_tensor_metadata_count(st) == expected_count, "public_count");
    for (UINT32 i = 0; i < expected_count; ++i) {
        const char *key = NULL, *value = NULL; TY_DSL_BIND_STATE state;
        DSL_METADATA_REQUIRE(ST_tensor_metadata_at(st, i, &key, &value, &state) && key != NULL &&
            strcmp(key, "__open64.tensor_metadata.owner") != 0, "public_ordinal");
    }
    DSL_METADATA_REQUIRE(!ST_tensor_metadata_at(st, expected_count, NULL, NULL, NULL), "ordinal_bound");
    return TRUE;
}

/* Produce independent equal-index PUs, clone/copy them through native services,
 * and publish forked before/after boundaries without consuming parent storage. */
static BOOL
DSL_metadata_owner_test_produce(const char *directory)
{
    DSL_METADATA_REQUIRE(DSL_Builder_Begin_Program(), "begin");
    PU_Info *first = DSL_Builder_Create_Minimal_PU("metadata_first");
    PU_Info *second = DSL_Builder_Create_Minimal_PU("metadata_second");
    DSL_METADATA_REQUIRE(first && second, "owners");
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor = {};
    descriptor.type_core.kind = "tensor"; descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 1; descriptor.type_core.logical_shape = "[2]";
    TY_IDX ty = DSL_Builder_Intern_Tensor_Type("metadata_tensor", MTYPE_To_TY(MTYPE_F4), &descriptor);
    DSL_Opcode_Register_Common_Substrate();
    ST_IDX indices[2]; PU_Info *owners[2] = {first, second};
    for (UINT32 i = 0; i < 2; ++i) {
        DSL_METADATA_REQUIRE(DSL_Builder_Select_PU(owners[i]), "select");
        DSL_BUILDER_VALUE input = DSL_Builder_Create_Model_Input("input", ty, 0);
        DSL_METADATA_REQUIRE(input && DSL_Builder_Append_PU_Value(owners[i], input), "input");
        indices[i] = DSL_Builder_Get_Value_Result_Symbol(input);
        ST_tensor_bind_metadata(indices[i], "role", i == 0 ? "first" : "second");
        ST_tensor_bind_metadata(indices[i], i == 0 ? "only-first" : "only-second", "private");
        UINT32 file = DSL_Builder_Register_Source_File(owners[i], __FILE__);
        DSL_BUILDER_PU_SOURCE_IDENTITY identity = {};
        identity.canonical_definition_name = i == 0 ? "Metadata.first" : "Metadata.second";
        identity.defining_module = "dsl_metadata_owner_contract_test";
        identity.defining_file = __FILE__; identity.defining_line = __LINE__;
        DSL_METADATA_REQUIRE(DSL_Builder_Set_PU_Source_Identity(owners[i], &identity), "source_identity");
        DSL_BUILDER_SOURCE_POSITION position = {};
        position.file_id = file; position.line = __LINE__; position.statement_begin = 1;
        DSL_METADATA_REQUIRE(DSL_Builder_Set_Value_Source_Position(input, &position), "source");
        if (i == 0)
            DSL_METADATA_REQUIRE(DSL_builder_append_PU_comment(first, "END misleading metadata note", &position),
                                 "note_shifts_only_its_local_table");
    }
    DSL_METADATA_REQUIRE(indices[0] == indices[1], "equal_local_indices");
    DSL_METADATA_REQUIRE(DSL_Builder_Select_PU(first), "select_first");
    ST_tensor_declare_metadata(indices[0], "pending");
    DSL_METADATA_REQUIRE(ST_tensor_metadata(indices[0], "only-second") == NULL &&
        !ST_tensor_metadata_is_bound(indices[0], "pending"), "no_foreign_or_pending_binding");
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_view(indices[0], "first", 4), "first_view");
    ST_tensor_bind_metadata(PU_Info_proc_sym(first), "global-role", "global");
    DSL_METADATA_REQUIRE(DSL_Builder_Select_PU(second) &&
        DSL_metadata_owner_test_view(indices[1], "second", 3) &&
        ST_tensor_metadata(indices[1], "only-first") == NULL &&
        DSL_metadata_owner_test_text(PU_Info_proc_sym(first), "global-role", "global"), "independent_local_and_global");
    char path[4096];
    snprintf(path, sizeof(path), "%s/metadata.before.B", directory);
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_snapshot(first, path), "before_image");
    DSL_METADATA_REQUIRE(DSL_Builder_Select_PU(first), "copy_scope");
    ST *copy = Copy_ST(ST_ptr(indices[0]));
    Set_ST_name_idx(*copy, Save_Str("copied"));
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_view(ST_st_idx(copy), "first", 4), "copied_view");
    ST_tensor_bind_metadata(ST_st_idx(copy), "pending", "temporary");
    PU_IDX owner = ST_pu(St_Table[PU_Info_proc_sym(first)]);
    DSL_METADATA_REQUIRE(ST_tensor_copy_metadata(indices[0], owner, ST_st_idx(copy), owner) &&
        !ST_tensor_metadata_is_bound(ST_st_idx(copy), "pending"), "copy_preserves_pending_override");
    ST_tensor_bind_metadata(ST_st_idx(copy), "role", "copied");
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_text(indices[0], "role", "first"), "copy_independence");
    UINT32 rows = St_tensor_metadata.Size(), kvs = Tensor_dsl_kv_table.Size();
    DSL_METADATA_REQUIRE(!ST_tensor_copy_metadata(indices[0], 0, ST_st_idx(copy), ST_pu(St_Table[PU_Info_proc_sym(first)])) &&
        rows == St_tensor_metadata.Size() && kvs == Tensor_dsl_kv_table.Size(), "invalid_copy_read_only");
    ST_tensor_bind_metadata(indices[0], "__open64.tensor_metadata.owner", "invalid");
    DSL_METADATA_REQUIRE(rows == St_tensor_metadata.Size() && kvs == Tensor_dsl_kv_table.Size(), "reserved_binding_refused");
    DSL_metadata_owner_test_legacy(indices[0]);
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_text(indices[0], "legacy-shared", "historical") &&
        !ST_tensor_metadata_is_bound(indices[0], "pending") &&
        DSL_metadata_owner_test_text(indices[0], "role", "first"), "legacy_view_first");
    DSL_METADATA_REQUIRE(DSL_Builder_Select_PU(second) &&
        DSL_metadata_owner_test_text(indices[1], "legacy-shared", "historical") &&
        DSL_metadata_owner_test_text(indices[1], "pending", "historical-pending"), "legacy_view_second");
    DSL_METADATA_REQUIRE(DSL_Builder_Select_PU(first), "clone_scope");
    DSL_METADATA_REQUIRE(ST_tensor_copy_metadata(indices[0], 0, ST_st_idx(copy), 0, TRUE) &&
        DSL_metadata_owner_test_text(ST_st_idx(copy), "role", "copied") &&
        DSL_metadata_owner_test_text(ST_st_idx(copy), "legacy-shared", "historical"),
        "legacy_copy_stays_shared_and_owned_override_survives");
    PU_INFO_STORAGE clones("metadata clone scope");
    DSL_METADATA_REQUIRE(clones.Begin(), "clone_storage");
    DSL_PU_CLONE_VALUE_PAIR map[8]; UINT32 count = 0; PU_Info *clone = NULL;
    DSL_METADATA_REQUIRE(DSL_PU_Transaction_Clone_Active(clones, first, "metadata_clone", map, 8,
        &count, &clone, stderr), "native_clone");
    DSL_metadata_owner_test_select(clone);
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_view(indices[0], "first", 5), "clone_view");
    ST_tensor_bind_metadata(indices[0], "role", "clone");
    DSL_METADATA_REQUIRE(DSL_Builder_Select_PU(first) &&
        DSL_metadata_owner_test_text(indices[0], "role", "first"), "clone_independence");
    snprintf(path, sizeof(path), "%s/metadata.after.B", directory);
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_snapshot(first, path), "after_image");
    clones.Release();
    DSL_Builder_Abort_Program();
    DSL_METADATA_REQUIRE(DSL_Builder_Begin_Program(), "repeat_begin");
    PU_Info *fresh = DSL_Builder_Create_Minimal_PU("metadata_first");
    DSL_BUILDER_VALUE value = DSL_Builder_Create_Model_Input("input", ty, 0);
    DSL_METADATA_REQUIRE(fresh && value && DSL_Builder_Append_PU_Value(fresh, value), "fresh_owner");
    ST_IDX fresh_st = DSL_Builder_Get_Value_Result_Symbol(value);
    DSL_METADATA_REQUIRE(DSL_metadata_owner_test_text(fresh_st, "legacy-shared", "historical") &&
        ST_tensor_metadata(fresh_st, "only-first") == NULL, "turnover_no_owned_inheritance");
    DSL_Builder_Abort_Program();
    return TRUE;
}

/* Reopen all PUs with ordinary reader pools and verify actual owner-qualified
 * metadata. Every deliberate refusal returns through normal scope cleanup. */
static BOOL
DSL_metadata_owner_test_reopen(const char *path)
{
    if (Open_Input_Info(const_cast<char *>(path)) == NULL) return FALSE;
    Initialize_Symbol_Tables(FALSE); New_Scope(GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);
    PU_Info *program = Read_Global_Info(NULL);
    if (program == NULL) { Free_Input_Info(); return FALSE; }
    BOOL valid = TRUE; UINT32 count = 0;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        WN_Mem_Push(); MEM_POOL_Push(MEM_pu_nz_pool_ptr); MEM_POOL_Push(MEM_pu_pool_ptr);
        Read_Local_Info(MEM_pu_nz_pool_ptr, pu); Current_PU_Info = pu;
        const char *name = ST_name(St_Table[PU_Info_proc_sym(pu)]);
        const char *role = strcmp(name, "metadata_first") == 0 ? "first" :
            strcmp(name, "metadata_second") == 0 ? "second" : "clone";
        ST_IDX input = make_ST_IDX(1, CURRENT_SYMTAB);
        const char *actual = ST_tensor_metadata(input, "role");
        if (actual == NULL || strcmp(actual, role) != 0) valid = FALSE;
        printf("OWNER MAPPED %s role=%s count=%u\n", name, actual ? actual : "<missing>", ST_tensor_metadata_count(input));
        ++count;
        Free_Local_Info(pu); MEM_POOL_Pop(MEM_pu_pool_ptr); MEM_POOL_Pop(MEM_pu_nz_pool_ptr); WN_Mem_Pop();
    }
    Free_Input_Info();
    return valid && count >= 2;
}

/* Keep producer and reopened image lifetimes separate; always retire builder
 * storage even if a positive construction oracle fails. */
int
main(int argc, char **argv)
{
    if (argc != 2 && argc != 3) return 2;
    DSL_metadata_owner_test_context(argc == 2); setvbuf(stdout, NULL, _IOLBF, 0);
    BOOL valid = argc == 2 ? DSL_metadata_owner_test_produce(argv[1]) :
        strcmp(argv[1], "--reopen") == 0 && DSL_metadata_owner_test_reopen(argv[2]);
    if (argc == 2) DSL_Builder_Abort_Program();
    if (!valid) return 1;
    puts("OWNER ALL PASS"); return 0;
}
