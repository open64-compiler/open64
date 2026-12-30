/* Copyright (C) 2026 Open64 Project */

/* Real builder/clone storage lifecycle and mapped-output fixture. Runtime
 * ownership is verified after helper return and writer field reuse; no GPU
 * or whole-compiler leak claim. Source: doc/AI-COMPILER-DSL-PU-STORAGE-DESIGN-v0.1.md. */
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

/* Initialize ordinary native services for the configured target, not a mock. */
static void
Initialize_Context()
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
    Initialize_Symbol_Tables(TRUE);
    DST_Init(NULL, 0);
}

/* Select only a caller-supplied resident PU and its live saved scope. */
static void
Select(PU_Info *pu)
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
New_PU(const char *name)
{
    PU_Info *pu = DSL_Builder_Create_Minimal_PU(name);
    if (pu == NULL)
        return NULL;
    UINT32 file = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_PU_SOURCE_IDENTITY identity = {};
    identity.canonical_definition_name = name;
    identity.defining_module = "dsl.pu.storage.contract";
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
        ("storage_tensor", MTYPE_To_TY(MTYPE_F4), &descriptor);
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
Write_Image(PU_Info *program, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    Irb_File_Name = temporary;
    if (Open_Output_Info(Irb_File_Name) == NULL)
        return FALSE;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        Select(pu);
        Write_PU_Info(pu);
    }
    Write_Global_Info(program);
    Close_Output_Info();
    return link(temporary, path) == 0 && unlink(temporary) == 0;
}

/* Capture the before boundary in a child, preserving parent native state.
 * The after boundary below is written in the parent before actual release. */
static BOOL
Write_Before(PU_Info *program, const char *path)
{
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0)
        _exit(Write_Image(program, path) ? 0 : 1);
    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    return waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0;
}

/* Verify scoped ownership, real map growth, clone lifetime and repeated
 * replacement/abort. An error stops without publishing a successful trace. */
int
main(int argc, char **argv)
{
    if (argc != 2)
        return 2;
    Initialize_Context();
    char trace_path[4096];
    if (snprintf(trace_path, sizeof(trace_path), "%s/storage.t", argv[1]) >= sizeof(trace_path))
        return 3;
    FILE *trace = fopen(trace_path, "wx");
    if (trace == NULL)
        return 4;
    setvbuf(trace, NULL, _IOLBF, 0);
    fputs("# What it summarizes: builder replacement/abort, explicit clone ownership, real map growth, writer reuse and pool release.\n", trace);
    fputs("# PU_STORAGE 1 CYCLE iteration output builder_retired clone_owned clone_pool maps\n", trace);
#define REQUIRE(condition, reason) \
    do { if (!(condition)) { fprintf(trace, "PU_STORAGE 1 FAIL %s\n", reason); fclose(trace); return 5; } } while (0)
    for (UINT32 iteration = 0; iteration < 16; ++iteration) {
        REQUIRE(DSL_Builder_Begin_Program(), "begin");
        char name[128];
        snprintf(name, sizeof(name), "storage_source_%u", iteration);
        PU_Info *source = New_PU(name);
        REQUIRE(source != NULL, "source");
        MEM_POOL *source_pool = Scope_tab[CURRENT_SYMTAB].pool;
        REQUIRE(source_pool != NULL && source_pool != Malloc_Mem_Pool, "builder_real_pool");
        WN_MAP_TAB *source_map = PU_Info_maptab(source);
        IPA_WN_MAP32_Set(source_map, WN_MAP_FEEDBACK, PU_Info_tree_ptr(source), 17);
        REQUIRE(IPA_WN_MAP32_Get(source_map, WN_MAP_FEEDBACK, PU_Info_tree_ptr(source)) == 17, "builder_map_growth");
        snprintf(name, sizeof(name), "storage_caller_%u", iteration);
        PU_Info *caller = New_PU(name);
        REQUIRE(caller != NULL && Scope_tab[CURRENT_SYMTAB].pool == source_pool, "program_pool_shared");
        REQUIRE(DSL_Builder_Select_PU(source), "source_select");
        DSL_PU_CLONE_VALUE_PAIR pairs[1];
        UINT32 count = 99;
        PU_Info *clone = NULL;
        PU_INFO_STORAGE metadata("pool lifetime clone metadata");
        UINT32 symbols = ST_Table_Size(GLOBAL_SYMTAB);
        REQUIRE(!DSL_PU_Transaction_Clone_Active(metadata, source, "inactive_clone", pairs, 1,
            &count, &clone, NULL) && clone == NULL && count == 0 &&
            ST_Table_Size(GLOBAL_SYMTAB) == symbols, "inactive_owner_refusal");
        REQUIRE(metadata.Begin() && !metadata.Begin(), "single_pool_frame");
        REQUIRE(!metadata.Adopt(source, Scope_tab[CURRENT_SYMTAB]) &&
            metadata.Owned_PU_Count() == 0, "foreign_scope_refusal");
        snprintf(name, sizeof(name), "storage_clone_%u", iteration);
        REQUIRE(DSL_PU_Transaction_Clone_Active(metadata, source, name, pairs, 1,
            &count, &clone, stderr), "clone");
        REQUIRE(clone != NULL && count == 1 && metadata.Owned_PU_Count() == 1 &&
            PU_Info_next(source) == clone && PU_Info_next(clone) == caller, "clone_survives_helper");
        Select(clone);
        REQUIRE(Scope_tab[CURRENT_SYMTAB].pool == metadata.Pool() &&
            metadata.Pool() != source_pool, "caller_owned_clone_pool");
        REQUIRE(!metadata.Adopt(clone, Scope_tab[CURRENT_SYMTAB]), "duplicate_adoption_refusal");
        WN_MAP_TAB *clone_map = PU_Info_maptab(clone);
        IPA_WN_MAP32_Set(clone_map, WN_MAP_FEEDBACK, PU_Info_tree_ptr(clone), 29);
        REQUIRE(IPA_WN_MAP32_Get(clone_map, WN_MAP_FEEDBACK, PU_Info_tree_ptr(clone)) == 29, "clone_map_growth");
        if ((iteration & 1) == 0) {
            char before[4096], after[4096];
            REQUIRE(snprintf(before, sizeof(before), "%s/case-%u.before.B", argv[1], iteration) < sizeof(before) &&
                snprintf(after, sizeof(after), "%s/case-%u.after.B", argv[1], iteration) < sizeof(after), "image_paths");
            REQUIRE(Write_Before(source, before) && Write_Image(source, after), "native_output");
            REQUIRE(PU_Info_state(clone, WT_SYMTAB) == Subsect_Written &&
                PU_Info_maptab(clone) != clone_map, "writer_reused_fields");
        }
        metadata.Release();
        REQUIRE(metadata.Begin() && metadata.Owned_PU_Count() == 0,
            "clone_owner_reuse");
        metadata.Release();
        REQUIRE(metadata.Pool() == NULL && metadata.Owned_PU_Count() == 0 &&
            PU_Info_next(source) == caller, "clone_retirement");
        metadata.Release();
        if (iteration & 1)
            REQUIRE(DSL_Builder_Begin_Program(), "replace_program");
        else
            DSL_Builder_Abort_Program();
        REQUIRE(Current_PU_Info == NULL && Current_Map_Tab == NULL &&
            Current_pu == NULL && CURRENT_SYMTAB == GLOBAL_SYMTAB, "builder_retirement");
        fprintf(trace, "PU_STORAGE 1 CYCLE %u %u 1 0 inactive real\n",
            iteration, (iteration & 1) == 0);
    }
    DSL_Builder_Abort_Program();
    fputs("# PU_STORAGE 1 RESULT status cycles output_pairs gpu\n", trace);
    fputs("PU_STORAGE 1 RESULT pass 16 8 no\n", trace);
    fclose(trace);
    return 0;
#undef REQUIRE
}
