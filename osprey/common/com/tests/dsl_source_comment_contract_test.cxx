/* Copyright (C) 2026 Open64 Project */

/* Native descriptive-note construction tests use real WNs, CLASS_NAME STs,
 * source positions and mapped images. Notes cannot become semantic values,
 * scope selectors or managed groups. Design: doc/AI-COMPILER-DSL-REGION-DRR2.md. */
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
DSL_source_comment_test_context(BOOL producer)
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
DSL_source_comment_test_select(PU_Info *pu)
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
DSL_source_comment_test_write(PU_Info *program, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    Irb_File_Name = temporary;
    if (Open_Output_Info(Irb_File_Name) == NULL)
        return FALSE;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        DSL_source_comment_test_select(pu);
        Write_PU_Info(pu);
    }
    Write_Global_Info(program);
    Close_Output_Info();
    return link(temporary, path) == 0 && unlink(temporary) == 0;
}

/* Capture the before boundary in a child, preserving parent native state.
 * The after boundary below is written in the parent before actual release. */
static BOOL
DSL_source_comment_test_snapshot(PU_Info *program, const char *path)
{
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0)
        _exit(DSL_source_comment_test_write(program, path) ? 0 : 1);
    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    return waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0;
}



#define DSL_SOURCE_COMMENT_REQUIRE(condition, reason) \
    do { if (!(condition)) { fprintf(stderr, "NOTE FAIL %s\n", reason); return FALSE; } \
         printf("NOTE PASS %s\n", reason); } while (0)

/* Publish actual native writer state in a child; the selected parent remains
 * available for the next construction/refusal boundary. */
static BOOL
DSL_source_comment_test_image(PU_Info *program, const char *directory, const char *stem)
{
    char path[4096];
    return snprintf(path, sizeof(path), "%s/%s.B", directory, stem) < sizeof(path) &&
        DSL_source_comment_test_snapshot(program, path);
}

/* Test structural changes and exact allocation-free refusal before any note.
 * Existing model-input values/operation records and table types stay intact. */
static BOOL
DSL_source_comment_test_produce(const char *directory)
{
    DSL_SOURCE_COMMENT_REQUIRE(DSL_Builder_Begin_Program(), "program_begin");
    PU_Info *first = DSL_Builder_Create_Minimal_PU("note_first");
    PU_Info *second = DSL_Builder_Create_Minimal_PU("note_second");
    DSL_SOURCE_COMMENT_REQUIRE(first && second && DSL_Builder_Select_PU(first), "two_owned_pus");
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor = {};
    descriptor.type_core.kind = "tensor"; descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 1; descriptor.type_core.logical_shape = "[2]";
    TY_IDX ty = DSL_Builder_Intern_Tensor_Type("note_tensor", MTYPE_To_TY(MTYPE_F4), &descriptor);
    DSL_Opcode_Register_Common_Substrate();
    DSL_BUILDER_VALUE input = DSL_Builder_Create_Model_Input("input", ty, 0);
    DSL_SOURCE_COMMENT_REQUIRE(input && DSL_Builder_Append_PU_Value(first, input), "semantic_value");
    UINT32 file = DSL_Builder_Register_Source_File(first, __FILE__);
    DSL_BUILDER_SOURCE_POSITION position = {};
    position.file_id = file; position.line = __LINE__; position.column = 3; position.statement_begin = 1;
    DSL_SOURCE_COMMENT_REQUIRE(file && DSL_Builder_Set_Value_Source_Position(input, &position), "source_value");
    DSL_SOURCE_COMMENT_REQUIRE(DSL_Builder_Select_PU(first), "source_select");
    DSL_SOURCE_COMMENT_REQUIRE(DSL_source_comment_test_image(first, directory, "comments.before"), "before");
    UINT32 locals = ST_Table_Size(CURRENT_SYMTAB), globals = ST_Table_Size(GLOBAL_SYMTAB), types = TY_Table_Size();
    DSL_IR_IMAGE_HEADER header, current; DSL_IR_Image_Get_Header(&header);
    WN *body = WN_func_body(PU_Info_tree_ptr(first)), *last = WN_last(body);
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "", &position), "empty_refusal");
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, NULL, &position), "null_text_refusal");
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "__WHIRL_DSL__:cnn:op:fake", &position), "semantic_prefix_refusal");
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "__WHIRL_DSL_CALL__:fake", &position), "provenance_prefix_refusal");
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "BEGIN cnn.basic_block", NULL), "null_source_refusal");
    DSL_BUILDER_SOURCE_POSITION bad = position; bad.line = 0;
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "note", &bad), "unknown_line_refusal");
    bad = position; bad.file_id = file + 1;
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "note", &bad), "unknown_file_refusal");
    bad = position; bad.column = 4096;
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "note", &bad), "invalid_column_refusal");
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(second, "note", &position) && Current_PU_Info == first,
        "foreign_pu_no_activation");
    WN_MAP_TAB *map = Current_Map_Tab; Current_Map_Tab = NULL;
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "note", &position), "foreign_map_refusal"); Current_Map_Tab = map;
    DSL_IR_Image_Get_Header(&current);
    DSL_SOURCE_COMMENT_REQUIRE(locals == ST_Table_Size(CURRENT_SYMTAB) && globals == ST_Table_Size(GLOBAL_SYMTAB) &&
        types == TY_Table_Size() && WN_last(body) == last && memcmp(&header, &current, sizeof(header)) == 0,
        "refusals_allocate_no_symbols_or_rows");
    DSL_SOURCE_COMMENT_REQUIRE(DSL_source_comment_test_image(first, directory, "comments.refused"), "refused_image");
    DSL_SOURCE_COMMENT_REQUIRE(DSL_Builder_Select_PU(first) &&
        DSL_builder_append_PU_comment(first, "BEGIN cnn.basic_block: definition", &position), "begin_note");
    WN *begin = WN_last(body);
    DSL_SOURCE_COMMENT_REQUIRE(DSL_builder_append_PU_comment(first, "END cnn.basic_block: definition", &position), "end_note");
    WN *end = WN_last(body);
    DSL_SOURCE_COMMENT_REQUIRE(WN_operator(begin) == OPR_COMMENT && WN_operator(end) == OPR_COMMENT &&
        !DSL_WN_Has_Opcode(begin) && !DSL_WN_Has_Opcode(end) && WN_prev(begin) == last && WN_next(begin) == end,
        "ordinary_ordered_comment_wns");
    USRCPOS source; USRCPOS_srcpos(source) = WN_Get_Linenum(begin);
    DSL_SOURCE_COMMENT_REQUIRE(WN_Get_Linenum(begin) == ST_Srcpos(St_Table[WN_st_idx(begin)]) &&
        USRCPOS_column(source) == position.column,
        "wn_and_name_source_positions");
    DSL_IR_Image_Get_Header(&current);
    DSL_SOURCE_COMMENT_REQUIRE(locals + 2 == ST_Table_Size(CURRENT_SYMTAB) && globals == ST_Table_Size(GLOBAL_SYMTAB) &&
        types == TY_Table_Size() && DSL_Builder_Count_PU_Values(first) == 1 &&
        memcmp(&header, &current, sizeof(header)) == 0, "notes_are_not_values_or_group_rows");
    DSL_SOURCE_COMMENT_REQUIRE(DSL_source_comment_test_image(first, directory, "comments.after"), "after");
    WN_EXTRACT_FromBlock(body, begin); WN_DELETE_Tree(begin);
    WN_EXTRACT_FromBlock(body, end); WN_DELETE_Tree(end);
    DSL_SOURCE_COMMENT_REQUIRE(DSL_Gatekeeper_Verify_PU(first, stderr, NULL) && DSL_Builder_Count_PU_Values(first) == 1,
        "stripped_notes_do_not_change_integrity");
    DSL_SOURCE_COMMENT_REQUIRE(DSL_source_comment_test_image(first, directory, "comments.stripped"), "stripped_image");
    DSL_SOURCE_COMMENT_REQUIRE(DSL_Builder_Select_PU(second) &&
        DSL_builder_append_PU_comment(second, "END misleading unmatched group", &position) &&
        DSL_Gatekeeper_Verify_PU(second, stderr, NULL), "unpaired_misleading_note_not_authority");
    DSL_SOURCE_COMMENT_REQUIRE(DSL_source_comment_test_image(first, directory, "comments.misleading"), "misleading_image");
    DSL_Builder_Abort_Program();
    DSL_SOURCE_COMMENT_REQUIRE(!DSL_builder_append_PU_comment(first, "stale", &position), "retired_owner_refusal");
    return TRUE;
}

/* Run native note production only; independent reader processes inspect images. */
int
main(int argc, char **argv)
{
    if (argc != 2) return 2;
    DSL_source_comment_test_context(TRUE); setvbuf(stdout, NULL, _IOLBF, 0);
    if (!DSL_source_comment_test_produce(argv[1])) return 1;
    puts("NOTE ALL PASS"); return 0;
}
