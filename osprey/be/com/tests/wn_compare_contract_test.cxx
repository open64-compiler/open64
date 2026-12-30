/* Copyright (C) 2026 Open64 Project */

/* MP01 native robustness and real-caller fixture, linked into the existing
 * accumulation producer. GNU link wrappers observe calls without production
 * hooks. LNO owns its real reduction map; the fixture supplies driver state.
 * Design: doc/AI-COMPILER-LNO-VHO-MP01-IMPLEMENTATION-v0.1.md. */
#include <stdio.h>
#include <errno.h>
#include <unistd.h>
#include <sys/wait.h>
#include "wn_compare.h"
#include "wn_util.h"
#include "pu_info.h"
#include "dsl_accumulation_opt.h"
#include "reduc.h"
#include "dep_graph.h"
#include "ir_bwrite.h"
#include "glob.h"

/* Publish a native snapshot in a child, following the existing ir_tools
 * checkpoint protocol. The writer's process-local and PU subsection state
 * cannot leak into the live producer; failed snapshots never replace output. */
BOOL
BE_WN_compare_checkpoint(PU_Info *pu, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0) {
        PU_Info image = *pu;
        Irb_File_Name = temporary;
        if (Open_Output_Info(Irb_File_Name) == NULL)
            _exit(1);
        Write_PU_Info(&image);
        Write_Global_Info(&image);
        Close_Output_Info();
        if (link(temporary, path) != 0)
            _exit(1);
        _exit(unlink(temporary) == 0 ? 0 : 1);
    }
    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    return waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0;
}

/* The linked matcher needs a driver-owned parent-map identity, never a stub
 * matching algorithm. The tested edge-free address graphs need no parent walk. */
WN_MAP Parent_Map = WN_MAP_UNDEFINED;
static UINT64 expression_calls = 0;
static UINT64 tree_calls = 0;

/* GNU ld resolves these declarations to the unchanged production service. */
extern "C" BE_WN_COMPARE_RESULT __real_BE_WN_compare_expressions
    (WN *, WN *, FILE *, UINT64);
/* The tree wrapper likewise delegates, rather than duplicating comparison. */
extern "C" BE_WN_COMPARE_RESULT __real_BE_WN_compare_trees
    (WN *, WN *, FILE *, UINT64);

/* Observe expression entry from direct tests and REDUCTION_MANAGER::Build. */
extern "C" BE_WN_COMPARE_RESULT
__wrap_BE_WN_compare_expressions(WN *left, WN *right, FILE *file, UINT64 limit)
{
    ++expression_calls;
    return __real_BE_WN_compare_expressions(left, right, file, limit);
}

/* Observe the real VHO verifier's entry without altering its disposition. */
extern "C" BE_WN_COMPARE_RESULT
__wrap_BE_WN_compare_trees(WN *left, WN *right, FILE *file, UINT64 limit)
{
    ++tree_calls;
    return __real_BE_WN_compare_trees(left, right, file, limit);
}

/* Keep each case and caller result in a compact fixture trace. */
static BOOL
BE_WN_test_result(FILE *file, const char *name, BOOL passed)
{
    fprintf(file, "MP01 1 CASE %s %s\n", name, passed ? "pass" : "fail");
    return passed;
}

/* Create an unfurled typed expression so operand-order tests do not depend
 * on construction-time simplification of constant arithmetic. */
static WN *
BE_WN_test_expression(INT64 first, INT64 second)
{
    WN *expression = WN_Create(OPC_I4SUB, 2);
    WN_kid0(expression) = WN_Intconst(MTYPE_I4, first);
    WN_kid1(expression) = WN_Intconst(MTYPE_I4, second);
    return expression;
}

/* Exercise shared failures on readable native nodes. Restore deliberately
 * malformed ownership before deleting any tree; no invalid pointer is used. */
static BOOL
BE_WN_test_robustness(FILE *file)
{
    WN *left = BE_WN_test_expression(7, 3);
    WN *right = WN_COPY_Tree(left);
    BOOL ok = BE_WN_test_result(file, "expression_equal",
        BE_WN_compare_expressions(left, right, file) == BE_WN_COMPARE_EQUAL);
    ok &= BE_WN_test_result(file, "node_budget",
        BE_WN_compare_expressions(left, right, file, 1) == BE_WN_COMPARE_LIMIT);
    WN_const_val(WN_kid0(right)) = 8;
    ok &= BE_WN_test_result(file, "constant_mismatch",
        BE_WN_compare_expressions(left, right, file) == BE_WN_COMPARE_DIFFERENT);
    WN_const_val(WN_kid0(right)) = 7;
    WN *kid0 = WN_kid0(right);
    WN_kid0(right) = WN_kid1(right);
    WN_kid1(right) = kid0;
    ok &= BE_WN_test_result(file, "operand_order",
        BE_WN_compare_expressions(left, right, file) == BE_WN_COMPARE_DIFFERENT);
    WN_DELETE_Tree(right);
    right = WN_Create(OPC_I8SUB, 2);
    WN_kid0(right) = WN_Intconst(MTYPE_I8, 7);
    WN_kid1(right) = WN_Intconst(MTYPE_I8, 3);
    ok &= BE_WN_test_result(file, "type_mismatch",
        BE_WN_compare_expressions(left, right, file) == BE_WN_COMPARE_DIFFERENT);
    WN_DELETE_Tree(right);
    WN_DELETE_Tree(left);

    left = BE_WN_test_expression(7, 7);
    right = WN_COPY_Tree(left);
    WN *saved_left = WN_kid1(left);
    WN *saved_right = WN_kid1(right);
    WN_kid1(left) = WN_kid0(left);
    WN_kid1(right) = WN_kid0(right);
    ok &= BE_WN_test_result(file, "repeated_nodes",
        BE_WN_compare_trees(left, right, file) == BE_WN_COMPARE_MALFORMED);
    WN_kid1(left) = saved_left;
    WN_kid1(right) = saved_right;
    saved_left = WN_kid0(left);
    saved_right = WN_kid0(right);
    WN_kid0(left) = left;
    WN_kid0(right) = right;
    ok &= BE_WN_test_result(file, "cyclic_kids",
        BE_WN_compare_trees(left, right, file) == BE_WN_COMPARE_MALFORMED);
    WN_kid0(left) = saved_left;
    WN_kid0(right) = saved_right;
    WN_DELETE_Tree(left);
    WN_DELETE_Tree(right);

    left = WN_CreateBlock();
    right = WN_CreateBlock();
    ok &= BE_WN_test_result(file, "empty_blocks",
        BE_WN_compare_trees(left, right, file) == BE_WN_COMPARE_EQUAL);
    ok &= BE_WN_test_result(file, "null_roots",
        BE_WN_compare_trees(NULL, NULL, file) == BE_WN_COMPARE_MALFORMED);
    ok &= BE_WN_test_result(file, "expression_block_root",
        BE_WN_compare_expressions(left, right, file) == BE_WN_COMPARE_UNSUPPORTED);
    WN_DELETE_Tree(left);
    WN_DELETE_Tree(right);
    left = DSL_WN_Create_Opcode_Marker(DSL_OPCODE_COMMON_ADD, 1, "");
    right = DSL_WN_Create_Opcode_Marker(DSL_OPCODE_COMMON_ADD, 1, "");
    ok &= BE_WN_test_result(file, "logical_payload",
        left != NULL && right != NULL &&
        BE_WN_compare_trees(left, right, file) == BE_WN_COMPARE_UNSUPPORTED);
    if (left != NULL) WN_DELETE_Tree(left);
    if (right != NULL) WN_DELETE_Tree(right);
    return ok;
}

/* Build a native address with explicit, typed pointer arithmetic; symbols are
 * borrowed from the active producer PU, not inferred from textual names. */
static WN *
BE_WN_test_address(ST *base, INT64 offset)
{
    return WN_CreateExp2(OPCODE_make_op(OPR_ADD, Pointer_Mtype, MTYPE_V),
        WN_Ldid(Pointer_Mtype, 0, ST_st_idx(base), ST_type(base)),
        WN_Intconst(Pointer_Mtype, offset));
}

/* Execute actual indirect recurrence admission and prove its shared-service
 * call using ld wrapping. Missing dependence mapping still blocks admission. */
static BOOL
BE_WN_test_lno(const VHO_DSL_ACCUMULATION_BINDING &binding, FILE *file)
{
    BOOL ok = TRUE;
    /* WN maps inspect pool metadata; the malloc sentinel is not a map pool. */
    MEM_POOL pool;
    MEM_POOL_Initialize(&pool, "mp01_lno_maps", TRUE);
    MEM_POOL_Push(&pool);
    for (UINT32 test = 0; test < 4; ++test) {
        fprintf(file, "MP01 1 LNO_BEGIN %u\n", test);
        WN *load = WN_Iload(MTYPE_F4, 0, MTYPE_To_TY(MTYPE_F4),
            BE_WN_test_address(test == 2 ? binding.b : binding.a, test == 1 ? 8 : 4));
        WN *store = WN_Istore(MTYPE_F4, 0, ST_type(binding.a),
            BE_WN_test_address(binding.a, 4),
            WN_CreateExp2(OPC_F4ADD, load, WN_Floatconst(MTYPE_F4, 1.0)));
        WN *block = WN_CreateBlock();
        WN_INSERT_BlockLast(block, store);
        WN_MAP map = WN_MAP_Create(&pool);
        {
            ARRAY_DIRECTED_GRAPH16 dependencies(8, 8, map, DEP_ARRAY_GRAPH);
            dependencies.Add_Vertex(load);
            if (test != 3)
                dependencies.Add_Vertex(store);
            REDUCTION_MANAGER reductions(&pool);
            UINT64 calls_before = expression_calls;
            fprintf(file, "MP01 1 LNO_BUILD %u\n", test);
            reductions.Build(block, FALSE, TRUE, &dependencies);
            BOOL admitted = reductions.Which_Reduction(store) == RED_ADD &&
                reductions.Which_Reduction(load) == RED_ADD;
            BOOL matched = admitted == (test == 0) && expression_calls > calls_before;
            fprintf(file, "MP01 1 LNO %u shared_calls=%llu admitted=%u\n", test,
                (unsigned long long)(expression_calls - calls_before), (unsigned)admitted);
            ok &= BE_WN_test_result(file, test == 0 ? "lno_matching_address" :
                test == 1 ? "lno_offset_mismatch" : test == 2 ? "lno_symbol_mismatch" :
                "lno_missing_dependence_vertex", matched);
        }
        WN_MAP_Delete(map);
        WN_DELETE_Tree(block);
    }
    MEM_POOL_Pop(&pool);
    MEM_POOL_Delete(&pool);
    return ok;
}

/* Verify real VHO bodies, then mutate/restore them to test exact structure and
 * refusal. No input body edit survives the fixture, including duplicate kids. */
static BOOL
BE_WN_test_vho(const VHO_DSL_ACCUMULATION *analysis,
    const VHO_DSL_ACCUMULATION_BINDING &binding, WN *body, FILE *file)
{
    UINT64 before = tree_calls;
    BOOL ok = VHO_DSL_accumulation_verify_f32(analysis, binding, body, NULL);
    ok &= tree_calls > before;
    ok = BE_WN_test_result(file, "vho_selected_body", ok);
    WN *bad = WN_COPY_Tree(body);
    WN *loop = WN_next(WN_next(WN_first(bad)));
    ++WN_const_val(WN_kid1(WN_end(loop)));
    before = tree_calls;
    ok &= BE_WN_test_result(file, "vho_changed_bound",
        !VHO_DSL_accumulation_verify_f32(analysis, binding, bad, NULL) && tree_calls > before);
    WN_DELETE_Tree(bad);
    bad = WN_COPY_Tree(body);
    WN_DELETE_FromBlock(bad, WN_next(WN_first(bad)));
    before = tree_calls;
    ok &= BE_WN_test_result(file, "vho_missing_reset",
        !VHO_DSL_accumulation_verify_f32(analysis, binding, bad, NULL) && tree_calls > before);
    WN_DELETE_Tree(bad);
    fprintf(file, "MP01 1 VHO shared_calls=%llu\n", (unsigned long long)(tree_calls - before));
    return ok;
}

/* Run shared robustness and the two production call paths in the producer's
 * active PU. Retain a trace and leave its selected body and numerical plan
 * unchanged; the producer continues its independent mapped-image checks. */
BOOL
BE_WN_compare_contract_test(PU_Info *pu, const VHO_DSL_ACCUMULATION *analysis,
    const VHO_DSL_ACCUMULATION_BINDING &binding, WN *body, FILE *trace)
{
    if (pu != Current_PU_Info || trace == NULL)
        return FALSE;
    setvbuf(trace, NULL, _IOLBF, 0);
    fprintf(trace, "# What it summarizes: MP01 shared robustness and real LNO/VHO comparison calls.\n");
    BOOL ok = BE_WN_test_robustness(trace);
    ok &= BE_WN_test_lno(binding, trace);
    ok &= BE_WN_test_vho(analysis, binding, body, trace);
    fprintf(trace, "MP01 1 RESULT %s expression_calls=%llu tree_calls=%llu native_gpu=no\n",
        ok ? "pass" : "fail", (unsigned long long)expression_calls,
        (unsigned long long)tree_calls);
    return ok;
}
