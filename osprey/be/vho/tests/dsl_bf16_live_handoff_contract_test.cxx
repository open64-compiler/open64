/* Copyright (C) 2026 Open64 Project */
/* VHO HBT2 live-PU negative handoff fixture. Reopen a frozen source image in
 * driver-owned scope, prepare an admitted detached plan, run the HBT3 shadow
 * catalog without source/table mutation, and prove selected-device rejection
 * precedes native allocation/mutation. No valid device materialization or GPU
 * execution is requested. Design:
 * doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include <stdio.h>
#include <string.h>
#include <set>
#include <vector>
#include "defs.h"
#include "config.h"
#include "config_dsl.h"
#include "config_opt.h"
#include "config_targ_opt.h"
#include "controls.h"
#include "tracing.h"
#include "dsl_gpu_profile.h"
#include "dsl_lower.h"
#include "dsl_image_service.h"
#include "erglob.h"
#include "errors.h"
#include "err_host.tab"
#include "wn.h"
#include "elf.h"
#include "ir_bread.h"
#include "ir_reader.h"
#include "mempool.h"
#include "pu_info.h"
#include "stab.h"
#ifdef NDEBUG
#undef NDEBUG
#endif
#include <assert.h>

/* Dormant traditional diagnostic ABI, matching standalone native fixtures. */
BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;

/* Satisfy linked diagnostic cleanup; this standalone fixture owns no driver
 * outputs or external resources requiring signal-time publication/rollback. */
void Signal_Cleanup(INT signal)
{
    (void)signal;
}

/* Supply the linked traditional error formatter without interpreting host
 * payloads. Normal assertions diagnose fixture failures independently. */
const char *Host_Format_Parm(INT kind, MEM_PTR parameter)
{
    (void)kind;
    (void)parameter;
    return "";
}

struct DSL_BF16_LIVE_WN_IMAGE {
    void *address;
    std::vector<unsigned char> bytes;
};

struct DSL_BF16_LIVE_STATE {
    SYMTAB_IDX level;
    PU *pu;
    PU_Info *info;
    WN_MAP_TAB *map;
    WN *tree;
    BOOL fast_math;
    INT32 roundoff, ieee;
    std::vector<UINT32> counts;
    std::vector<DSL_BF16_LIVE_WN_IMAGE> nodes;
};

/* Initialize the normal mapped-image reader without frontend construction.
 * The caller subsequently opens one frozen single-PU input and owns its local
 * reader pools until all borrowed source/tree snapshots are no longer used. */
static void DSL_bf16_live_initialize()
{
    MEM_Initialize();
    Set_Error_Tables(Phases, host_errlist);
    Init_Error_Handler(10);
    Set_Error_File(NULL);
    Set_Error_Line(ERROR_LINE_UNKNOWN);
    Preconfigure();
    Init_Controls_Tbl();
    ABI_Name = "n64";
    Configure();
    Initialize_Symbol_Tables(FALSE);
    New_Scope(GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);
}

/* Retain every original WN allocation's complete byte image, including
 * statement links, source positions and kid pointers. This snapshots a verified
 * strict tree using the current implementation's size API, never a historical
 * physical-size assumption. No WN copy or compiler table allocation occurs. */
static void DSL_bf16_live_capture_WN(WN *wn,
    std::set<WN *> *seen, std::vector<DSL_BF16_LIVE_WN_IMAGE> *nodes)
{
    assert(wn && seen->insert(wn).second);
    DSL_BF16_LIVE_WN_IMAGE image;
    const INT32 size = WN_Size_and_StartAddress(wn, &image.address);
    assert(size > 0 && image.address);
    const unsigned char *first = (const unsigned char *)image.address;
    image.bytes.assign(first, first + size);
    nodes->push_back(image);
    if (WN_operator(wn) == OPR_BLOCK) {
        for (WN *stmt = WN_first(wn); stmt; stmt = WN_next(stmt))
            DSL_bf16_live_capture_WN(stmt, seen, nodes);
    } else {
        for (INT32 index = 0; index < WN_kid_count(wn); ++index)
            DSL_bf16_live_capture_WN(WN_kid(wn, index), seen, nodes);
    }
}

/* Capture active scope and native/managed table counts before one preflight.
 * Standard heap vectors own the evidence; they do not add compiler IR, types,
 * symbols or mapped rows. Required local tables already exist after reading. */
static DSL_BF16_LIVE_STATE DSL_bf16_live_snapshot()
{
    DSL_BF16_LIVE_STATE state;
    state.level = CURRENT_SYMTAB;
    state.pu = Current_pu;
    state.info = Current_PU_Info;
    state.map = Current_Map_Tab;
    state.tree = PU_Info_tree_ptr(state.info);
    state.fast_math = OPT_Fast_Math;
    state.roundoff = Roundoff_Level;
    state.ieee = IEEE_Arithmetic;
    const UINT32 counts[] = {
        ST_Table_Size(GLOBAL_SYMTAB), ST_Table_Size(CURRENT_SYMTAB),
        TY_Table_Size(), PU_Table_Size(), TYLIST_Table_Size(),
        FLD_Table_Size(), ARB_Table_Size(), TCON_Table_Size(),
        LABEL_Table_Size(CURRENT_SYMTAB), PREG_Table_Size(CURRENT_SYMTAB),
        INITO_Table_Size(CURRENT_SYMTAB), ST_ATTR_Table_Size(CURRENT_SYMTAB),
        DSL_IR_Image_Node_Count(), DSL_IR_Image_Value_Count(),
        DSL_IR_Image_Attribute_Count(), DSL_IR_Image_Value_Reference_Count(),
        DSL_IR_Image_Opcode_Descriptor_Count(), DSL_Call_Image_PU_Identity_Count()
    };
    state.counts.assign(counts, counts + sizeof(counts) / sizeof(counts[0]));
    std::set<WN *> seen;
    DSL_bf16_live_capture_WN(state.tree, &seen, &state.nodes);
    return state;
}

/* Compare every retained native/managed count, context binding and original
 * source allocation. Use byte identity only for one unchanged live object,
 * never as cross-image semantic equality or as a persisted WN format. */
static void DSL_bf16_live_assert_unchanged(const DSL_BF16_LIVE_STATE &before)
{
    const DSL_BF16_LIVE_STATE after = DSL_bf16_live_snapshot();
    assert(before.level == after.level && before.pu == after.pu &&
        before.info == after.info && before.map == after.map && before.tree == after.tree);
    assert(before.fast_math == after.fast_math && before.roundoff == after.roundoff &&
        before.ieee == after.ieee && before.counts == after.counts);
    assert(before.nodes.size() == after.nodes.size());
    for (size_t index = 0; index < before.nodes.size(); ++index) {
        const DSL_BF16_LIVE_WN_IMAGE &left = before.nodes[index];
        const DSL_BF16_LIVE_WN_IMAGE &right = after.nodes[index];
        assert(left.address == right.address && left.bytes == right.bytes);
    }
}

/* Exercise selected-device rejection against the actual active source PU.
 * The plan and source stay borrowed; FALSE must preserve the selected output
 * sentinel and allocate no compiler state. An unexpected materialization fails
 * immediately rather than being treated as valid negative-case evidence. */
static void DSL_bf16_live_reject(const DSL_BF16_FIXED_PLAN &plan, const char *name)
{
    const DSL_BF16_FIXED_PLAN saved = plan;
    const DSL_BF16_LIVE_STATE before = DSL_bf16_live_snapshot();
    BOOL selected = TRUE;
    PU_Info *device = VHO_DSL_bf16_gemm_selected_device(plan, &selected, stderr);
    assert(device == NULL && selected == TRUE);
    assert(!memcmp(&saved, &plan, sizeof(plan)));
    DSL_bf16_live_assert_unchanged(before);
    printf("HBT2 live handoff rejected=%s source_unchanged=1 tables_unchanged=1\n", name);
}

/* Load a frozen BF16 source plus pinned profile, prepare one valid base K16
 * plan, exercise valid shadow catalogs and table/source isolation, then reject
 * malformed/stale device handoffs. Arguments are input.B,
 * profile.json, profile SHA256 and its declared CUDA/PTX toolchain. Preparation
 * proves admission without constructing a valid device; source/options/context
 * mutations are temporary and restored before reader teardown. */
int main(int argc, char **argv)
{
    assert(argc == 5);
    DSL_bf16_live_initialize();
    void *input = Open_Input_Info(argv[1]);
    assert(input && input != (void *)-1);
    INT32 count = 0;
    PU_Info *source = Read_Global_Info(&count);
    assert(source && count == 1 && !PU_Info_next(source) && !PU_Info_child(source));
    IR_reader_init();
    MEM_POOL_Push(MEM_pu_nz_pool_ptr);
    MEM_POOL_Push(MEM_pu_pool_ptr);
    Read_Local_Info(MEM_pu_nz_pool_ptr, source);
    Current_PU_Info = source;
    Current_pu = &PU_Info_pu(source);
    Current_Map_Tab = PU_Info_maptab(source);

    // Resolve only declared profile evidence, never probe hardware or create
    // a second PU. The test process owns the context through all rechecks.
    DSL_HARDWARE_TARGET_SELECTION target;
    assert(DSL_hardware_target_resolve("sm_90a", "h20_96gb", &target, stderr));
    DSL_GPU_DEVICE_CONTEXT_OWNER imported, identity_only;
    assert(DSL_gpu_profile_resolve(target, argv[2], argv[3], argv[4], &imported, stderr));
    assert(DSL_gpu_profile_resolve(target, NULL, NULL, NULL, &identity_only, stderr));
    VHO_DSL_GPU_Context = imported.Context();
    char compute[] = "hopper_wgmma";
    char changed_compute[] = "hopper_wgmma_register_accumulators";
    VHO_DSL_GEMM_Compute = compute;
    VHO_DSL_GEMM_Compute_Checkpoint = NULL;
    VHO_DSL_gemm_pack_output_stores = FALSE;
    Opt_Level = 3;

    VHO_DSL_BF16_GEMM_SOURCE facts;
    assert(VHO_DSL_bf16_gemm_source(source, &facts, stderr));
    const DSL_BF16_LIVE_STATE initial = DSL_bf16_live_snapshot();
    DSL_BF16_FIXED_PLAN plan;
    assert(VHO_DSL_bf16_gemm_plan(facts, &plan, stderr));
    assert(plan.wgmma == 1 && plan.request == 1 && !plan.schedule.register_fragment &&
        plan.tiles[1].cta_k == 16 && plan.source.precision.effective.permissions == 0);
    DSL_bf16_live_assert_unchanged(initial);

    // HBT3 enumerates only detached candidates. Snapshot the whole active PU,
    // managed/native table census, controls and sealed context around the actual
    // production loop, including a truncated request and lower-level no-op.
    Set_Trace(TP_WOPT2, AI_OPT_TRACE_FLAG);
    VHO_DSL_AI_Opt_Trace = TRUE;
    FILE *saved_trace = TFile;
    FILE *shadow_trace = tmpfile(); assert(shadow_trace);
    Set_Trace_File_internal(shadow_trace);
    DSL_H3_SEARCH shadow_owner;
    VHO_DSL_bf16_gemm_shadow(plan, &shadow_owner);
    assert(shadow_owner.Proposals() == 15 && shadow_owner.Unique() == (facts.m == 128 ? 2u : 15u));
    DSL_bf16_live_assert_unchanged(initial);
    assert(VHO_DSL_GEMM_Compute == compute && !VHO_DSL_gemm_pack_output_stores && VHO_DSL_GPU_Context == imported.Context());
    std::string budget_reason; DSL_H3_SEARCH truncated;
    assert(truncated.Configure_shadow_budget(1,1,16777216,1000000,budget_reason));
    VHO_DSL_bf16_gemm_shadow(plan,&truncated);
    assert(truncated.Unique() == 1 && truncated.Proposals() == 2);
    DSL_bf16_live_assert_unchanged(initial);
    Opt_Level = 2; DSL_H3_SEARCH lower_level;
    VHO_DSL_bf16_gemm_shadow(plan,&lower_level);
    assert(!lower_level.Proposals()); Opt_Level = 3;
    DSL_bf16_live_assert_unchanged(initial);
    rewind(shadow_trace); char line[4096]; UINT32 summaries = 0;
    while (fgets(line,sizeof(line),shadow_trace)) {
        fputs(line,stdout);
        if (strstr(line,"AI_BF16_SHADOW 1 SUMMARY")) ++summaries;
    }
    assert(summaries == 2);
    Set_Trace_File_internal(saved_trace); fclose(shadow_trace);
    VHO_DSL_AI_Opt_Trace = FALSE;

    // Malformed owned projections cannot cross the device allocation boundary.
    // Source extents, accepted span and P9 lineage must all bind the actual
    // source; even coordinated substitutions reject before any allocation.
    for (UINT32 fault = 0; fault < 23; ++fault) {
        DSL_BF16_FIXED_PLAN changed = plan;
        switch (fault) {
        case 0: changed.source.values[0]++; break;
        case 1: changed.source.descriptors[2]++; break;
        case 2: changed.source.owner_pu_st++; break;
        case 3: changed.source.semantic_node_id++; break;
        case 4: changed.source.precision.generation++; break;
        case 5: changed.stamp.context[0] ^= 1; break;
        case 6: changed.compute.id = 0; break;
        case 7: changed.disposition.status = 0; break;
        case 8: changed.tile_site.selected_plan_id = 2; break;
        case 9: changed.movements[1].raw_movement_cost = 0; break;
        case 10: changed.schedule.slots = 5; break;
        case 11: changed.source.mapped_source_identity ^= 1; break;
        case 12: changed.source.precision.effective.permissions = DSL_ACC_PERMISSION_REASSOCIATE; break;
        case 13: changed.tiles[1].problem_m /= 2; break;
        case 14: changed.tiles[1].problem_n /= 2; break;
        case 15: changed.tiles[1].problem_k /= 2; break;
        case 16: changed.candidate.source_evolution_node_id = 0; break;
        case 17: changed.candidate.result_evolution_node_id++; break;
        case 18:
            changed.compute.semantic_node_id++;
            changed.tile_site.semantic_node_id++;
            changed.fetch_site.semantic_node_id++;
            break;
        case 19:
            changed.precision.declared.maximum_span *= 2;
            changed.precision.effective.maximum_span *= 2;
            break;
        case 20:
            changed.tiles[1].source_evolution_node_id = 999;
            changed.candidate.source_evolution_node_id = 999;
            break;
        case 21: changed.tile_site.source_evolution_node_id++; break;
        case 22:
            changed.tiles[0].source_evolution_node_id = 999;
            changed.tiles[0].result_evolution_node_id = 999;
            break;
        }
        char name[40];
        snprintf(name, sizeof(name), "malformed_projection_%u", fault);
        DSL_bf16_live_reject(changed, name);
    }

    // Mutate actual current inputs, not just copies inside the plan. Each
    // rejection compares the state immediately before and after the call.
    VHO_DSL_gemm_pack_output_stores = TRUE;
    DSL_bf16_live_reject(plan, "current_pack_option");
    VHO_DSL_gemm_pack_output_stores = FALSE;
    VHO_DSL_GEMM_Compute = changed_compute;
    DSL_bf16_live_reject(plan, "current_compute_option");
    VHO_DSL_GEMM_Compute = NULL;
    DSL_bf16_live_reject(plan, "current_default_option");
    VHO_DSL_GEMM_Compute = compute;
    Opt_Level = 2;
    DSL_bf16_live_reject(plan, "current_optimization_level");
    Opt_Level = 3;
    VHO_DSL_GPU_Context = NULL;
    DSL_bf16_live_reject(plan, "current_missing_context");
    VHO_DSL_GPU_Context = identity_only.Context();
    DSL_bf16_live_reject(plan, "current_unimported_context");
    VHO_DSL_GPU_Context = imported.Context();
    WN *definition = WN_first(WN_func_body(PU_Info_tree_ptr(source)));
    const SRCPOS position = WN_Get_Linenum(definition);
    SRCPOS changed_position = position;
    SRCPOS_linenum(changed_position) = SRCPOS_linenum(position) == 1 ? 2 : 1;
    WN_Set_Linenum(definition, changed_position);
    DSL_bf16_live_reject(plan, "current_source_position");
    WN_Set_Linenum(definition, position);
    DSL_bf16_live_assert_unchanged(initial);

    printf("HBT2 live handoff negatives=30 source_unchanged=1 tables_unchanged=1 device_materializations=0 PASS\n");
    VHO_DSL_GPU_Context = NULL;
    VHO_DSL_GEMM_Compute = NULL;
    Free_Local_Info(source);
    Current_PU_Info = NULL;
    Current_pu = NULL;
    Current_Map_Tab = NULL;
    MEM_POOL_Pop(MEM_pu_pool_ptr);
    MEM_POOL_Pop(MEM_pu_nz_pool_ptr);
    Free_Input_Info();
    return 0;
}
