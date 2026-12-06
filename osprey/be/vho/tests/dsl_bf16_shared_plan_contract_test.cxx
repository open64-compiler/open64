/* Copyright (C) 2026 Open64 Project */
/* VHO HBT2 copied-store contract tests in detached caller-owned PU scope.
 * Exercise real tile/fetch create/verify APIs without WHIRL allocation, target
 * costing, executable selection or native materialization. Design:
 * doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include "dsl_fetch_pipeline.h"
#ifdef NDEBUG
#undef NDEBUG
#endif
#include <assert.h>
#include <string.h>

/* Supply dormant traditional diagnostic globals required by native linkage;
 * detached tests never configure the compiler or enter signal recovery. */
BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;
/* Satisfy the native diagnostic ABI; tests own no compiler output to clean. */
void Signal_Cleanup(INT signal) {}
/* No traditional error parameters are formatted by the detached API tests. */
const char *Host_Format_Parm(INT kind, MEM_PTR parameter) { return ""; }


struct DSL_COMPUTE_STORE_FIXTURE {
    DSL_TILE_SITE_RECORD tile_site;
    DSL_TILE_PLAN_RECORD tiles[2];
    DSL_TILE_STAGE_RECORD tile_stages[2];
    DSL_FETCH_SITE_RECORD fetch_site;
    DSL_FETCH_PLAN_RECORD plans[2];
    DSL_FETCH_RECORD operands[4];
    DSL_PIPELINE_STAGE_RECORD stages[5];
};

/* Prepare an independent literal baseline plus one finite compute topology.
 * Caller owns all rows; no links point outside the fixture and no compiler
 * state is accessed. Geometry choices model cooperative, wide and producer
 * requirements only, never precision/protocol/native correctness evidence. */
static void
DSL_test_initialize(DSL_COMPUTE_STORE_FIXTURE *fixture, UINT32 m, UINT32 n,
    UINT32 atom_n, UINT32 k, UINT32 slots, BOOL producer)
{
    memset(fixture, 0, sizeof(*fixture));
    DSL_TILE_SITE_RECORD &site = fixture->tile_site;
    site.id = site.owner_pu_st = site.semantic_node_id = site.semantic_value_id = 1;
    site.semantic_root_id = site.source_evolution_node_id = 1;
    site.first_tile_plan_id = site.baseline_plan_id = 1;
    site.tile_plan_count = 2;
    for (UINT32 index = 0; index < 2; ++index) {
        DSL_TILE_PLAN_RECORD &tile = fixture->tiles[index];
        tile.id = tile.candidate_id = tile.optimization_plan_id = index + 1;
        tile.site_id = tile.source_descriptor_ty = tile.source_evolution_node_id = 1;
        tile.first_stage_id = index + 1;
        tile.stage_count = 1;
        tile.target_profile_id = DSL_TARGET_PROFILE_NVIDIA_HOPPER;
        tile.problem_m = tile.problem_n = tile.problem_k = 1024;
        tile.edge_policy = DSL_TILE_EDGE_EXACT;
        tile.instruction_family = DSL_TILE_INSTRUCTION_SCALAR_FMA;
        tile.family = DSL_TILE_FAMILY_BASELINE;
        tile.result_evolution_node_id = 1;
        tile.flags = DSL_TILE_PLAN_FLAG_BASELINE;
        DSL_TILE_STAGE_RECORD &stage = fixture->tile_stages[index];
        stage.id = stage.tile_plan_id = index + 1;
        stage.phase = DSL_TILE_PHASE_P7_0_BASELINE;
        stage.level_kind = DSL_TILE_LEVEL_PROBLEM;
    }
    DSL_TILE_PLAN_RECORD &tile = fixture->tiles[1];
    tile.family = DSL_TILE_FAMILY_CUDA_64;
    tile.result_evolution_node_id = tile.evolution_edge_id = 2;
    tile.flags = DSL_TILE_PLAN_FLAG_COMPUTE_JOIN | DSL_TILE_PLAN_FLAG_PROVISIONAL;
    tile.legality = DSL_OPT_LEGALITY_UNKNOWN;
    tile.rejection_reason = DSL_OPT_REJECT_INCOMPLETE_ANALYSIS;
    tile.cta_m = m; tile.cta_n = n; tile.cta_k = k;
    tile.instruction_m = 64; tile.instruction_n = atom_n; tile.instruction_k = 16;
    tile.instruction_family = DSL_TILE_INSTRUCTION_WGMMA;
    tile.a_shared_stride = k;
    tile.maximum_buffer_stages = slots;
    tile.registers_per_thread = atom_n / 2;
    tile.threads_per_cta = (m / 64) * (n / atom_n) * 128 + (producer ? 32 : 0);
    tile.warps_per_cta = tile.threads_per_cta / 32;
    tile.shared_bytes_per_stage = (m + n) * k * 2;
    tile.smem_a_allocation_bytes = m * k * 2 * slots;
    tile.smem_b_allocation_bytes = n * k * 2 * slots;
    tile.smem_bank_count = 32; tile.smem_bank_word_bytes = 4;
    const BOOL tma = slots > 1;
    DSL_FETCH_SITE_RECORD &fetch_site = fixture->fetch_site;
    fetch_site.id = fetch_site.owner_pu_st = fetch_site.semantic_node_id = 1;
    fetch_site.semantic_value_id = fetch_site.tile_site_id = 1;
    fetch_site.selected_tile_plan_id = 2;
    fetch_site.first_pipeline_plan_id = fetch_site.baseline_plan_id = 1;
    fetch_site.pipeline_plan_count = 2;
    for (UINT32 index = 0; index < 2; ++index) {
        DSL_FETCH_PLAN_RECORD &plan = fixture->plans[index];
        plan.id = plan.candidate_id = plan.optimization_plan_id = index + 1;
        plan.site_id = 1; plan.tile_plan_id = 2;
        plan.target_profile_id = DSL_TARGET_PROFILE_NVIDIA_HOPPER;
        plan.engine = DSL_MEMORY_MOVEMENT_DEMAND;
        plan.first_fetch_id = index * 2 + 1; plan.fetch_count = 2;
        plan.first_stage_id = index + 1; plan.stage_count = 1;
        plan.issue_point = DSL_FETCH_ISSUE_CONSUMER;
        plan.edge_policy = DSL_TILE_EDGE_EXACT;
        plan.flags = DSL_FETCH_PLAN_FLAG_BASELINE;
        plan.raw_movement_cost = 6; plan.hidden_movement_cost = 2;
        plan.unhidden_movement_cost = 4;
    }
    DSL_FETCH_PLAN_RECORD &plan = fixture->plans[1];
    plan.engine = tma ? DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC : DSL_MEMORY_MOVEMENT_VECTOR;
    plan.stage_count = slots; plan.prefetch_distance = tma ? slots - 1 : 0;
    plan.issue_point = tma ? DSL_FETCH_ISSUE_PROLOGUE : DSL_FETCH_ISSUE_CONSUMER;
    plan.arrival_barrier = tma ? DSL_FETCH_BARRIER_ARRIVAL : DSL_FETCH_BARRIER_CTA;
    plan.wait_point = tma ? DSL_FETCH_WAIT_PIPELINE_STAGE : DSL_FETCH_WAIT_BEFORE_CONSUMER;
    plan.barrier_count = tma ? slots * (producer ? 2 : 1) : 1;
    plan.legality = DSL_OPT_LEGALITY_UNKNOWN;
    plan.rejection_reason = DSL_OPT_REJECT_INCOMPLETE_ANALYSIS;
    plan.flags = DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN | DSL_FETCH_PLAN_FLAG_PROVISIONAL |
        (tma ? DSL_FETCH_PLAN_FLAG_ASYNC : 0);
    plan.raw_movement_cost = plan.hidden_movement_cost =
        plan.unhidden_movement_cost = DSL_TILE_UNKNOWN_U64;
    const BOOL dynamic = tma && (m != 64 || n != 64 || slots > 2);
    plan.buffering_bytes = (m + n) * k * 2 * slots +
        (!tma ? 0 : dynamic ? 1024 : plan.barrier_count * 8);
    plan.buffering_capacity_bytes = 196608;
    plan.resources.model = 1;
    plan.resources.register_bytes_per_thread = atom_n / 2 * 4;
    plan.resources.register_capacity_per_thread = 1020;
    plan.resources.threads_per_cta = tile.threads_per_cta;
    plan.resources.thread_limit = 1024;
    plan.resources.shared_bytes = plan.buffering_bytes;
    plan.resources.shared_limit_bytes = plan.buffering_capacity_bytes;
    for (UINT32 index = 0; index < 4; ++index) {
        DSL_FETCH_RECORD &operand = fixture->operands[index];
        const BOOL compute = index >= 2;
        const UINT32 ordinal = index % 2;
        operand.id = index + 1; operand.pipeline_plan_id = compute ? 2 : 1;
        operand.operand_ordinal = ordinal; operand.value_id = ordinal + 1;
        operand.descriptor_ty = 1;
        operand.source_tier_kind = DSL_MEMORY_TIER_HBM;
        operand.destination_tier_kind = compute ? DSL_MEMORY_TIER_SHARED : DSL_MEMORY_TIER_REGISTER;
        operand.engine = compute ? plan.engine : DSL_MEMORY_MOVEMENT_DEMAND;
        operand.transaction_bytes = compute && tma ? 16 : 2;
        operand.minimum_alignment = compute && tma ? 16 : 2;
        operand.bytes_per_stage = (ordinal ? n : m) * k * 2;
        operand.source_evolution_node_id = ordinal + 1;
        operand.result_evolution_node_id = compute ? ordinal + 3 : ordinal + 1;
        operand.evolution_edge_id = compute ? ordinal + 1 : 0;
        if (compute) {
            operand.flags = DSL_FETCH_RECORD_FLAG_STAGED | DSL_FETCH_RECORD_FLAG_REQUIRES_BARRIER |
                (tma ? DSL_FETCH_RECORD_FLAG_ASYNC : 0);
            operand.rejection_reason = DSL_OPT_REJECT_INCOMPLETE_ANALYSIS;
            operand.raw_movement_cost = operand.hidden_movement_cost =
                operand.unhidden_movement_cost = DSL_TILE_UNKNOWN_U64;
        } else {
            operand.raw_movement_cost = 3; operand.hidden_movement_cost = 1;
            operand.unhidden_movement_cost = 2;
        }
    }
    for (UINT32 index = 0; index <= slots; ++index) {
        DSL_PIPELINE_STAGE_RECORD &stage = fixture->stages[index];
        stage.id = index + 1;
        stage.pipeline_plan_id = index ? 2 : 1;
        stage.ordinal = stage.buffer_slot = index ? index - 1 : 0;
        const DSL_FETCH_PLAN_RECORD &owner = fixture->plans[index ? 1 : 0];
        stage.prefetch_distance = owner.prefetch_distance;
        stage.issue_point = owner.issue_point;
        stage.arrival_barrier = owner.arrival_barrier;
        stage.wait_point = owner.wait_point;
    }
}

/* Invoke the real tile copied-store API and check caller-input preservation.
 * Success owns and destroys its copy; rejection must expose no store. The
 * baseline-only mode proves the historical regular path still stands alone. */
static void
DSL_test_tile(const DSL_COMPUTE_STORE_FIXTURE &fixture, BOOL expected, BOOL baseline_only = FALSE)
{
    const DSL_COMPUTE_STORE_FIXTURE before = fixture;
    DSL_TILE_PLAN_IR_CREATE_INFO info = {};
    info.owner_pu_st = 1; info.sites = &fixture.tile_site; info.site_count = 1;
    DSL_TILE_SITE_RECORD site = fixture.tile_site;
    if (baseline_only) site.tile_plan_count = 1;
    info.sites = &site;
    info.plans = fixture.tiles; info.plan_count = baseline_only ? 1 : 2;
    info.stages = fixture.tile_stages; info.stage_count = info.plan_count;
    DSL_TILE_PLAN_IR *store = DSL_tile_plan_ir_create(&info, NULL);
    assert((store != NULL) == (expected != FALSE));
    if (store) {
        assert(DSL_tile_plan_ir_verify(store, stderr));
        DSL_TILE_PLAN_RECORD copy;
        assert(DSL_tile_plan_ir_get_plan(store, info.plan_count, &copy));
        assert(!memcmp(&copy, &fixture.tiles[info.plan_count - 1], sizeof(copy)));
        DSL_tile_plan_ir_destroy(store);
    }
    assert(!memcmp(&before, &fixture, sizeof(before)));
}

/* Invoke the real fetch store; preserve UNKNOWN costs and all baseline rows
 * in copied output rather than substituting zero. Reject without caller mutation
 * and destroy each successful store; no live compiler context is initialized. */
static void
DSL_test_fetch(const DSL_COMPUTE_STORE_FIXTURE &fixture, BOOL expected, BOOL baseline_only = FALSE)
{
    const DSL_COMPUTE_STORE_FIXTURE before = fixture;
    DSL_FETCH_PIPELINE_IR_CREATE_INFO info = {};
    DSL_FETCH_SITE_RECORD site = fixture.fetch_site;
    if (baseline_only) site.pipeline_plan_count = 1;
    info.owner_pu_st = 1; info.sites = &site; info.site_count = 1;
    info.plans = fixture.plans; info.plan_count = baseline_only ? 1 : 2;
    info.fetches = fixture.operands; info.fetch_count = baseline_only ? 2 : 4;
    info.stages = fixture.stages;
    info.stage_count = baseline_only ? 1 :
        (fixture.plans[1].stage_count <= 4 ? fixture.plans[1].stage_count + 1 : 5);
    DSL_FETCH_PIPELINE_IR *store = DSL_fetch_pipeline_ir_create(&info, NULL);
    assert((store != NULL) == (expected != FALSE));
    if (store) {
        assert(DSL_fetch_pipeline_ir_verify(store, stderr));
        DSL_FETCH_PLAN_RECORD copy;
        assert(DSL_fetch_pipeline_ir_get_plan(store, info.plan_count, &copy));
        assert(!memcmp(&copy, &fixture.plans[info.plan_count - 1], sizeof(copy)));
        DSL_FETCH_RECORD operand;
        assert(DSL_fetch_pipeline_ir_get_fetch(store, 1, &operand));
        assert(!memcmp(&operand, &fixture.operands[0], sizeof(operand)));
        DSL_fetch_pipeline_ir_destroy(store);
    }
    assert(!memcmp(&before, &fixture, sizeof(before)));
}

/* Check every supported storage topology and mutations at its authority,
 * geometry and accounting boundaries. Assertions are fixture expectations;
 * negative inputs still exercise production release-build rejection paths. */
int main()
{
    assert(DSL_TILE_INSTRUCTION_WGMMA == 3);
    assert(DSL_TILE_PLAN_FLAG_COMPUTE_JOIN == 0x80);
    assert(DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN == 0x40);
    assert(!strcmp(DSL_tile_instruction_name(3), "wgmma"));
    const UINT32 recipes[][6] = {
        {64,64,64,16,1,0}, {64,64,64,64,1,0},
        {64,64,64,64,2,0}, {64,64,64,64,2,1},
        {64,64,64,64,3,1}, {64,64,64,64,4,1},
        {64,128,128,64,2,0}, {128,64,64,64,2,0}, {128,128,64,64,2,0}
    };
    UINT32 rejected = 0;
    for (UINT32 recipe = 0; recipe < sizeof(recipes) / sizeof(recipes[0]); ++recipe) {
        DSL_COMPUTE_STORE_FIXTURE valid;
        const UINT32 *recipe_fields = recipes[recipe];
        DSL_test_initialize(&valid, recipe_fields[0], recipe_fields[1], recipe_fields[2],
            recipe_fields[3], recipe_fields[4], recipe_fields[5]);
        DSL_test_tile(valid, TRUE); DSL_test_fetch(valid, TRUE);
        DSL_test_tile(valid, TRUE, TRUE); DSL_test_fetch(valid, TRUE, TRUE);
        for (UINT32 fault = 0; fault < 21; ++fault) {
            DSL_COMPUTE_STORE_FIXTURE bad = valid;
            DSL_TILE_PLAN_RECORD &tile = bad.tiles[1];
            switch (fault) {
            case 0: tile.flags &= ~DSL_TILE_PLAN_FLAG_COMPUTE_JOIN; break;
            case 1: tile.flags |= DSL_TILE_PLAN_FLAG_BASELINE; break;
            case 2: tile.flags &= ~DSL_TILE_PLAN_FLAG_PROVISIONAL; break;
            case 3: tile.flags |= DSL_TILE_PLAN_FLAG_SEMANTICS_PRESERVING; break;
            case 4: tile.legality = DSL_OPT_LEGALITY_PROVEN; break;
            case 5: tile.rejection_reason = DSL_OPT_REJECT_NONE; break;
            case 6: bad.tile_site.selected_plan_id = 2; break;
            case 7: tile.instruction_family = DSL_TILE_INSTRUCTION_VECTOR_FMA; break;
            case 8: tile.instruction_m = 32; break;
            case 9: tile.cta_k = 32; break;
            case 10: tile.cta_m = 96; break;
            case 11: tile.threads_per_cta++; break;
            case 12: tile.maximum_buffer_stages = 5; break;
            case 13: tile.smem_a_allocation_bytes++; break;
            case 14: tile.shared_bytes_per_stage++; break;
            case 15: tile.problem_k = 1025; break;
            case 16: bad.tiles[0].flags |= DSL_TILE_PLAN_FLAG_COMPUTE_JOIN; break;
            case 17: tile.instruction_n = 0; break;
            case 18: tile.cta_m = 0; break;
            case 19: bad.tile_site.selected_plan_id = 1; break;
            case 20: tile.problem_m = (UINT64)1 << 40; break;
            }
            DSL_test_tile(bad, FALSE); ++rejected;
        }
        for (UINT32 fault = 0; fault < 24; ++fault) {
            DSL_COMPUTE_STORE_FIXTURE bad = valid;
            DSL_FETCH_PLAN_RECORD &plan = bad.plans[1];
            switch (fault) {
            case 0: plan.flags &= ~DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN; break;
            case 1: plan.flags |= DSL_FETCH_PLAN_FLAG_BASELINE; break;
            case 2: plan.flags &= ~DSL_FETCH_PLAN_FLAG_PROVISIONAL; break;
            case 3: plan.flags |= DSL_FETCH_PLAN_FLAG_SEMANTICS_PRESERVING; break;
            case 4: plan.flags |= DSL_FETCH_PLAN_FLAG_DIRECT; break;
            case 5: plan.flags |= DSL_FETCH_PLAN_FLAG_RETAIN_B; break;
            case 6: plan.legality = DSL_OPT_LEGALITY_PROVEN; break;
            case 7: plan.rejection_reason = DSL_OPT_REJECT_NONE; break;
            case 8: bad.fetch_site.selected_plan_id = 2; break;
            case 9: plan.raw_movement_cost = 0; break;
            case 10: plan.raw_movement_cost = plan.hidden_movement_cost = plan.unhidden_movement_cost = 0; break;
            case 11: bad.operands[2].raw_movement_cost = 0; break;
            case 12: bad.operands[3].raw_movement_cost = bad.operands[3].hidden_movement_cost = bad.operands[3].unhidden_movement_cost = 0; break;
            case 13: bad.plans[0].raw_movement_cost = bad.plans[0].hidden_movement_cost = bad.plans[0].unhidden_movement_cost = DSL_TILE_UNKNOWN_U64; break;
            case 14: plan.stage_count = 5; break;
            case 15: plan.barrier_count = 0; break;
            case 16: plan.buffering_bytes++; plan.resources.shared_bytes++; break;
            case 17: bad.operands[2].minimum_alignment = 1; break;
            case 18: bad.operands[2].bytes_per_stage++; break;
            case 19: bad.operands[2].destination_tier_kind = DSL_MEMORY_TIER_REGISTER; break;
            case 20: bad.plans[0].flags |= DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN; break;
            case 21: bad.fetch_site.selected_plan_id = 1; break;
            case 22: bad.operands[2].source_evolution_node_id = 0; break;
            case 23: plan.resources.threads_per_cta++; break;
            }
            DSL_test_fetch(bad, FALSE); ++rejected;
        }
    }
    DSL_COMPUTE_STORE_FIXTURE fixture;
    DSL_test_initialize(&fixture, 64,64,64,16,1,FALSE);
    /* Main factory's zero-cost copied demand baseline remains ordinary. */
    fixture.tiles[0] = fixture.tiles[1];
    fixture.tiles[0].id = fixture.tiles[0].candidate_id = fixture.tiles[0].optimization_plan_id = 1;
    fixture.tiles[0].first_stage_id = 1;
    fixture.tiles[0].family = DSL_TILE_FAMILY_BASELINE;
    fixture.tiles[0].flags = DSL_TILE_PLAN_FLAG_BASELINE;
    fixture.tiles[0].instruction_family = DSL_TILE_INSTRUCTION_SCALAR_FMA;
    fixture.tiles[0].result_evolution_node_id = fixture.tiles[0].source_evolution_node_id;
    fixture.tiles[0].evolution_edge_id = 0;
    fixture.plans[0].raw_movement_cost = fixture.plans[0].hidden_movement_cost =
        fixture.plans[0].unhidden_movement_cost = 0;
    for (UINT32 index = 0; index < 2; ++index)
        fixture.operands[index].raw_movement_cost = fixture.operands[index].hidden_movement_cost =
            fixture.operands[index].unhidden_movement_cost = 0;
    DSL_test_tile(fixture, TRUE); DSL_test_fetch(fixture, TRUE);
    /* The old ordinary selected vector alternative remains a known-cost row. */
    fixture.tiles[1].flags = DSL_TILE_PLAN_FLAG_PROVISIONAL;
    fixture.tiles[1].instruction_family = DSL_TILE_INSTRUCTION_VECTOR_FMA;
    fixture.tiles[1].smem_bank_count = 0;
    fixture.tile_site.selected_plan_id = 2;
    DSL_test_tile(fixture, TRUE);
    fixture.plans[1].flags = DSL_FETCH_PLAN_FLAG_PROVISIONAL;
    fixture.plans[1].raw_movement_cost = 6;
    fixture.plans[1].hidden_movement_cost = 2;
    fixture.plans[1].unhidden_movement_cost = 4;
    for (UINT32 index = 2; index < 4; ++index) {
        fixture.operands[index].raw_movement_cost = 3;
        fixture.operands[index].hidden_movement_cost = 1;
        fixture.operands[index].unhidden_movement_cost = 2;
    }
    fixture.fetch_site.selected_plan_id = 2;
    DSL_test_fetch(fixture, TRUE);
    /* A wrapped known triple and wrapped cross-operand aggregate must fail. */
    fixture.plans[1].raw_movement_cost = 0;
    fixture.plans[1].hidden_movement_cost = DSL_TILE_UNKNOWN_U64 - 1;
    fixture.plans[1].unhidden_movement_cost = 2;
    DSL_test_fetch(fixture, FALSE); ++rejected;
    fixture.plans[1].hidden_movement_cost = 0;
    fixture.plans[1].unhidden_movement_cost = 0;
    for (UINT32 index = 2; index < 4; ++index) {
        fixture.operands[index].raw_movement_cost = (UINT64)1 << 63;
        fixture.operands[index].hidden_movement_cost = 0;
        fixture.operands[index].unhidden_movement_cost = (UINT64)1 << 63;
    }
    DSL_test_fetch(fixture, FALSE); ++rejected;
    printf("HBT2 shared stores: 9 compute topologies, baseline/ordinary compatibility, %u rejects PASS\n", rejected);
    return 0;
}
