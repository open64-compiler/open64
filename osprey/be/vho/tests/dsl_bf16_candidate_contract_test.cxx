/* Copyright (C) 2026 Open64 Project */

/* VHO HBT1 detached precision/candidate boundary tests. Exercise production
 * APIs without initializing WHIRL, allocating tables or claiming GPU behavior.
 * Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include "dsl_compute_realization.h"
#include "dsl_typed_simt.h"
#include "../../../common/com/tests/dsl_compute_test_fixture.h"
#include <stddef.h>
#include <sys/mman.h>

struct DSL_BF16_TEST_CASE {
    DSL_COMPUTE_TEST_FIXTURE base;
    DSL_PRECISION_CONTRACT_RECORD precision;
    DSL_BF16_SCHEDULE_RECORD schedule;
    DSL_FETCH_SITE_RECORD site;
    DSL_FETCH_PLAN_RECORD movement;
    DSL_PIPELINE_STAGE_RECORD stages[4];
    DSL_FETCH_RECORD operands[2];
    DSL_BF16_CANDIDATE_LINKS candidate;

    /* Construct one independent finite recipe oracle from literal historical
     * geometry. No compiler context exists; borrowed links live in this case. */
    void Initialize(UINT32 recipe, BOOL pilot)
    {
        memset(this, 0, sizeof(*this));
        base.Initialize(2);
        if (recipe == 8) {
            DSL_COMPUTE_PROFILE_RECORD profile;
            assert(DSL_compute_profile_get(5, &profile));
            base.record.profile_id = profile.id;
            base.record.fragment_mapping = profile.fragment_mapping;
            base.tile.cta_n = base.tile.instruction_n = profile.instruction_n;
        }
        base.record.version = 2;
        base.record.numerical_acceptance_id = base.links.numerical_acceptance_id = DSL_BF16_MATMUL_V4_ACCEPTANCE;
        DSL_TILE_PLAN_RECORD &tile = base.tile;
        base.site.semantic_root_id = base.nodes[3].semantic_root_id;
        tile.source_descriptor_ty = base.nodes[3].descriptor_ty;
        tile.optimization_plan_id = base.record.plan_id;
        tile.result_evolution_node_id = base.record.result_node;
        tile.problem_m = tile.problem_n = pilot ? 128 : 1024;
        tile.problem_k = pilot ? 144 : 1024;
        tile.cta_k = recipe < 2 ? 16 : 64;
        if (recipe == 9 || recipe == 10) tile.cta_m = 128;
        if (recipe == 10) tile.cta_n = 128;
        const BOOL tma = recipe >= 3;
        schedule.register_fragment = recipe != 0;
        schedule.slots = tma ? 2 : 1;
        if (recipe == 5 || recipe == 6 || recipe == 7 || recipe >= 11) {
            schedule.slots = recipe >= 11 ? recipe - 9 : recipe - 3;
            schedule.producer_threads = 32;
            schedule.release_event = 6;
        }
        schedule.store_bits = recipe == 4 || recipe >= 11 ? 32 : 16;
        schedule.alignment_guard = schedule.store_bits == 32 ? 4 : 0;
        schedule.shared_alignment = tma ? 1024 : 16;
        schedule.swizzle_bytes = tma ? 128 : 0;
        schedule.profile_revision = 1;
        schedule.device_id = DSL_HARDWARE_DEVICE_H20_96GB;
        schedule.ptx = 900;
        schedule.toolkit = 13048;
        schedule.optimization_level = 3;
        tile.threads_per_cta = recipe == 9 ? 256 : recipe == 10 ? 512 : 128;
        tile.threads_per_cta += schedule.producer_threads;
        tile.warps_per_cta = tile.threads_per_cta / 32;
        tile.a_shared_stride = tile.cta_k;
        tile.registers_per_thread = recipe == 8 ? 64 : 32;
        tile.shared_bytes_per_stage = (tile.cta_m + tile.cta_n) * tile.cta_k * 2;
        tile.maximum_buffer_stages = schedule.slots;
        tile.smem_a_allocation_bytes = tile.cta_m * tile.cta_k * 2 * schedule.slots;
        tile.smem_b_allocation_bytes = tile.cta_n * tile.cta_k * 2 * schedule.slots;
        const UINT64 data = tile.shared_bytes_per_stage * schedule.slots;
        const BOOL dynamic = recipe == 6 || recipe == 7 || recipe == 8 || recipe == 9 || recipe == 10 || recipe >= 12;
        schedule.dynamic_shared_bytes = dynamic ? data : 0;
        base.resources.storage.shared_bytes = data + (!tma ? 0 : dynamic ? 1024 : schedule.producer_threads ? 32 : 16);
        base.resources.storage.shared_limit_bytes = 196608;
        base.resources.storage.threads_per_cta = tile.threads_per_cta;
        base.resources.storage.register_bytes_per_thread = tile.registers_per_thread * 4;
        base.numerical.maximum_span = tile.problem_k;
        base.numerical.output_format = DSL_ACC_FORMAT_BF16;
        base.numerical.evidence_kind = DSL_ACC_EVIDENCE_PUBLISHED;
        base.numerical.evidence_id = base.record.numerical_acceptance_id;
        base.fallback.output_format = DSL_ACC_FORMAT_BF16;
        assert(DSL_precision_contract_resolve(&base.numerical, base.record.numerical_acceptance_id,
            base.record.generation, &precision, stderr));
        site.id = 1;
        site.owner_pu_st = base.record.owner_pu_st;
        site.semantic_node_id = base.record.semantic_node_id;
        site.semantic_value_id = base.site.semantic_value_id;
        site.tile_site_id = tile.site_id;
        site.selected_tile_plan_id = tile.id;
        movement.id = 1;
        movement.optimization_plan_id = base.record.plan_id;
        movement.site_id = 1;
        movement.tile_plan_id = tile.id;
        movement.target_profile_id = tile.target_profile_id;
        movement.engine = tma ? DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC : DSL_MEMORY_MOVEMENT_VECTOR;
        movement.first_fetch_id = movement.first_stage_id = 1;
        movement.stage_count = schedule.slots;
        movement.prefetch_distance = tma ? schedule.slots - 1 : 0;
        movement.issue_point = tma ? DSL_FETCH_ISSUE_PROLOGUE : DSL_FETCH_ISSUE_CONSUMER;
        movement.arrival_barrier = tma ? DSL_FETCH_BARRIER_ARRIVAL : DSL_FETCH_BARRIER_CTA;
        movement.wait_point = tma ? DSL_FETCH_WAIT_PIPELINE_STAGE : DSL_FETCH_WAIT_BEFORE_CONSUMER;
        movement.edge_policy = DSL_TILE_EDGE_EXACT;
        movement.barrier_count = tma ? schedule.slots * (schedule.producer_threads ? 2 : 1) : 1;
        for (UINT32 index = 0; index < schedule.slots; ++index) {
            stages[index].id = index + 1;
            stages[index].pipeline_plan_id = movement.id;
            stages[index].ordinal = stages[index].buffer_slot = index;
            stages[index].prefetch_distance = movement.prefetch_distance;
            stages[index].issue_point = movement.issue_point;
            stages[index].arrival_barrier = movement.arrival_barrier;
            stages[index].wait_point = movement.wait_point;
        }
        movement.fetch_count = 2;
        movement.buffering_bytes = base.resources.storage.shared_bytes;
        movement.buffering_capacity_bytes = base.resources.storage.shared_limit_bytes;
        movement.resources = base.resources.storage;
        movement.flags = DSL_FETCH_PLAN_FLAG_PROVISIONAL | (tma ? DSL_FETCH_PLAN_FLAG_ASYNC : 0);
        movement.raw_movement_cost = movement.hidden_movement_cost = movement.unhidden_movement_cost = DSL_TILE_UNKNOWN_U64;
        for (UINT32 index = 0; index < 2; ++index) {
            DSL_FETCH_RECORD &operand = operands[index];
            operand.id = index + 1;
            operand.pipeline_plan_id = movement.id;
            operand.operand_ordinal = index;
            operand.value_id = base.nodes[index].semantic_value_id;
            operand.descriptor_ty = base.nodes[index].descriptor_ty;
            operand.source_tier_kind = DSL_MEMORY_TIER_HBM;
            operand.destination_tier_kind = DSL_MEMORY_TIER_SHARED;
            operand.source_evolution_node_id = base.nodes[index].semantic_root_id;
            operand.result_evolution_node_id = base.record.operand_nodes[index];
            operand.engine = movement.engine;
            operand.minimum_alignment = tma ? 16 : 2;
            operand.raw_movement_cost = operand.hidden_movement_cost = operand.unhidden_movement_cost = DSL_TILE_UNKNOWN_U64;
            operand.bytes_per_stage = (index ? tile.cta_n : tile.cta_m) * tile.cta_k * 2;
            operand.flags = DSL_FETCH_RECORD_FLAG_STAGED | DSL_FETCH_RECORD_FLAG_REQUIRES_BARRIER |
                (tma ? DSL_FETCH_RECORD_FLAG_ASYNC : 0);
        }
        candidate.precision = &precision;
        candidate.schedule = &schedule;
        candidate.site = &site;
        candidate.movement = &movement;
        candidate.stages = stages;
        candidate.operands = operands;
        assert(DSL_compute_bf16_realization_verify(&base.record, &base.links, &candidate, stderr));
    }

    /* Invalid joins leave every borrowed record unchanged and produce no
     * apparently valid report. Snapshot includes all nested rows and links. */
    void Reject()
    {
        const DSL_BF16_TEST_CASE before = *this;
        FILE *file = tmpfile();
        assert(file);
        assert(!DSL_compute_bf16_realization_verify(&base.record, &base.links, &candidate, NULL));
        assert(!DSL_compute_bf16_realization_print(file, &base.record, &base.links, &candidate));
        assert(ftell(file) == 0 && !memcmp(this, &before, sizeof(before)));
        fclose(file);
    }
};

/* Resolve target-independent omitted fields, preserving explicit source and
 * state precision; exercise semantic identity and failure atomicity. */
static void DSL_test_precision()
{
    DSL_NUMERICAL_CONTRACT_RECORD declared = {};
    declared.id = 1;
    declared.maximum_span = 144;
    DSL_PRECISION_CONTRACT_RECORD resolved, explicit_policy;
    assert(DSL_precision_contract_resolve(&declared, 4, 1, &resolved, stderr));
    assert(resolved.effective.source_format == DSL_ACC_FORMAT_F32);
    assert(resolved.effective.input_format == DSL_ACC_FORMAT_F32);
    assert(resolved.effective.product_format == DSL_ACC_FORMAT_F32);
    assert(resolved.effective.partial_format == DSL_ACC_FORMAT_F32);
    assert(resolved.effective.outer_format == DSL_ACC_FORMAT_F32);
    assert(resolved.effective.output_format == DSL_ACC_FORMAT_F32);
    assert(!resolved.effective.permissions && !resolved.internal_precision_bits && !resolved.internal_evidence_id);
    declared = resolved.effective;
    assert(DSL_precision_contract_resolve(&declared, 4, 1, &explicit_policy, stderr));
    assert(!DSL_precision_contract_equal(&resolved, &explicit_policy));
    const UINT32 formats[] = {DSL_ACC_FORMAT_BF16, DSL_ACC_FORMAT_F16, DSL_ACC_FORMAT_F64};
    for (UINT32 index = 0; index < 3; ++index) {
        declared.source_format = declared.input_format = declared.output_format = formats[index];
        declared.product_format = declared.partial_format = declared.outer_format = formats[index];
        assert(DSL_precision_contract_resolve(&declared, 4, 1, &resolved, stderr));
        assert(!memcmp(&declared, &resolved.effective, sizeof(declared)));
    }
    declared = {};
    declared.id = 1;
    declared.maximum_span = 144;
    declared.source_format = DSL_ACC_FORMAT_F64;
    assert(DSL_precision_contract_resolve(&declared, 4, 1, &resolved, stderr));
    assert(resolved.effective.product_format == DSL_ACC_FORMAT_F64 &&
        resolved.effective.partial_format == DSL_ACC_FORMAT_F64 && resolved.effective.outer_format == DSL_ACC_FORMAT_F64);
    for (UINT32 fault = 0; fault < 7; ++fault) {
        DSL_NUMERICAL_CONTRACT_RECORD invalid = declared;
        UINT32 acceptance = 4;
        UINT64 generation = 1;
        switch (fault) {
        case 0: invalid.permissions = 4; break;
        case 1: invalid.input_format = DSL_ACC_FORMAT_BF16; break;
        case 2: invalid.evidence_kind = DSL_ACC_EVIDENCE_UNKNOWN; invalid.evidence_id = 4; break;
        case 3: invalid.permissions = DSL_ACC_PERMISSION_REASSOCIATE; break;
        case 4: invalid.source_format = 99; break;
        case 5: acceptance = 0; break;
        case 6: generation = 0; break;
        }
        const DSL_PRECISION_CONTRACT_RECORD before = resolved;
        assert(!DSL_precision_contract_resolve(&invalid, acceptance, generation, &resolved, NULL));
        assert(!memcmp(&before, &resolved, sizeof(before)));
    }
    assert(!DSL_precision_contract_resolve(NULL, 4, 1, &resolved, NULL));
    assert(!DSL_precision_contract_resolve(&declared, 4, 1, NULL, NULL));
    assert(!DSL_precision_contract_equal(NULL, &resolved));
}

/* Exercise the finite catalog through the production joins and an independent
 * typed-SIMT fallback check. Mutation cases test full policy/geometry joins;
 * they establish no native timing, hardware authentication or race guarantee. */
int main()
{
    DSL_test_precision();
    UINT32 negatives = 0;
    for (UINT32 recipe = 0; recipe < 15; ++recipe) {
        DSL_BF16_TEST_CASE fixture;
        fixture.Initialize(recipe == 14 ? 0 : recipe, recipe == 14);
        assert(DSL_compute_bf16_realization_print(stdout, &fixture.base.record, &fixture.base.links, &fixture.candidate));
        DSL_TYPED_SIMT_RECORD fallback = {};
        fallback.id = fallback.version = fallback.generation = 1;
        fallback.owner_pu_st = fixture.base.record.owner_pu_st;
        fallback.numerical_contract_id = fixture.base.numerical.id;
        fallback.numerical_acceptance_id = fixture.base.record.numerical_acceptance_id;
        fallback.problem_m = fixture.base.tile.problem_m;
        fallback.problem_n = fixture.base.tile.problem_n;
        fallback.problem_k = fixture.base.tile.problem_k;
        fallback.threads_per_cta = 128;
        fallback.disjoint_output = 1;
        assert(DSL_typed_simt_verify(&fallback, &fixture.base.numerical, stderr));
        for (UINT32 fault = 0; fault < 50; ++fault) {
            fixture.Initialize(recipe == 14 ? 0 : recipe, recipe == 14);
            switch (fault) {
            case 0: fixture.precision.effective.permissions = 0; break;
            case 1: fixture.precision.acceptance_id++; break;
            case 2: fixture.precision.generation++; break;
            case 3: fixture.precision.operand_precision = DSL_COMPUTE_PRECISION_TF32; break;
            case 4: fixture.precision.internal_precision_bits = 32; break;
            case 5: fixture.precision.declared.evidence_id++; break;
            case 6: fixture.schedule.device_id = DSL_HARDWARE_DEVICE_H20_141GB; break;
            case 7: fixture.base.links.arch_id = DSL_HARDWARE_ARCH_SM_90; break;
            case 8: fixture.schedule.profile_revision++; break;
            case 9: fixture.schedule.ptx = 799; break;
            case 10: fixture.schedule.toolkit = 11999; break;
            case 11: fixture.schedule.optimization_level = 2; break;
            case 12: fixture.base.tile.cta_k = 32; break;
            case 13: fixture.base.tile.threads_per_cta++; break;
            case 14: fixture.base.tile.cta_m = 192; break;
            case 15: fixture.schedule.slots = 5; break;
            case 16: fixture.schedule.producer_threads = 64; break;
            case 17: fixture.schedule.store_bits = 64; break;
            case 18: fixture.schedule.alignment_guard = 2; break;
            case 19: fixture.schedule.dynamic_shared_bytes++; break;
            case 20: fixture.base.resources.storage.shared_bytes--; break;
            case 21: fixture.movement.resources.shared_bytes++; break;
            case 22: fixture.movement.engine = DSL_MEMORY_MOVEMENT_UNKNOWN; break;
            case 23: fixture.movement.tile_plan_id++; break;
            case 24: fixture.movement.raw_movement_cost = 0; break;
            case 25: fixture.operands[0].bytes_per_stage++; break;
            case 26: fixture.operands[1].descriptor_ty++; break;
            case 27: fixture.operands[1].value_id++; break;
            case 28: fixture.operands[0].minimum_alignment = 1; break;
            case 29: fixture.operands[0].result_evolution_node_id++; break;
            case 30: fixture.base.protocol.completion = fixture.base.protocol.operand_ready; break;
            case 31: fixture.schedule.release_event = fixture.base.protocol.completion; break;
            case 32: fixture.base.fallback.output_format = DSL_ACC_FORMAT_F32; break;
            case 33: fixture.base.record.version = 1; break;
            case 34: fixture.candidate.precision = NULL; break;
            case 35: fixture.base.numerical.evidence_kind = DSL_ACC_EVIDENCE_UNKNOWN; break;
            case 36: fixture.base.tile.cta_m = 0; break;
            case 37: fixture.base.tile.cta_n = 0; break;
            case 38: fixture.site.owner_pu_st++; break;
            case 39: fixture.stages[0].buffer_slot++; break;
            case 40: fixture.stages[0].wait_point = DSL_FETCH_WAIT_NONE; break;
            case 41: fixture.schedule.shared_alignment = 2; break;
            case 42: fixture.schedule.swizzle_bytes = 64; break;
            case 43: fixture.operands[0].raw_movement_cost = 0; break;
            case 44: fixture.movement.stage_count = 0; break;
            case 45:
                fixture.base.record.numerical_acceptance_id = fixture.base.links.numerical_acceptance_id = 99;
                fixture.base.numerical.evidence_id = 99;
                assert(DSL_precision_contract_resolve(&fixture.base.numerical, 99,
                    fixture.base.record.generation, &fixture.precision, stderr));
                break;
            case 46: fixture.movement.optimization_plan_id++; break;
            case 47: fixture.base.tile.result_evolution_node_id++; break;
            case 48: fixture.operands[0].source_evolution_node_id++; break;
            case 49: fixture.base.tile.source_descriptor_ty++; break;
            }
            fixture.Reject();
            ++negatives;
        }
    }
    DSL_BF16_TEST_CASE fixture;
    fixture.Initialize(0, FALSE);
    fixture.base.numerical.permissions = 0;
    assert(DSL_precision_contract_resolve(&fixture.base.numerical, DSL_BF16_MATMUL_V4_ACCEPTANCE,
        fixture.base.record.generation, &fixture.precision, stderr));
    fixture.Reject();
    fixture.Initialize(3, FALSE);
    fixture.base.tile.problem_k = 144;
    fixture.Reject();
    fixture.Initialize(8, FALSE);
    fixture.schedule.store_bits = 32;
    fixture.schedule.alignment_guard = 4;
    fixture.Reject();
    fixture.Initialize(9, FALSE);
    fixture.schedule.producer_threads = 32;
    fixture.Reject();
    fixture.Initialize(0, FALSE);
    fixture.base.tile.problem_m = fixture.base.tile.problem_n = 2147483584u;
    fixture.Reject();
    // A zero-sized stage array need not have a readable first row. A protected
    // page detects accidental inspection before the count preflight.
    void *unreadable = mmap(NULL, 4096, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    assert(unreadable != MAP_FAILED);
    fixture.Initialize(0, FALSE);
    fixture.movement.stage_count = 0;
    fixture.candidate.stages = static_cast<const DSL_PIPELINE_STAGE_RECORD *>(unreadable);
    fixture.Reject();
    assert(munmap(unreadable, 4096) == 0);
    assert(!DSL_compute_bf16_realization_verify(NULL, NULL, NULL, NULL));
    printf("HBT1 contract passed: 15 complete recipes, %u malformed joins, precision defaults/identity; timing=unknown GPU=unverified\n", negatives + 6);
    return 0;
}
