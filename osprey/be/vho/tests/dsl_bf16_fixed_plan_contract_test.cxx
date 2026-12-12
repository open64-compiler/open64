/* Copyright (C) 2026 Open64 Project */

/* HBT2 detached fixed-request tests exercise production shared stores and
 * handoff validation, independent literal recipe geometry and atomic rejection.
 * No live WHIRL/GPU is present. Design:
 * doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include "dsl_bf16_plan_opt.h"
#include "dsl_gpu_profile.h"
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


/* Supply copied semantic IDs and strict BF16/FP32 policy without allocating
 * compiler tables. Local test IDs do not claim a mapped or executable image. */
static VHO_DSL_BF16_GEMM_SOURCE DSL_bf16_test_source(BOOL pilot)
{
    VHO_DSL_BF16_GEMM_SOURCE source = {};
    source.owner_pu_st = 10; source.semantic_node_id = 31;
    source.m = source.n = pilot ? 128 : 1024; source.k = pilot ? 144 : 1024;
    SRCPOS_linenum(source.position) = 27;
    for (UINT32 index = 0; index < 3; ++index) {
        source.values[index] = index + 1; source.descriptors[index] = index + 20;
    }
    DSL_NUMERICAL_CONTRACT_RECORD numerical = {};
    numerical.id = 1;
    numerical.source_format = numerical.input_format = numerical.output_format = DSL_ACC_FORMAT_BF16;
    numerical.product_format = numerical.partial_format = numerical.outer_format = DSL_ACC_FORMAT_F32;
    numerical.maximum_span = source.k;
    numerical.evidence_kind = DSL_ACC_EVIDENCE_PUBLISHED; numerical.evidence_id = 4;
    assert(DSL_precision_contract_resolve(&numerical, 4, 1, &source.precision, stderr));
    return source;
}

/* Refuse a changed copied handoff without exposing decoded controls. Inputs
 * remain caller-owned; byte comparison checks output nonmutation only. */
static void DSL_bf16_test_reject(const DSL_BF16_FIXED_PLAN &plan,
    const VHO_DSL_BF16_GEMM_SOURCE &source, const DSL_GPU_DEVICE_CONTEXT *context,
    UINT32 request, UINT32 packed, UINT32 level)
{
    DSL_BF16_FIXED_RECIPE output;
    memset(&output, 0xa5, sizeof(output));
    const DSL_BF16_FIXED_RECIPE before = output;
    assert(!DSL_bf16_plan_decode(&plan, &source, context, request, packed, level, &output, NULL));
    assert(!memcmp(&before, &output, sizeof(output)));
}

/* Enumerate source/target-derived tuples and independently check literal
 * geometry. Selected handoff rejects even a structurally legal substituted
 * candidate; neither enumeration nor rejection allocates compiler IR. */
static void DSL_bf16_test_catalog(const DSL_GPU_DEVICE_CONTEXT *context,
    const DSL_GPU_DEVICE_CONTEXT *unknown)
{
    const UINT32 slots[] = {0,1,1,1,2,2,2,3,4,2,2,2,2,3,4};
    const UINT32 producers[] = {0,0,0,0,0,0,32,32,32,0,0,0,32,32,32};
    const UINT32 stores[] = {0,16,16,16,16,32,16,16,16,16,16,16,32,32,32};
    const VHO_DSL_BF16_GEMM_SOURCE source = DSL_bf16_test_source(FALSE);
    for (UINT32 ordinal = 0; ordinal < DSL_BF16_CANDIDATE_COUNT; ++ordinal) {
        DSL_BF16_FIXED_PLAN plan;
        assert(DSL_bf16_candidate_get(&source, context, ordinal, 3, &plan, stderr));
        assert(plan.catalog_choice == ordinal && plan.wgmma == (ordinal != 0));
        if (ordinal) {
            assert(plan.schedule.slots == slots[ordinal]);
            assert(plan.schedule.producer_threads == producers[ordinal]);
            assert(plan.schedule.store_bits == stores[ordinal]);
            assert(plan.tiles[1].cta_k == (ordinal < 3 ? 16u : 64u));
            assert(plan.tiles[1].cta_m == (ordinal == 10 || ordinal == 11 ? 128u : 64u));
            assert(plan.tiles[1].cta_n == (ordinal == 9 || ordinal == 11 ? 128u : 64u));
            assert(plan.tiles[1].instruction_n == (ordinal == 9 ? 128u : 64u));
        }
        DSL_BF16_FIXED_RECIPE decoded;
        assert(DSL_bf16_candidate_selected_verify(&plan, &source, context,
            plan.request, plan.pack_stores, 3, &decoded, stderr));
        for (UINT32 fault = 0; fault < 4; ++fault) {
            DSL_BF16_FIXED_PLAN changed = plan;
            if (!fault) changed.catalog_mask ^= 2;
            else if (fault == 1) changed.catalog_choice = DSL_BF16_CANDIDATE_COUNT;
            else if (fault == 2) changed.catalog_choice = (ordinal + 1) % DSL_BF16_CANDIDATE_COUNT;
            else changed.stamp.context[0] ^= 1;
            DSL_BF16_FIXED_RECIPE output; memset(&output, 0xa5, sizeof(output));
            const DSL_BF16_FIXED_RECIPE before = output;
            assert(!DSL_bf16_candidate_selected_verify(&changed, &source, context,
                plan.request, plan.pack_stores, 3, &output, NULL));
            assert(!memcmp(&output, &before, sizeof(output)));
        }
    }
    for (UINT32 pilot = 0; pilot < 2; ++pilot)
        for (UINT32 level = 0; level < 4; ++level)
            for (UINT32 request = 0; request <= 11; ++request)
                for (UINT32 packed = 0; packed < 2; ++packed) {
                    const VHO_DSL_BF16_GEMM_SOURCE actual = DSL_bf16_test_source(pilot);
                    DSL_BF16_FIXED_PLAN plan; DSL_BF16_FIXED_RECIPE decoded;
                    assert(DSL_bf16_candidate_select(&actual, context, request, packed, level, &plan, stderr));
                    assert(DSL_bf16_candidate_selected_verify(&plan, &actual, context, request, packed, level, &decoded, stderr));
                    assert(plan.wgmma == (level == 3 && request != 0));
                    if (pilot && plan.wgmma) assert(plan.catalog_choice == DSL_BF16_CANDIDATE_ARRAY);
                    if (!pilot && level == 3 && request) {
                        const UINT32 wanted = packed && (request == 4 || (request >= 6 && request <= 8)) ?
                            request == 4 ? 5 : request + 6 : request;
                        assert(plan.catalog_choice == wanted);
                    }
                    assert(DSL_bf16_candidate_select(&actual, unknown, request, packed, level, &plan, stderr));
                    assert(!plan.wgmma && plan.catalog_choice == DSL_BF16_CANDIDATE_SIMT);
                    assert(DSL_bf16_candidate_selected_verify(&plan, &actual, unknown, request, packed, level, &decoded, stderr));
                }
    DSL_BF16_FIXED_PLAN alternate;
    assert(DSL_bf16_candidate_get(&source, context, DSL_BF16_CANDIDATE_PANEL, 3, &alternate, stderr));
    alternate.request = alternate.disposition.request = 9;
    DSL_BF16_FIXED_RECIPE decoded;
    assert(!DSL_bf16_candidate_selected_verify(&alternate, &source, context, 9, 0, 3, &decoded, NULL));
    /* A consistent request witness must not authorize different legal rows.
     * Ordinary structural decode succeeds; the selected tuple check refuses. */
    alternate.catalog_choice = DSL_BF16_CANDIDATE_WIDE_ATOM;
    assert(DSL_bf16_plan_decode(&alternate, &source, context, 9, 0, 3, &decoded, stderr));
    memset(&decoded, 0xa5, sizeof(decoded));
    const DSL_BF16_FIXED_RECIPE before = decoded;
    assert(!DSL_bf16_candidate_selected_verify(&alternate, &source, context, 9, 0, 3, &decoded, NULL));
    assert(!memcmp(&decoded, &before, sizeof(decoded)));
    fprintf(stdout, "BF16 source-derived catalog passed: candidates=15 requests=192 unknown_contexts=192 witness_refusals=62 automatic_selection=disabled timing=unknown\n");
}

/* Run the finite admitted catalog and every changed structural/freshness edge.
 * Profile bytes declare synthetic queried facts; passing proves no hardware
 * authentication, timing, race freedom or native register allocation. */
int main(int argc, char **argv)
{
    assert(argc == 3);
    DSL_HARDWARE_TARGET_SELECTION target;
    assert(DSL_hardware_target_resolve("sm_90a", "h20_96gb", &target, stderr));
    DSL_GPU_DEVICE_CONTEXT_OWNER owner, unknown;
    assert(DSL_gpu_profile_resolve(target, argv[1], argv[2], "cuda-13.0.48-ptx9.0", &owner, stderr));
    assert(DSL_gpu_profile_resolve(target, NULL, NULL, NULL, &unknown, stderr));
    DSL_bf16_test_catalog(owner.Context(), unknown.Context());
    const UINT64 bytes[] = {4096,4096,16384,32784,32784,32800,50176,66560,50176,50176,66560,32800,50176,66560,4096};
    UINT32 negatives = 0;
    for (UINT32 index = 0; index < 15; ++index) {
        const BOOL pilot = index == 14;
        VHO_DSL_BF16_GEMM_SOURCE source = DSL_bf16_test_source(pilot);
        DSL_BF16_FIXED_RECIPE admitted = {};
        admitted.wgmma = 1; admitted.execution = VHO_DSL_TYPED_SIMT_GRID;
        admitted.register_fragment = index != 0 && !pilot;
        VHO_DSL_WGMMA_CONTROL &control = admitted.control;
        control.enable = 1; control.profile_id = index == 8 ? 5 : 2;
        control.arch_id = DSL_HARDWARE_ARCH_SM_90A;
        control.ptx = 900; control.toolkit = 13048;
        control.acceptance_flags = VHO_DSL_WGMMA_ACCEPT_ISA;
        control.shared_limit_bytes = 196608;
        control.stage_k = index >= 2 && !pilot ? 64 : 0;
        control.tma_slots = index >= 3 && !pilot ? 2 : 0;
        if ((index >= 5 && index <= 7) || (index >= 11 && index <= 13)) {
            control.producer_threads = 32;
            control.tma_slots = index >= 11 ? index - 9 : index - 3;
        }
        control.output_store_bits = index == 4 || (index >= 11 && index <= 13) ? 32 : 0;
        if (index >= 8 && index <= 10) {
            control.tile_m = index == 8 ? 64 : 128;
            control.tile_n = index == 9 ? 64 : 128;
        }
        control.atom_n = index == 8 ? 128 : 0;
        const UINT32 request = pilot ? 1 : index < 11 ? index + 1 : index - 5;
        const UINT32 packed = index >= 11 && !pilot;
        DSL_BF16_FIXED_PLAN plan;
        assert(DSL_bf16_plan_build(&source, &admitted, owner.Context(), request, packed, 3, &plan, stderr));
        DSL_BF16_FIXED_RECIPE decoded;
        assert(DSL_bf16_plan_decode(&plan, &source, owner.Context(), request, packed, 3, &decoded, stderr));
        assert(!memcmp(&decoded, &admitted, sizeof(decoded)));
        assert(plan.resources.storage.shared_bytes == bytes[index]);
        assert(plan.tiles[1].threads_per_cta == (index == 9 ? 256u : index == 10 ? 512u : control.producer_threads ? 160u : 128u));
        assert(plan.source.precision.effective.permissions == 0 && plan.precision.effective.permissions == DSL_ACC_PERMISSION_REASSOCIATE);
        assert(plan.movements[1].raw_movement_cost == DSL_TILE_UNKNOWN_U64 && !plan.plan.cost_id);
        for (UINT32 fault = 0; fault < 46; ++fault) {
            DSL_BF16_FIXED_PLAN changed = plan;
            switch (fault) {
            case 0: changed.stamp.context[0] ^= 1; break;
            case 1: changed.request++; break;
            case 2: changed.optimization_level = 2; break;
            case 3: changed.source.values[0]++; break;
            case 4: changed.source.descriptors[2]++; break;
            case 5: changed.source.owner_pu_st++; break;
            case 6: changed.source.semantic_node_id++; break;
            case 7: changed.source.precision.generation++; break;
            case 8: changed.precision.declared.permissions = 0; break;
            case 9: changed.compute.generation++; break;
            case 10: changed.tile_site.selected_plan_id = 2; break;
            case 11: changed.fetch_site.selected_plan_id = 2; break;
            case 12: changed.tiles[1].instruction_family = DSL_TILE_INSTRUCTION_UNKNOWN; break;
            case 13: changed.movements[1].flags &= ~DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN; break;
            case 14: changed.movements[1].raw_movement_cost = 0; break;
            case 15: changed.operands[2].hidden_movement_cost = 0; break;
            case 16: changed.protocol.completion = changed.protocol.operand_ready; break;
            case 17: changed.protocol.reuse_join = changed.protocol.completion; break;
            case 18: changed.schedule.release_event = changed.protocol.completion; break;
            case 19: changed.stages[1].buffer_slot++; break;
            case 20: changed.schedule.slots = 5; break;
            case 21: changed.plan.cost_id = 1; break;
            case 22: changed.plan.legality = DSL_OPT_LEGALITY_PROVEN; break;
            case 23: changed.disposition.generation++; break;
            case 24: changed.disposition.status = 0; break;
            case 25: changed.member.candidate_id++; break;
            case 26: changed.representations[0].semantic_value_id++; break;
            case 27: changed.resources.storage.shared_bytes++; break;
            case 28: changed.fallback.output_format = DSL_ACC_FORMAT_F32; break;
            case 29: changed.source.mapped_source_identity++; break;
            case 30: changed.source.position++; break;
            case 31: changed.pack_stores ^= 1; break;
            case 32: changed.tiles[1].problem_m /= 2; break;
            case 33: changed.tiles[1].problem_n /= 2; break;
            case 34: changed.tiles[1].problem_k /= 2; break;
            case 35: changed.candidate.source_evolution_node_id = 0; break;
            case 36: changed.candidate.result_evolution_node_id++; break;
            case 37:
                changed.compute.semantic_node_id++;
                changed.tile_site.semantic_node_id++;
                changed.fetch_site.semantic_node_id++;
                break;
            case 38: changed.tiles[1].candidate_id++; break;
            case 39: changed.movements[1].candidate_id++; break;
            case 40: changed.tiles[0].problem_m /= 2; break;
            case 41:
                changed.precision.declared.maximum_span *= 2;
                changed.precision.effective.maximum_span *= 2;
                break;
            case 42:
                changed.precision.declared.evidence_id++;
                changed.precision.effective.evidence_id++;
                break;
            case 43:
                changed.tiles[1].source_evolution_node_id = 999;
                changed.candidate.source_evolution_node_id = 999;
                break;
            case 44: changed.tile_site.source_evolution_node_id++; break;
            case 45:
                changed.tiles[0].source_evolution_node_id = 999;
                changed.tiles[0].result_evolution_node_id = 999;
                break;
            }
            DSL_bf16_test_reject(changed, source, owner.Context(), request, packed, 3);
            ++negatives;
        }
        DSL_bf16_test_reject(plan, source, unknown.Context(), request, packed, 3);
        ++negatives;
        DSL_BF16_FIXED_PLAN sentinel;
        memset(&sentinel, 0x5a, sizeof(sentinel));
        const DSL_BF16_FIXED_PLAN before = sentinel;
        source.precision.effective.permissions = DSL_ACC_PERMISSION_REASSOCIATE;
        assert(!DSL_bf16_plan_build(&source, &admitted, owner.Context(), request, packed, 3, &sentinel, NULL));
        assert(!memcmp(&before, &sentinel, sizeof(before)));
    }
    for (UINT32 level = 0; level < 4; ++level) {
        const VHO_DSL_BF16_GEMM_SOURCE source = DSL_bf16_test_source(FALSE);
        DSL_BF16_FIXED_RECIPE recipe = {};
        recipe.execution = level == 3 ? VHO_DSL_TYPED_SIMT_GRID : VHO_DSL_TYPED_SIMT_SERIAL;
        DSL_BF16_FIXED_PLAN plan;
        assert(DSL_bf16_plan_build(&source, &recipe, NULL, 0, 0, level, &plan, stderr));
        assert(DSL_bf16_plan_decode(&plan, &source, NULL, 0, 0, level, &recipe, stderr));
        assert(!recipe.wgmma && !plan.compute.id && !plan.plan.cost_id);
    }
    printf("HBT2 fixed plans=15 defaults=4 malformed_or_stale=%u timing=unknown gpu=unverified\n", negatives);
    return 0;
}
