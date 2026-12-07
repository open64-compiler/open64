/* Copyright (C) 2026 Open64 Project */
/* HBT3 detached work/range/occupancy/ranking tests use independent literal
 * recipes reviewed against WGMMA source, with no GPU/native timing assertion.
 * Caller-owned source/contracts never allocate WHIRL or select execution.
 * Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include "dsl_bf16_shadow_model.h"
#include "dsl_gpu_profile.h"
#ifdef NDEBUG
#undef NDEBUG
#endif
#include <assert.h>
#include <string.h>
/* Dormant native diagnostic ABI only; no compiler pipeline is initialized. */
BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;
/* This detached fixture owns no signal-time outputs. */
void Signal_Cleanup(INT signal) { (void)signal; }
/* Native diagnostics have no host-specific payload in this fixture. */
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

/* Construct one admitted recipe through the production HBT2 join. Literal
 * geometry comes from the independently reviewed finite recipe catalog. */
static DSL_BF16_FIXED_PLAN DSL_test_plan(UINT32 index, const DSL_GPU_DEVICE_CONTEXT *context)
{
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
    assert(DSL_bf16_plan_build(&source, &admitted, context, request, packed, 3, &plan, stderr));
    return plan;
}
/* Supply deliberately synthetic unit services and full allocation assumptions.
 * These are test inputs, never measured target facts or production defaults. */
static DSL_BF16_SHADOW_MODEL DSL_test_model(const DSL_BF16_FIXED_PLAN &plan,
    const DSL_GPU_DEVICE_CONTEXT *context, UINT32 family)
{
    DSL_BF16_SHADOW_MODEL model;
    assert(DSL_bf16_shadow_unknown(&plan, context, family, &model));
    model.warm_reuse = 1; model.tensor_map_bytes = 128;
    DSL_COMPUTE_MODEL_RECORD &r = model.rates;
    r.provenance = DSL_COMPUTE_MODEL_SYNTHETIC; r.unit = DSL_OPT_COST_UNIT_CYCLES;
    r.scenario_id = 101; r.configured = 1; r.sms = 128; r.resident_cap = 2; r.queue_capacity = 1;
    DSL_HARDWARE_RESOURCE_RECORD &resource = r.resources;
    resource.max_blocks = 32; resource.max_warps = 64; resource.max_threads = 2048;
    resource.max_threads_per_cta = 1024; resource.registers_per_sm = 65536;
    resource.max_registers_per_thread = 255; resource.register_quantum = 256;
    resource.register_warp_quantum = 4; resource.shared_capacity = 233472;
    resource.shared_budget = 196608; resource.shared_quantum = 256; resource.shared_reserved = 0;
    for (UINT32 i = 0; i < DSL_COMPUTE_MODEL_METRIC_COUNT; ++i) {
        r.metrics[i].known = 1; r.metrics[i].lower = r.metrics[i].nominal = r.metrics[i].upper = 1;
    }
    for (UINT32 i = 0; i < DSL_BF16_SHADOW_SERVICE_COUNT; ++i) {
        model.services[i].known = 1;
        model.services[i].lower = model.services[i].nominal = model.services[i].upper = 1;
    }
    return model;
}
/* Deliberately complete synthetic allocation includes every temporary and zero
 * assumed spills. It supplies no evidence of native register/spill behavior. */
static DSL_BF16_SHADOW_ALLOCATION DSL_test_allocation(const DSL_BF16_FIXED_PLAN &plan)
{
    DSL_BF16_SHADOW_ALLOCATION a = {};
    a.known = 1; a.math_register_bytes = 256;
    a.producer_register_bytes = plan.schedule.producer_threads ? 128 : 0;
    a.shared_static_bytes = plan.resources.storage.shared_bytes - plan.schedule.dynamic_shared_bytes;
    return a;
}
/* Literal whole-kernel sentinels were derived separately from source, not by
 * invoking the adapter. The retained reviewer oracle records provenance. */
static void DSL_test_work(UINT32 index, const DSL_BF16_SHADOW_WORK &work)
{
    const uint64_t atoms[] = {16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,8192ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,36ULL};
    assert(work.atoms == atoms[index]);
    const uint64_t issues[] = {16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,8192ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,36ULL};
    assert(work.issues == issues[index]);
    const uint64_t mma_fences[] = {16384ULL,16384ULL,4096ULL,4096ULL,4096ULL,4096ULL,4096ULL,4096ULL,2048ULL,4096ULL,4096ULL,4096ULL,4096ULL,4096ULL,36ULL};
    assert(work.mma_fences == mma_fences[index]);
    const uint64_t completions[] = {16384ULL,16384ULL,4096ULL,4096ULL,4096ULL,4096ULL,4096ULL,4096ULL,2048ULL,4096ULL,4096ULL,4096ULL,4096ULL,4096ULL,36ULL};
    assert(work.completions == completions[index]);
    const uint64_t cta_barriers[] = {32768ULL,32768ULL,8192ULL,4352ULL,4352ULL,512ULL,512ULL,512ULL,2176ULL,2176ULL,1088ULL,512ULL,512ULL,512ULL,72ULL};
    assert(work.cta_barriers == cta_barriers[index]);
    const uint64_t source_reads[] = {67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,50331648ULL,50331648ULL,33554432ULL,67108864ULL,67108864ULL,67108864ULL,147456ULL};
    assert(work.source_reads == source_reads[index]);
    const uint64_t source_writes[] = {2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,2097152ULL,32768ULL};
    assert(work.source_writes == source_writes[index]);
    const uint64_t shared_writes[] = {67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,50331648ULL,50331648ULL,33554432ULL,67108864ULL,67108864ULL,67108864ULL,147456ULL};
    assert(work.shared_writes == shared_writes[index]);
    const uint64_t shared_reads[] = {67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,50331648ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,67108864ULL,147456ULL};
    assert(work.shared_reads == shared_reads[index]);
    const uint64_t descriptor_builds[] = {4194304ULL,4194304ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,524288ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,9216ULL};
    assert(work.descriptor_builds == descriptor_builds[index]);
    const uint64_t descriptor_adds[] = {0ULL,0ULL,3145728ULL,3145728ULL,3145728ULL,3145728ULL,3145728ULL,3145728ULL,1572864ULL,3145728ULL,3145728ULL,3145728ULL,3145728ULL,3145728ULL,0ULL};
    assert(work.descriptor_adds == descriptor_adds[index]);
    const uint64_t scalar_initializations[] = {1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1310720ULL,1310720ULL,1310720ULL,1048576ULL,1048576ULL,1048576ULL,1310720ULL,1310720ULL,1310720ULL,16384ULL};
    assert(work.scalar_initializations == scalar_initializations[index]);
    const uint64_t copyout_assignments[] = {0ULL,67108864ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,16777216ULL,0ULL};
    assert(work.copyout_assignments == copyout_assignments[index]);
    const uint64_t copy_issues[] = {0ULL,0ULL,0ULL,8192ULL,8192ULL,8192ULL,8192ULL,8192ULL,6144ULL,6144ULL,4096ULL,8192ULL,8192ULL,8192ULL,0ULL};
    assert(work.copy_issues == copy_issues[index]);
    const uint64_t ready_epochs[] = {0ULL,0ULL,0ULL,4096ULL,4096ULL,4096ULL,4096ULL,4096ULL,2048ULL,2048ULL,1024ULL,4096ULL,4096ULL,4096ULL,0ULL};
    assert(work.ready_epochs == ready_epochs[index]);
    const uint64_t ready_threads[] = {0ULL,0ULL,0ULL,524288ULL,524288ULL,524288ULL,524288ULL,524288ULL,262144ULL,524288ULL,524288ULL,524288ULL,524288ULL,524288ULL,0ULL};
    assert(work.ready_threads == ready_threads[index]);
    const uint64_t ready_waits[] = {0ULL,0ULL,0ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,8192ULL,16384ULL,16384ULL,16384ULL,16384ULL,16384ULL,0ULL};
    assert(work.ready_waits == ready_waits[index]);
    const uint64_t release_waits[] = {0ULL,0ULL,0ULL,0ULL,0ULL,3584ULL,3328ULL,3072ULL,0ULL,0ULL,0ULL,3584ULL,3328ULL,3072ULL,0ULL};
    assert(work.release_waits == release_waits[index]);
    const uint64_t release_arrivals[] = {0ULL,0ULL,0ULL,0ULL,0ULL,16384ULL,16384ULL,16384ULL,0ULL,0ULL,0ULL,16384ULL,16384ULL,16384ULL,0ULL};
    assert(work.release_arrivals == release_arrivals[index]);
    const uint64_t barrier_inits[] = {0ULL,0ULL,0ULL,512ULL,512ULL,1024ULL,1536ULL,2048ULL,256ULL,256ULL,128ULL,1024ULL,1536ULL,2048ULL,0ULL};
    assert(work.barrier_inits == barrier_inits[index]);
    const uint64_t barrier_invalidations[] = {0ULL,0ULL,0ULL,512ULL,512ULL,1024ULL,1536ULL,2048ULL,256ULL,256ULL,128ULL,1024ULL,1536ULL,2048ULL,0ULL};
    assert(work.barrier_invalidations == barrier_invalidations[index]);
    const uint64_t guards[] = {0ULL,0ULL,0ULL,0ULL,32768ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,32768ULL,32768ULL,32768ULL,0ULL};
    assert(work.guards == guards[index]);
    const uint64_t scalar_stores[] = {1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,1048576ULL,16384ULL};
    assert(work.scalar_stores == scalar_stores[index]);
    const uint64_t packed_stores[] = {0ULL,0ULL,0ULL,0ULL,524288ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,524288ULL,524288ULL,524288ULL,0ULL};
    assert(work.packed_stores == packed_stores[index]);
    const uint64_t useful_flops[] = {2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,2147483648ULL,4718592ULL};
    assert(work.useful_flops == useful_flops[index]);
    const uint64_t fragments[] = {545259520ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,0ULL,1310720ULL};
    assert(work.fragment_bytes == fragments[index]);
}
/* Reject malformed/overflow/unbudgeted input without leaking partial output. */
static void DSL_test_reject(const DSL_BF16_FIXED_PLAN &plan, const DSL_GPU_DEVICE_CONTEXT *context,
    const DSL_BF16_SHADOW_MODEL &model, const DSL_BF16_SHADOW_ALLOCATION &allocation, uint64_t items = 1)
{
    DSL_BF16_SHADOW_RESULT result;
    memset(&result, 0xa5, sizeof(result));
    const DSL_BF16_SHADOW_RESULT before = result;
    assert(!DSL_bf16_shadow_analyze(&plan, context, &model, &allocation, items, &result, NULL));
    assert(!memcmp(&result, &before, sizeof(result)));
}
/* Compare independently literal work, synthetic service terms, unknown inputs,
 * source-bound caching and ranking. No executable result is produced. */
int main(int argc, char **argv)
{
    assert(argc == 3);
    DSL_HARDWARE_TARGET_SELECTION target;
    assert(DSL_hardware_target_resolve("sm_90a", "h20_96gb", &target, stderr));
    DSL_GPU_DEVICE_CONTEXT_OWNER owner;
    assert(DSL_gpu_profile_resolve(target, argv[1], argv[2], "cuda-13.0.48-ptx9.0", &owner, stderr));
    DSL_BF16_SHADOW_RESULT results[15];
    for (UINT32 index = 0; index < 15; ++index) {
        const DSL_BF16_FIXED_PLAN plan = DSL_test_plan(index, owner.Context());
        DSL_BF16_SHADOW_MODEL model = DSL_test_model(plan, owner.Context(), DSL_COMPUTE_WGMMA);
        DSL_BF16_SHADOW_ALLOCATION allocation = DSL_test_allocation(plan);
        assert(DSL_bf16_shadow_analyze(&plan, owner.Context(), &model, &allocation, 1, &results[index], stderr));
        const DSL_BF16_SHADOW_RESULT result = results[index];
        assert(result.known_mask == 7 && result.occupancy_known && result.eligible);
        DSL_test_work(index, result.work);
        const uint64_t lower[] = {91620610,87885058,87491074,87229170,87225330,87231352,87231358,87231364,70173081,70320777,71173257,87227512,87227518,87227524,1798491};
        const uint64_t upper[] = {91620610,87885058,87491074,87229170,87229426,87231352,87231358,87231364,70173081,70320777,71173257,87231608,87231614,87231620,1798491};
        // Independent source-ledger arithmetic, retained in unit-cost-oracle.*.
        assert(result.costs[0][0] == lower[index] && result.costs[0][1] == upper[index] && result.costs[0][2] == upper[index]);
        assert(result.resident == 2 && result.rounded_registers == (index == 9 ? 16384u : index == 10 ? 32768u : index >= 5 && index <= 7 ? 16384u : index >= 11 && index <= 13 ? 16384u : 8192u));
        DSL_test_reject(plan, owner.Context(), model, allocation, 0);
        // A missing nonzero service never becomes a free component.
        memset(&model.rates.metrics[DSL_COMPUTE_MODEL_TENSOR_FLOPS], 0, sizeof(DSL_COMPUTE_MODEL_RANGE));
        DSL_BF16_SHADOW_RESULT unknown;
        assert(DSL_bf16_shadow_analyze(&plan, owner.Context(), &model, &allocation, 1, &unknown, stderr));
        assert(!unknown.known_mask && unknown.work.atoms == result.work.atoms);
        model = DSL_test_model(plan, owner.Context(), DSL_COMPUTE_WGMMA);
        memset(&model.services[DSL_BF16_SHADOW_HOST_ALLOC], 0, sizeof(DSL_COMPUTE_MODEL_RANGE));
        assert(DSL_bf16_shadow_analyze(&plan, owner.Context(), &model, &allocation, 1, &unknown, stderr));
        assert(unknown.known_mask == 3);
        model.warm_reuse = 0;
        assert(DSL_bf16_shadow_analyze(&plan, owner.Context(), &model, &allocation, 1, &unknown, stderr));
        assert(unknown.known_mask == 1);
        model = DSL_test_model(plan, owner.Context(), DSL_COMPUTE_WGMMA);
        model.warm_reuse = 0;
        assert(DSL_bf16_shadow_analyze(&plan, owner.Context(), &model, &allocation, 1, &unknown, stderr));
        assert(unknown.known_mask == 5);
        model = DSL_test_model(plan, owner.Context(), DSL_COMPUTE_WGMMA);
        model.rates.sms = 1025;
        DSL_test_reject(plan, owner.Context(), model, allocation);
        model = DSL_test_model(plan, owner.Context(), DSL_COMPUTE_WGMMA);
        model.services[DSL_BF16_SHADOW_COMMIT].upper = UINT64_MAX - 1;
        model.services[DSL_BF16_SHADOW_COMMIT].nominal = UINT64_MAX - 1;
        DSL_test_reject(plan, owner.Context(), model, allocation);
        model = DSL_test_model(plan, owner.Context(), DSL_COMPUTE_WGMMA);
        DSL_BF16_SHADOW_ALLOCATION unavailable = {};
        assert(DSL_bf16_shadow_analyze(&plan, owner.Context(), &model, &unavailable, 1, &unknown, stderr));
        assert(!unknown.known_mask && !unknown.occupancy_known && unknown.eligible);
        allocation.math_register_bytes = 1024;
        assert(DSL_bf16_shadow_analyze(&plan, owner.Context(), &model, &allocation, 1, &unknown, stderr));
        assert(!unknown.known_mask && unknown.occupancy_known && !unknown.eligible);
        allocation = DSL_test_allocation(plan);
        DSL_H3_SEARCH accounting; std::string reason;
        assert(accounting.Configure_shadow_budget(32,64,16777216,1000000,reason));
        BOOL hit = TRUE;
        assert(DSL_bf16_shadow_evaluate(&plan, owner.Context(), &model, &allocation, &accounting, &unknown, &hit, stderr) && !hit);
        assert(DSL_bf16_shadow_evaluate(&plan, owner.Context(), &model, &allocation, &accounting, &unknown, &hit, stderr) && hit);
        assert(accounting.Unique() == 1 && accounting.Proposals() == 2);
        model.services[DSL_BF16_SHADOW_COMMIT].nominal = model.services[DSL_BF16_SHADOW_COMMIT].upper = 2;
        assert(DSL_bf16_shadow_evaluate(&plan, owner.Context(), &model, &allocation, &accounting, &unknown, &hit, stderr) && !hit);
        assert(accounting.Unique() == 2);
        // Both strict SIMT work and volatile accesses are independent sentinels.
        model = DSL_test_model(plan, owner.Context(), DSL_COMPUTE_SIMT);
        allocation.producer_register_bytes = 0; allocation.shared_static_bytes = 0;
        assert(DSL_bf16_shadow_analyze(&plan, owner.Context(), &model, &allocation, 1, &unknown, stderr));
        assert(unknown.work.source_reads == (index == 14 ? 9437184ULL : 4294967296ULL));
        assert(unknown.work.simt_volatile_bytes == (index == 14 ? 37879808ULL : 17188257792ULL));
        assert(unknown.costs[0][1] == (index == 14 ? 9877441ULL : 4481966144ULL));
        assert(!unknown.work.atoms && !unknown.work.copy_issues && !unknown.work.shared_reads && unknown.known_mask == 7);
    }
    // A literal whole-round example: L03 has 256 CTAs, 128 SMs, two residents.
    // Unit rates/durations charge one device service and two per-SM CTAs.
    const uint64_t terms[] = {69206016,1048576,16777216,192,160,180322,304,16384};
    uint64_t kernel = 0;
    for (UINT32 i = 0; i < 8; ++i) {
        fprintf(stderr,"term=%u actual=%llu expected=%llu\n",i,(unsigned long long)results[3].terms[1][i],(unsigned long long)terms[i]);
        assert(results[3].terms[1][i] == terms[i]); kernel += terms[i];
    }
    assert(results[3].costs[0][1] == kernel);
    assert(results[3].costs[1][1] == kernel + 2);
    assert(results[3].costs[2][1] == kernel + 6291726);
    assert(results[14].full_rounds == 0 && results[14].tail_ctas == 4 && results[14].unused_slots == 252);
    // Stable ties, strict separation, incomplete catalogs and unknown contenders.
    DSL_BF16_SHADOW_RESULT pair[] = {results[3],results[3]}; UINT32 nominal = 9, bounded = 9;
    assert(DSL_bf16_shadow_rank(pair,2,0,TRUE,&nominal,&bounded) && nominal == 1 && bounded == 0);
    pair[1].costs[0][0] += 10; pair[1].costs[0][1] += 10; pair[1].costs[0][2] += 10;
    assert(DSL_bf16_shadow_rank(pair,2,0,TRUE,&nominal,&bounded) && nominal == 1 && bounded == 1);
    assert(DSL_bf16_shadow_rank(pair,2,0,FALSE,&nominal,&bounded) && !bounded);
    pair[1].known_mask = 0;
    assert(DSL_bf16_shadow_rank(pair,2,0,TRUE,&nominal,&bounded) && !bounded);
    pair[1].numerical.permissions = 0; nominal = bounded = 9;
    assert(!DSL_bf16_shadow_rank(pair,2,0,TRUE,&nominal,&bounded) && nominal == 9 && bounded == 9);
    // Known-bit forgery and unproved exclusion cannot manufacture a winner.
    for (UINT32 fault = 0; fault < 12; ++fault) {
        pair[0] = pair[1] = results[3]; nominal = bounded = 9;
        switch (fault) {
        case 0: pair[1].occupancy_known = 0; break;
        case 1: pair[1].resident = 0; break;
        case 2: pair[1].unit = 0; break;
        case 3: pair[1].provenance = 0; break;
        case 4: pair[1].scenario = 0; break;
        case 5: pair[1].source.values[0]++; break;
        case 6: pair[1].source.descriptors[0]++; break;
        case 7: pair[1].source.mapped_source_identity++; break;
        case 8: pair[1].alignment = 4; break;
        case 9: pair[1].known_mask = 0; pair[1].eligible = 0; pair[1].occupancy_known = 0; break;
        case 10: pair[1].warm_reuse = 0; break;
        case 11: pair[1].host_services[5].upper++; break;
        }
        assert(!DSL_bf16_shadow_rank(pair,2,1,TRUE,&nominal,&bounded) && nominal == 9 && bounded == 9);
    }
    pair[0] = pair[1] = results[3];
    pair[1].tensor_map_bytes = 0; memset(&pair[1].host_services[0],0,sizeof(DSL_COMPUTE_MODEL_RANGE));
    pair[1].known_mask = 3;
    assert(DSL_bf16_shadow_rank(pair,2,1,TRUE,&nominal,&bounded));
    assert(!DSL_bf16_shadow_rank(pair,2,2,TRUE,&nominal,&bounded));
    const DSL_BF16_FIXED_PLAN packed_plan = DSL_test_plan(4, owner.Context());
    DSL_BF16_SHADOW_MODEL ranged = DSL_test_model(packed_plan,owner.Context(),DSL_COMPUTE_WGMMA);
    DSL_BF16_SHADOW_ALLOCATION aligned = DSL_test_allocation(packed_plan);
    DSL_BF16_SHADOW_RESULT envelopes[3];
    // Different corners invert rates only. Guard uncertainty encloses both
    // paths; the paired service includes source NaN repair, never its absence.
    for (UINT32 i = 0; i < DSL_COMPUTE_MODEL_METRIC_COUNT; ++i) {
        ranged.rates.metrics[i].lower = 1; ranged.rates.metrics[i].nominal = 2; ranged.rates.metrics[i].upper = 4;
    }
    for (UINT32 i = 0; i < DSL_BF16_SHADOW_SERVICE_COUNT; ++i) {
        ranged.services[i].lower = 1; ranged.services[i].nominal = 2; ranged.services[i].upper = 4;
    }
    for (UINT32 path = 0; path < 3; ++path) {
        aligned.alignment = path * 2;
        assert(DSL_bf16_shadow_analyze(&packed_plan,owner.Context(),&ranged,&aligned,1,&envelopes[path],stderr));
        assert(envelopes[path].costs[0][0] < envelopes[path].costs[0][1] && envelopes[path].costs[0][1] < envelopes[path].costs[0][2]);
        // Every objective reconciles its positive completion/setup components.
        for (UINT32 corner = 0; corner < 3; ++corner) {
            uint64_t sum = 0;
            for (UINT32 term = 0; term < DSL_BF16_SHADOW_LAUNCH; ++term) sum += envelopes[path].terms[corner][term];
            assert(sum == envelopes[path].costs[0][corner]);
            sum += envelopes[path].terms[corner][DSL_BF16_SHADOW_LAUNCH] + envelopes[path].terms[corner][DSL_BF16_SHADOW_COMPLETION];
            assert(sum == envelopes[path].costs[1][corner]);
            sum += envelopes[path].terms[corner][DSL_BF16_SHADOW_HOST];
            assert(sum == envelopes[path].costs[2][corner]);
        }
    }
    assert(envelopes[0].costs[0][0] == std::min(envelopes[1].costs[0][0],envelopes[2].costs[0][0]));
    assert(envelopes[0].costs[0][2] == std::max(envelopes[1].costs[0][2],envelopes[2].costs[0][2]));
    // No Tensor Core rate substitution, bad interval, undersized RF, or stale
    // context can produce a partial or cached answer.
    aligned.alignment = 0; ranged.services[DSL_BF16_SHADOW_PAIR_RNE_RATE].lower = 0;
    DSL_test_reject(packed_plan,owner.Context(),ranged,aligned);
    ranged = DSL_test_model(packed_plan,owner.Context(),DSL_COMPUTE_WGMMA);
    aligned.math_register_bytes = 4;
    DSL_test_reject(packed_plan,owner.Context(),ranged,aligned);
    aligned = DSL_test_allocation(packed_plan);
    ranged.binding.context[0] ^= 1;
    DSL_test_reject(packed_plan,owner.Context(),ranged,aligned);
    printf("HBT3 typed literal_recipes=15 SIMT=15 shared_cache=15 range_resource_objective_negatives=PASS GPU=unverified timing=unknown\n");
    return 0;
}
