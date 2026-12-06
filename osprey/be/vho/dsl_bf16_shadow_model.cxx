/* Copyright (C) 2026 Open64 Project */

/* VHO typed BF16 shadow projection. Shared joins, occupancy, checked arithmetic
 * and request accounting retain their owners. Costs describe an explicitly
 * conservative serialized-service scenario: no inferred cache hits, overlap,
 * native RF/spill demand or measured timing. Nothing changes selected WHIRL.
 * Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include "dsl_bf16_shadow_model.h"
#include "errors.h"
#include "dsl_gemm_occupancy.h"
#include <sstream>
#include <string.h>
#include <stdexcept>

namespace {
/* Preserve output atomicity by unwinding private arithmetic on bad input. */
void DSL_bf16_need(bool condition, const char *reason)
{
    if (!condition) throw std::runtime_error(reason);
}
/* Reuse the common absent-sentinel and overflow discipline. */
uint64_t DSL_bf16_add(uint64_t first, uint64_t second)
{
    uint64_t result;
    DSL_bf16_need(DSL_readiness_add(first, second, &result), "bf16_shadow_add_overflow");
    return result;
}
/* Never let wrapped work or cost become a cheaper shadow candidate. */
uint64_t DSL_bf16_mul(uint64_t first, uint64_t second)
{
    uint64_t result;
    DSL_bf16_need(DSL_readiness_mul(first, second, &result), "bf16_shadow_mul_overflow");
    return result;
}
/* Length framing keeps textual namespaces and metadata boundaries distinct. */
void DSL_bf16_field(std::ostringstream &out, const std::string &value)
{
    out << value.size() << ':' << value << ';';
}
/* Serialize every numerical field, never padding or native pointer identity. */
void DSL_bf16_numerical_key(std::ostringstream &out, const DSL_NUMERICAL_CONTRACT_RECORD &n)
{
    out << n.id << ';' << n.source_format << ';' << n.input_format << ';'
        << n.product_format << ';' << n.partial_format << ';' << n.outer_format << ';'
        << n.output_format << ';' << n.permissions << ';' << n.maximum_span << ';'
        << n.evidence_kind << ';' << n.evidence_id << ';' << n.reserved << ';';
}
/* Validate typed model identity and explicit assumptions before any work.
 * Full allocation must include temporaries/spills/padding rather than floors. */
bool DSL_bf16_model_valid(const DSL_BF16_FIXED_PLAN &plan,
    const DSL_BF16_SHADOW_MODEL &model, const DSL_BF16_SHADOW_ALLOCATION &allocation)
{
    if (model.version != 1 || model.warm_reuse > 1 ||
        (model.rates.configured && (model.rates.sms > 1024 || model.rates.resident_cap > 32 || model.rates.queue_capacity > 8)) || !DSL_gpu_plan_stamp_equal(model.binding, plan.stamp) ||
        !DSL_compute_model_verify(&model.rates) ||
        model.rates.compute_profile_id != (plan.wgmma ? plan.compute.profile_id : 2) ||
        (model.rates.family != DSL_COMPUTE_SIMT && (!plan.wgmma || model.rates.family != DSL_COMPUTE_WGMMA)) ||
        model.rates.tmem_cap_known || model.rates.tmem_ctas_per_sm ||
        allocation.known > 1 || (allocation.alignment != 0 && allocation.alignment != 2 && allocation.alignment != 4))
        return false;
    for (UINT32 index = 0; index < DSL_BF16_SHADOW_SERVICE_COUNT; ++index) {
        const DSL_COMPUTE_MODEL_RANGE &range = model.services[index];
        if (range.known > 1 || range.reserved || range.upper == UINT64_MAX ||
            (!range.known && (range.lower || range.nominal || range.upper)) ||
            (range.known && (model.rates.provenance != DSL_COMPUTE_MODEL_SYNTHETIC ||
             range.lower > range.nominal || range.nominal > range.upper ||
             (index <= DSL_BF16_SHADOW_REGISTER_RATE && !range.lower)))) return false;
    }
    if (!allocation.known)
        return !allocation.math_register_bytes && !allocation.producer_register_bytes &&
            !allocation.shared_static_bytes && !allocation.spill_read_bytes && !allocation.spill_write_bytes;
    const BOOL simt = model.rates.family == DSL_COMPUTE_SIMT;
    const uint64_t floor = simt ? 8 : plan.tiles[1].registers_per_thread * 4;
    const uint64_t minimum_static = simt ? 0 : plan.resources.storage.shared_bytes - plan.schedule.dynamic_shared_bytes;
    return allocation.math_register_bytes >= floor &&
        (simt || !plan.schedule.producer_threads ? allocation.producer_register_bytes == 0 :
            allocation.producer_register_bytes > 0) && allocation.shared_static_bytes >= minimum_static;
}
/* Project logical work directly from the accepted instruction/CTA ownership.
 * Source and staged traffic remain distinct, as do array accesses and spills. */
DSL_BF16_SHADOW_WORK DSL_bf16_work(const DSL_BF16_FIXED_PLAN &plan, BOOL simt)
{
    DSL_BF16_SHADOW_WORK w = {};
    w.m = plan.source.m; w.n = plan.source.n; w.k = plan.source.k;
    const uint64_t outputs = DSL_bf16_mul(w.m, w.n);
    w.useful_flops = w.executed_flops = DSL_bf16_mul(DSL_bf16_mul(outputs, w.k), 2);
    w.unique_input = DSL_bf16_mul(DSL_bf16_add(DSL_bf16_mul(w.m, w.k), DSL_bf16_mul(w.k, w.n)), 2);
    w.unique_output = w.source_writes = DSL_bf16_mul(outputs, 2);
    w.output_elements = outputs;
    if (simt) {
        w.ctas = DSL_bf16_mul(w.m, DSL_readiness_ceil(w.n, 128));
        w.threads = 128; w.math_groups = 0; w.panels = w.k;
        w.operand_loads = DSL_bf16_mul(DSL_bf16_mul(outputs, w.k), 2);
        w.source_reads = DSL_bf16_mul(w.operand_loads, 2);
        w.scalar_stores = outputs;
        w.accumulator_bytes = 8 * 128;
        w.simt_volatile_bytes = DSL_bf16_mul(outputs, DSL_bf16_add(DSL_bf16_mul(16, w.k), 8));
        return w;
    }
    const DSL_TILE_PLAN_RECORD &tile = plan.tiles[1];
    const DSL_BF16_SCHEDULE_RECORD &schedule = plan.schedule;
    w.ctas = DSL_bf16_mul(w.m / tile.cta_m, w.n / tile.cta_n);
    w.threads = tile.threads_per_cta;
    w.math_groups = DSL_bf16_mul(tile.cta_m / tile.instruction_m, tile.cta_n / tile.instruction_n);
    w.panels = w.k / tile.cta_k;
    const uint64_t per_panel = DSL_bf16_mul(w.math_groups, tile.cta_k / tile.instruction_k);
    w.atoms = DSL_bf16_mul(DSL_bf16_mul(w.ctas, w.panels), per_panel);
    w.issues = w.atoms;
    w.completions = DSL_bf16_mul(DSL_bf16_mul(w.ctas, w.panels), w.math_groups);
    w.source_reads = DSL_bf16_mul(DSL_bf16_mul(w.ctas, tile.cta_m + tile.cta_n), DSL_bf16_mul(w.k, 2));
    w.operand_loads = w.source_reads / 2;
    w.shared_writes = w.source_reads;
    w.shared_reads = DSL_bf16_mul(w.atoms, (tile.instruction_m + tile.instruction_n) * tile.instruction_k * 2);
    w.accumulator_bytes = DSL_bf16_mul(DSL_bf16_mul(w.math_groups, 128), tile.registers_per_thread * 4);
    if (!schedule.register_fragment) {
        const uint64_t fragment = DSL_bf16_mul(tile.cta_m * tile.cta_n, 4);
        w.fragment_bytes = DSL_bf16_mul(DSL_bf16_mul(w.ctas, fragment), DSL_bf16_add(DSL_bf16_mul(w.panels, 2), 2));
    }
    const BOOL tma = plan.movements[1].engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC;
    // Logical collectives count one request, not variable polling iterations.
    // Completion and all-reader release are not replaced by operand readiness.
    const uint64_t math_threads = DSL_bf16_mul(w.math_groups, 128);
    w.descriptor_builds = DSL_bf16_mul(DSL_bf16_mul(w.ctas, w.panels), math_threads * 2);
    w.descriptor_adds = DSL_bf16_mul(w.descriptor_builds, tile.cta_k / 16 - 1);
    w.scalar_initializations = DSL_bf16_mul(DSL_bf16_mul(w.ctas, w.threads), tile.instruction_n / 2);
    w.copyout_assignments = schedule.register_fragment ? DSL_bf16_mul(outputs, w.panels) : 0;
    w.mma_fences = w.completions;
    w.copy_issues = tma ? DSL_bf16_mul(DSL_bf16_mul(w.ctas, w.panels), tile.cta_m / 64 + tile.cta_n / 64) : 0;
    w.cta_barriers = DSL_bf16_mul(w.ctas, tma ? (schedule.producer_threads ? 2 : w.panels + 1) : w.panels * 2);
    w.ready_epochs = tma ? DSL_bf16_mul(w.ctas, w.panels) : 0;
    w.ready_threads = DSL_bf16_mul(w.ready_epochs, math_threads);
    w.ready_waits = w.ready_threads / 32;
    w.barrier_inits = tma ? DSL_bf16_mul(w.ctas, schedule.slots * (schedule.producer_threads ? 2 : 1)) : 0;
    w.barrier_invalidations = w.barrier_inits;
    const uint64_t startup = schedule.producer_threads ? std::min(w.panels, uint64_t(schedule.slots)) : 1;
    w.startup_panels = tma ? DSL_bf16_mul(w.ctas, startup) : 0;
    w.steady_panels = tma ? DSL_bf16_mul(w.ctas, w.panels - startup) : 0;
    w.drain_groups = tma ? DSL_bf16_mul(w.ctas, w.math_groups) : 0;
    w.release_waits = schedule.producer_threads && w.panels > schedule.slots ?
        DSL_bf16_mul(w.ctas, w.panels - schedule.slots) : 0;
    w.release_arrivals = schedule.producer_threads ? DSL_bf16_mul(w.ctas, w.panels * 4) : 0;
    w.proxy_fences = DSL_bf16_mul(w.ctas, tma ? 3 : w.panels);
    w.scalar_stores = outputs;
    w.packed_stores = schedule.store_bits == 32 ? outputs / 2 : 0;
    w.guards = schedule.store_bits == 32 ? DSL_bf16_mul(w.ctas, math_threads) : 0;
    w.logical_shared = plan.resources.storage.shared_bytes;
    w.dynamic_shared = schedule.dynamic_shared_bytes;
    return w;
}

/* Select inverse corners for service rates, ordinary corners for durations.
 * Unknown is an exception in private evaluation, never a numeric zero rate. */
uint64_t DSL_bf16_range(const DSL_COMPUTE_MODEL_RANGE &range, UINT32 corner, bool rate)
{
    DSL_bf16_need(range.known != 0, "bf16_shadow_unknown_service");
    const uint64_t value = corner == 1 ? range.nominal :
        ((corner == 0) == rate ? range.upper : range.lower);
    DSL_bf16_need(!rate || value, "bf16_shadow_zero_rate");
    return value;
}
/* Charge one explicit shared engine/duration component only for present work. */
void DSL_bf16_charge(uint64_t *term, uint64_t count,
    const DSL_COMPUTE_MODEL_RANGE &range, UINT32 corner, bool rate)
{
    if (!count) return;
    const uint64_t value = DSL_bf16_range(range, corner, rate);
    const uint64_t amount = rate ? DSL_readiness_ceil(count, value) : DSL_bf16_mul(count, value);
    *term = DSL_bf16_add(*term, amount);
}
/* Attribute serial per-SM services and device traffic once per residency round.
 * Full rounds and underfilled last rounds do not multiply engine throughput.
 * These scenarios deliberately assume no overlap; slot depth changes live
 * resources and protocol work, not an invented hidden-latency fraction. */
void DSL_bf16_cost(const DSL_BF16_FIXED_PLAN &plan, const DSL_BF16_SHADOW_MODEL &model,
    const DSL_BF16_SHADOW_ALLOCATION &allocation, const DSL_BF16_SHADOW_WORK &work,
    uint64_t resident, UINT32 corner, bool packed, uint64_t terms[DSL_BF16_SHADOW_TERM_COUNT])
{
    const BOOL simt = model.rates.family == DSL_COMPUTE_SIMT;
    const DSL_COMPUTE_MODEL_RECORD &r = model.rates;
    const DSL_COMPUTE_MODEL_RANGE *s = model.services;
    const uint64_t capacity = DSL_bf16_mul(r.sms, resident);
    const uint64_t counts[] = {work.ctas / capacity, work.ctas % capacity != 0};
    const uint64_t active[] = {capacity, work.ctas % capacity};
    for (UINT32 tail = 0; tail < 2; ++tail) {
        if (!counts[tail]) continue;
        const uint64_t q = DSL_readiness_ceil(active[tail], r.sms);
        uint64_t stage[DSL_BF16_SHADOW_TERM_COUNT] = {};
        const uint64_t outputs = simt ? std::min(UINT64_C(128), work.n) : plan.tiles[1].cta_m * plan.tiles[1].cta_n;
        const uint64_t flops = DSL_bf16_mul(DSL_bf16_mul(outputs, work.k), 2);
        const uint64_t input = simt ? DSL_bf16_mul(outputs * 4, work.k) : work.source_reads / work.ctas;
        const uint64_t per_sm_flops = DSL_bf16_mul(flops, q);
        const uint64_t fragment = (simt ? work.simt_volatile_bytes : work.fragment_bytes) / work.ctas;
        const uint64_t atoms = simt ? 0 : work.atoms / work.ctas;

        const uint64_t input_bytes = DSL_bf16_mul(input, active[tail]);
        const uint64_t output_bytes = DSL_bf16_mul(outputs * 2, active[tail]);
        const uint64_t spills = DSL_bf16_mul(DSL_bf16_add(allocation.spill_read_bytes, allocation.spill_write_bytes), active[tail]);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_DEVICE], DSL_bf16_add(DSL_bf16_add(input_bytes, output_bytes), spills),
            r.metrics[DSL_COMPUTE_MODEL_DEVICE_BYTES], corner, true);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_SHARED], simt ? 0 : DSL_bf16_mul((work.shared_reads + work.shared_writes) / work.ctas, q),
            r.metrics[DSL_COMPUTE_MODEL_SHARED_BYTES], corner, true);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_COMPUTE], per_sm_flops,
            r.metrics[simt ? DSL_COMPUTE_MODEL_SCALAR_FLOPS : DSL_COMPUTE_MODEL_TENSOR_FLOPS], corner, true);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_ISSUE], DSL_bf16_mul(atoms, q), r.metrics[DSL_COMPUTE_MODEL_ISSUE], corner, false);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_ISSUE], simt ? 0 : DSL_bf16_mul(work.copy_issues / work.ctas, q),
            s[DSL_BF16_SHADOW_TMA_ISSUE], corner, false);
        // Typed v1 duration fields are additional gaps after charged service;
        // they exclude that service, avoiding double-counted issue-to-ready time.
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_DEPENDENCY], DSL_bf16_mul(simt ? work.k : atoms, q),
            r.metrics[DSL_COMPUTE_MODEL_RESULT_LATENCY], corner, false);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_DEPENDENCY], DSL_bf16_mul(work.panels, q),
            r.metrics[DSL_COMPUTE_MODEL_GLOBAL_LATENCY], corner, false);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_PREPARE], simt ? DSL_bf16_mul(outputs * 2 * work.k, q) : 0,
            s[DSL_BF16_SHADOW_WIDEN_RATE], corner, true);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_PREPARE], DSL_bf16_mul(fragment, q), s[DSL_BF16_SHADOW_LOCAL_RATE], corner, true);
        const BOOL tma = !simt && plan.movements[1].engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC;
        const uint64_t addresses = DSL_bf16_add(simt ? outputs * 2 * work.k :
            tma ? work.copy_issues / work.ctas : input / 2, outputs);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_PREPARE], DSL_bf16_mul(addresses, q), s[DSL_BF16_SHADOW_ADDRESS_RATE], corner, true);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_PREPARE], q, r.metrics[DSL_COMPUTE_MODEL_PROLOGUE], corner, false);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_PREPARE], simt ? 0 : DSL_bf16_mul(work.panels, q),
            r.metrics[DSL_COMPUTE_MODEL_PREPARATION], corner, false);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_SYNC], simt ? 0 : DSL_bf16_mul(work.cta_barriers / work.ctas, q),
            r.metrics[DSL_COMPUTE_MODEL_SYNC], corner, false);
        const uint64_t register_requests = DSL_bf16_add(DSL_bf16_add(work.descriptor_builds, work.descriptor_adds),
            DSL_bf16_add(work.scalar_initializations, work.copyout_assignments));
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_PREPARE], simt ? 0 : DSL_bf16_mul(register_requests / work.ctas, q),
            s[DSL_BF16_SHADOW_REGISTER_RATE], corner, true);
        const uint64_t protocol_counts[] = {work.ready_waits, work.release_waits, work.release_arrivals,
            work.barrier_inits, work.proxy_fences, work.completions, work.completions,
            work.mma_fences, work.ready_epochs, work.barrier_invalidations};
        const UINT32 protocol_fields[] = {DSL_BF16_SHADOW_READY, DSL_BF16_SHADOW_RELEASE_WAIT,
            DSL_BF16_SHADOW_RELEASE_ARRIVE, DSL_BF16_SHADOW_BARRIER_INIT, DSL_BF16_SHADOW_PROXY_FENCE,
            DSL_BF16_SHADOW_COMMIT, DSL_BF16_SHADOW_WAIT_ZERO, DSL_BF16_SHADOW_MMA_FENCE,
            DSL_BF16_SHADOW_READY_ARRIVE, DSL_BF16_SHADOW_BARRIER_INVALIDATE};
        for (UINT32 index = 0; index < 10; ++index)
            DSL_bf16_charge(&stage[DSL_BF16_SHADOW_SYNC], simt ? 0 : DSL_bf16_mul(protocol_counts[index] / work.ctas, q),
                s[protocol_fields[index]], corner, false);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_EPILOGUE], DSL_bf16_mul(packed ? outputs / 2 : outputs, q),
            s[packed ? DSL_BF16_SHADOW_PAIR_RNE_RATE : DSL_BF16_SHADOW_SCALAR_RNE_RATE], corner, true);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_EPILOGUE], simt ? 0 : DSL_bf16_mul(work.guards / work.ctas, q),
            s[DSL_BF16_SHADOW_GUARD], corner, false);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_EPILOGUE], DSL_bf16_mul(outputs, q),
            r.metrics[DSL_COMPUTE_MODEL_EPILOGUE_ELEMENTS], corner, true);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_DEPENDENCY], simt ? DSL_bf16_mul(work.k, q) : 0,
            s[DSL_BF16_SHADOW_SIMT_MUL_DEP], corner, false);
        DSL_bf16_charge(&stage[DSL_BF16_SHADOW_DEPENDENCY], simt ? DSL_bf16_mul(work.k, q) : 0,
            s[DSL_BF16_SHADOW_SIMT_ADD_DEP], corner, false);

        for (UINT32 term = 0; term < DSL_BF16_SHADOW_LAUNCH; ++term)
            terms[term] = DSL_bf16_add(terms[term], DSL_bf16_mul(stage[term], counts[tail]));
    }
}
/* Output errors remain optional diagnostics, never an executable fallback. */
BOOL DSL_bf16_shadow_error(FILE *file, const char *reason)
{
    if (file) fprintf(file, "BF16 shadow: %s\n", reason);
    return FALSE;
}
}

/* Build an unknown wrapper without adding target rates or allocation evidence. */
BOOL DSL_bf16_shadow_unknown(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_GPU_DEVICE_CONTEXT *context, UINT32 family, DSL_BF16_SHADOW_MODEL *model)
{
    if (!plan || !model || (family != DSL_COMPUTE_SIMT && (!plan->wgmma || family != DSL_COMPUTE_WGMMA))) return FALSE;
    DSL_BF16_SHADOW_MODEL value = {};
    value.version = 1; value.binding = DSL_gpu_plan_stamp(context);
    if (!DSL_gpu_plan_stamp_equal(value.binding, plan->stamp) ||
        !DSL_compute_model_unknown(plan->wgmma ? plan->compute.profile_id : 2, family, &value.rates)) return FALSE;
    *model = value;
    return TRUE;
}

/* Decode the immutable source-bound candidate first. Publish work even when
 * timing/allocation is incomplete, but never substitute zero-valued costs. */
BOOL DSL_bf16_shadow_analyze(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_GPU_DEVICE_CONTEXT *context, const DSL_BF16_SHADOW_MODEL *model,
    const DSL_BF16_SHADOW_ALLOCATION *allocation, uint64_t working_items,
    DSL_BF16_SHADOW_RESULT *result, FILE *diagnostic)
{
    if (!plan || !model || !allocation || !result || plan->optimization_level < 3 ||
        !DSL_bf16_model_valid(*plan, *model, *allocation)) return DSL_bf16_shadow_error(diagnostic, "invalid typed model or allocation");
    DSL_BF16_FIXED_RECIPE recipe;
    if (!DSL_bf16_plan_decode(plan, &plan->source, context, plan->request, plan->pack_stores,
            plan->optimization_level, &recipe, diagnostic)) return FALSE;
    try {
        DSL_BF16_SHADOW_RESULT out = {};
        const BOOL simt = model->rates.family == DSL_COMPUTE_SIMT;
        out.version = 1; out.source = plan->source;
        out.alignment = allocation->alignment; out.warm_reuse = model->warm_reuse;
        out.tensor_map_bytes = model->tensor_map_bytes;
        out.launch_service = model->rates.metrics[DSL_COMPUTE_MODEL_LAUNCH];
        for (UINT32 i = 0; i < 6; ++i) out.host_services[i] = model->services[DSL_BF16_SHADOW_MAP_SETUP + i];
        out.source_line = SRCPOS_linenum(plan->source.position);
        out.resources = model->rates.resources; out.sms = model->rates.sms; out.resident_cap = model->rates.resident_cap;
        out.family = model->rates.family; out.profile = model->rates.compute_profile_id;
        out.scenario = model->rates.scenario_id; out.unit = model->rates.unit; out.provenance = model->rates.provenance;
        out.owner_pu_st = plan->source.owner_pu_st; out.semantic_node_id = plan->source.semantic_node_id;
        out.semantic_value_id = plan->source.values[2]; out.generation = plan->source.precision.generation;
        out.binding = plan->stamp;
        out.numerical = plan->wgmma ? plan->precision.effective : plan->source.precision.effective;
        DSL_bf16_need(working_items != 0, "bf16_shadow_work_budget");
        out.work = DSL_bf16_work(*plan, simt); out.eligible = 1;
        if (!allocation->known || !model->rates.configured) { *result = out; return TRUE; }
        // This serialized-service adapter uses constant working space. Uneven
        // SIMT CTA columns retain counts but no fabricated uniform-grid cost.
        const uint64_t shared = DSL_bf16_add(allocation->shared_static_bytes, simt ? 0 : plan->schedule.dynamic_shared_bytes);
        const uint64_t registers = std::max(allocation->math_register_bytes, allocation->producer_register_bytes);
        DSL_GEMM_OCCUPANCY_RESULT occupancy;
        DSL_bf16_need(DSL_gemm_occupancy(model->rates.resources, 32, model->rates.sms,
            out.work.threads, registers, shared, out.work.ctas, &occupancy), "bf16_shadow_invalid_resources");
        out.occupancy_known = 1; out.rounded_registers = occupancy.registers; out.rounded_shared = occupancy.shared;
        out.resident = std::min(occupancy.resident, uint64_t(model->rates.resident_cap));
        out.limiting = occupancy.limiting | (out.resident == model->rates.resident_cap ? 32 : 0);
        out.eligible = out.resident != 0;
        const uint64_t capacity = DSL_bf16_mul(model->rates.sms, out.resident);
        out.full_rounds = capacity ? out.work.ctas / capacity : 0;
        out.tail_ctas = capacity ? out.work.ctas % capacity : 0;
        out.unused_slots = out.tail_ctas ? capacity - out.tail_ctas : 0;
        if (!out.eligible || (simt && out.work.n > 128 && out.work.n % 128)) { *result = out; return TRUE; }
        const BOOL guarded = !simt && plan->schedule.store_bits == 32;
        for (UINT32 corner = 0; corner < 3; ++corner) {
            uint64_t worst[DSL_BF16_SHADOW_TERM_COUNT] = {};
            uint64_t best = UINT64_MAX, nominal = 0;
            for (UINT32 branch = 0; branch < (guarded && !allocation->alignment ? 2u : 1u); ++branch) {
                const BOOL packed = guarded && (allocation->alignment == 4 || (!allocation->alignment && branch));
                uint64_t terms[DSL_BF16_SHADOW_TERM_COUNT] = {};
                try { DSL_bf16_cost(*plan, *model, *allocation, out.work, out.resident, corner, packed, terms); }
                catch (const std::runtime_error &error) {
                    if (!strcmp(error.what(), "bf16_shadow_unknown_service")) { *result = out; return TRUE; }
                    throw;
                }
                uint64_t total = 0;
                for (UINT32 term = 0; term < DSL_BF16_SHADOW_LAUNCH; ++term) total = DSL_bf16_add(total, terms[term]);
                const BOOL selected = corner == 0 ? total < best : total >= nominal;
                best = std::min(best, total);
                nominal = std::max(nominal, total);
                if (selected) memcpy(worst, terms, sizeof(worst));
            }
            out.costs[DSL_BF16_SHADOW_KERNEL][corner] = corner == 0 ? best : nominal;
            memcpy(out.terms[corner], worst, sizeof(worst));
        }
        out.known_mask |= 1u << DSL_BF16_SHADOW_KERNEL;
        if (model->rates.metrics[DSL_COMPUTE_MODEL_LAUNCH].known) {
            for (UINT32 corner = 0; corner < 3; ++corner) {
                out.terms[corner][DSL_BF16_SHADOW_LAUNCH] = DSL_bf16_range(model->rates.metrics[DSL_COMPUTE_MODEL_LAUNCH], corner, false);
                out.costs[DSL_BF16_SHADOW_WARM][corner] = DSL_bf16_add(out.costs[DSL_BF16_SHADOW_KERNEL][corner], out.terms[corner][DSL_BF16_SHADOW_LAUNCH]);
            }
            for (UINT32 corner = 0; corner < 3; ++corner) {
                if (!model->services[DSL_BF16_SHADOW_HOST_SYNC].known) continue;
                const uint64_t completion = DSL_bf16_range(model->services[DSL_BF16_SHADOW_HOST_SYNC], corner, false);
                out.terms[corner][DSL_BF16_SHADOW_COMPLETION] = completion;
                out.costs[DSL_BF16_SHADOW_WARM][corner] = DSL_bf16_add(out.costs[DSL_BF16_SHADOW_WARM][corner], completion);
            }
            if (model->warm_reuse && model->services[DSL_BF16_SHADOW_HOST_SYNC].known)
                out.known_mask |= 1u << DSL_BF16_SHADOW_WARM;
            const BOOL maps = !simt && plan->movements[1].engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC;
            BOOL setup = !maps || model->tensor_map_bytes != 0;
            for (UINT32 index = DSL_BF16_SHADOW_MAP_SETUP; index < DSL_BF16_SHADOW_SERVICE_COUNT; ++index)
                if ((index != DSL_BF16_SHADOW_MAP_SETUP || (!simt && plan->movements[1].engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC)) && !model->services[index].known) setup = FALSE;
            if (setup) {
                for (UINT32 corner = 0; corner < 3; ++corner) {
                    uint64_t host = 0;
                    DSL_bf16_charge(&host, !simt && plan->movements[1].engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC ? 2 : 0, model->services[DSL_BF16_SHADOW_MAP_SETUP], corner, false);
                    DSL_bf16_charge(&host, maps ? 5 : 3, model->services[DSL_BF16_SHADOW_HOST_ALLOC], corner, false);
                    const uint64_t upload = DSL_bf16_add(out.work.unique_input, maps ? DSL_bf16_mul(model->tensor_map_bytes, 2) : 0);
                    DSL_bf16_charge(&host, upload, model->services[DSL_BF16_SHADOW_UPLOAD], corner, false);
                    DSL_bf16_charge(&host, out.work.unique_output, model->services[DSL_BF16_SHADOW_DOWNLOAD], corner, false);
                    DSL_bf16_charge(&host, maps ? 5 : 3, model->services[DSL_BF16_SHADOW_HOST_FREE], corner, false);
                    out.terms[corner][DSL_BF16_SHADOW_HOST] = host;
                    out.costs[DSL_BF16_SHADOW_SETUP][corner] = DSL_bf16_add(out.costs[DSL_BF16_SHADOW_WARM][corner], host);
                }
                out.known_mask |= 1u << DSL_BF16_SHADOW_SETUP;
            }
        }
        for (UINT32 objective = 0; objective < 3; ++objective)
            if (out.known_mask & (1u << objective)) {
                const bool ordered = out.costs[objective][0] <= out.costs[objective][1] &&
                    out.costs[objective][1] <= out.costs[objective][2];
                Is_True(ordered, ("BF16 shadow: validated service corners must produce an ordered objective envelope"));
                DSL_bf16_need(ordered, "bf16_shadow_nonmonotonic_envelope");
            }
        *result = out; return TRUE;
    } catch (const std::exception &error) { return DSL_bf16_shadow_error(diagnostic, error.what()); }
}

/* Frame complete source/model/recipe dependencies, never an abbreviated hash
 * or padding bytes. Validity itself is rechecked before every cache probe. */
std::string DSL_bf16_shadow_key(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_BF16_SHADOW_MODEL *model, const DSL_BF16_SHADOW_ALLOCATION *allocation)
{
    if (!plan || !model || !allocation || !DSL_bf16_model_valid(*plan, *model, *allocation)) return std::string();
    std::ostringstream out;
    out << "bf16-shadow-v1;" << plan->source.owner_pu_st << ';' << plan->source.semantic_node_id << ';'
        << plan->source.mapped_source_identity << ';' << plan->source.position << ';'
        << plan->source.m << ';' << plan->source.n << ';' << plan->source.k << ';'
        << plan->source.precision.generation << ';' << plan->source.precision.acceptance_id << ';'
        << plan->optimization_level << ';' << plan->wgmma << ';';
    for (UINT32 index = 0; index < 3; ++index) out << plan->source.values[index] << ';' << plan->source.descriptors[index] << ';';
    DSL_bf16_numerical_key(out, plan->source.precision.declared);
    DSL_bf16_numerical_key(out, plan->source.precision.effective);
    DSL_bf16_numerical_key(out, plan->precision.declared);
    DSL_bf16_numerical_key(out, plan->precision.effective);
    out << plan->source.precision.operand_precision << ';' << plan->source.precision.internal_precision_bits << ';'
        << plan->source.precision.internal_evidence_kind << ';' << plan->source.precision.internal_evidence_id << ';';
    DSL_bf16_field(out, plan->stamp.resource); DSL_bf16_field(out, plan->stamp.execution);
    DSL_bf16_field(out, plan->stamp.budget); DSL_bf16_field(out, plan->stamp.context);
    const DSL_TILE_PLAN_RECORD &tile = plan->tiles[1];
    out << tile.id << ';' << tile.site_id << ';' << tile.cta_m << ';' << tile.cta_n << ';' << tile.cta_k << ';'
        << tile.instruction_m << ';' << tile.instruction_n << ';' << tile.instruction_k << ';'
        << tile.source_evolution_node_id << ';' << tile.result_evolution_node_id << ';'
        << plan->compute.profile_id << ';' << plan->compute.plan_id << ';' << plan->compute.generation << ';';
    const DSL_BF16_SCHEDULE_RECORD &schedule = plan->schedule;
    out << schedule.register_fragment << ';' << schedule.slots << ';' << schedule.producer_threads << ';'
        << schedule.store_bits << ';' << schedule.alignment_guard << ';' << schedule.shared_alignment << ';'
        << schedule.swizzle_bytes << ';' << schedule.release_event << ';' << schedule.profile_revision << ';'
        << schedule.device_id << ';' << schedule.ptx << ';' << schedule.toolkit << ';' << schedule.dynamic_shared_bytes << ';';
    const DSL_COMPUTE_MODEL_RECORD &r = model->rates;
    out << model->warm_reuse << ';' << model->tensor_map_bytes << ';' << model->version << ';' << r.id << ';' << r.revision << ';' << r.compute_profile_id << ';' << r.family << ';'
        << r.arch_id << ';' << r.provenance << ';' << r.unit << ';' << r.scenario_id << ';' << r.configured << ';'
        << r.sms << ';' << r.resident_cap << ';' << r.queue_capacity << ';' << r.tmem_cap_known << ';' << r.tmem_ctas_per_sm << ';';
    const DSL_HARDWARE_RESOURCE_RECORD &resource = r.resources;
    const uint64_t resources[] = {resource.max_blocks,resource.max_warps,resource.max_threads,resource.max_threads_per_cta,
        resource.registers_per_sm,resource.max_registers_per_thread,resource.register_quantum,resource.register_warp_quantum,
        resource.shared_capacity,resource.shared_budget,resource.shared_quantum,resource.shared_reserved};
    for (UINT32 index = 0; index < 12; ++index) out << resources[index] << ';';
    for (UINT32 index = 0; index < DSL_COMPUTE_MODEL_METRIC_COUNT + DSL_BF16_SHADOW_SERVICE_COUNT; ++index) {
        const DSL_COMPUTE_MODEL_RANGE &range = index < DSL_COMPUTE_MODEL_METRIC_COUNT ? r.metrics[index] : model->services[index - DSL_COMPUTE_MODEL_METRIC_COUNT];
        out << range.known << ';' << range.lower << ';' << range.nominal << ';' << range.upper << ';';
    }
    out << allocation->known << ';' << allocation->alignment << ';' << allocation->math_register_bytes << ';'
        << allocation->producer_register_bytes << ';' << allocation->shared_static_bytes << ';'
        << allocation->spill_read_bytes << ';' << allocation->spill_write_bytes << ';';
    return out.str();
}

/* The shared owner reserves before calling the pure analyzer. Rejected input
 * cannot retrieve a previous valid payload merely by matching a partial key. */
BOOL DSL_bf16_shadow_evaluate(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_GPU_DEVICE_CONTEXT *context, const DSL_BF16_SHADOW_MODEL *model,
    const DSL_BF16_SHADOW_ALLOCATION *allocation, DSL_H3_SEARCH *owner,
    DSL_BF16_SHADOW_RESULT *result, BOOL *cache_hit, FILE *diagnostic)
{
    if (!plan || !owner || !result || !cache_hit || !model || !allocation) return FALSE;
    DSL_BF16_FIXED_RECIPE decoded;
    if (!DSL_bf16_plan_decode(plan, &plan->source, context, plan->request, plan->pack_stores,
            plan->optimization_level, &decoded, diagnostic)) return FALSE;
    try {
        const std::string key = DSL_bf16_shadow_key(plan, model, allocation);
        if (key.empty()) return FALSE;
        std::ostringstream site;
        site << "bf16-source-v1;" << plan->source.owner_pu_st << ';' << plan->source.semantic_node_id << ';'
            << plan->source.precision.generation << ';';
        DSL_bf16_numerical_key(site, plan->source.precision.effective);
        DSL_BF16_SHADOW_RESULT value = {};
        bool hit = false;
        DSL_H3_TYPED_TICKET ticket;
        std::string reason;
        if (!owner->Begin_typed(site.str(), key, sizeof(value), &value, &hit, &ticket, reason))
            return DSL_bf16_shadow_error(diagnostic, reason.c_str());
        if (!hit) {
            const uint64_t items = owner->Working_items(sizeof(value));
            const BOOL success = items && DSL_bf16_shadow_analyze(plan, context, model, allocation, items, &value, diagnostic);
            const bool finished = owner->Finish_typed(&ticket, &value, sizeof(value), success != FALSE,
                success ? "bf16_shadow_estimated_or_unknown" : "bf16_shadow_refused");
            if (!finished || !success) return FALSE;
        }
        *result = value; *cache_hit = hit;
        return TRUE;
    } catch (const std::exception &error) { return DSL_bf16_shadow_error(diagnostic, error.what()); }
}

/* A complete source/scenario/objective comparison is independent of forced
 * execution. Unknown contenders prevent bounded promotion, and ties are stable. */
BOOL DSL_bf16_shadow_rank(const DSL_BF16_SHADOW_RESULT *results, UINT32 count,
    UINT32 objective, BOOL complete_catalog, UINT32 *nominal, UINT32 *bounded)
{
    if (!results || !count || count > 15 || objective >= 3 || !nominal || !bounded) return FALSE;
    UINT32 best = 0;
    for (UINT32 index = 0; index < count; ++index) {
        const DSL_BF16_SHADOW_RESULT &r = results[index];
        const DSL_BF16_SHADOW_RESULT &first = results[0];
        if (r.known_mask && (r.unit != DSL_OPT_COST_UNIT_CYCLES || r.provenance != DSL_COMPUTE_MODEL_SYNTHETIC ||
            !r.scenario || !r.occupancy_known || !r.resident || !r.sms || !r.resident_cap ||
            !DSL_hardware_resources_valid(r.resources) || !r.eligible || !(r.known_mask & 1u))) return FALSE;
        if ((!r.eligible && (!r.occupancy_known || r.resident)) ||
            !DSL_bf16_source_equal(&r.source, &first.source) || r.alignment != first.alignment ||
            (objective != DSL_BF16_SHADOW_KERNEL && (r.warm_reuse != first.warm_reuse ||
             memcmp(&r.host_services[5], &first.host_services[5], sizeof(r.host_services[5])) ||
             memcmp(&r.launch_service, &first.launch_service, sizeof(r.launch_service)))) ||
            (objective == DSL_BF16_SHADOW_SETUP && (r.tensor_map_bytes != first.tensor_map_bytes ||
             memcmp(r.host_services, first.host_services, sizeof(r.host_services))))) return FALSE;
        if (r.version != 1 || r.eligible > 1 || r.occupancy_known > 1 || (r.known_mask & ~7u) ||
            (r.family != DSL_COMPUTE_SIMT && r.family != DSL_COMPUTE_WGMMA) ||
            r.sms != first.sms || r.resident_cap != first.resident_cap ||
            memcmp(&r.resources, &first.resources, sizeof(r.resources)) || r.owner_pu_st != first.owner_pu_st || r.semantic_node_id != first.semantic_node_id ||
            r.semantic_value_id != first.semantic_value_id || r.generation != first.generation ||
            r.work.m != first.work.m || r.work.n != first.work.n || r.work.k != first.work.k ||
            r.scenario != first.scenario || r.unit != first.unit || r.provenance != first.provenance ||
            !DSL_gpu_plan_stamp_equal(r.binding, first.binding) || memcmp(&r.numerical, &first.numerical, sizeof(r.numerical))) return FALSE;
        for (UINT32 boundary = 0; boundary < 3; ++boundary)
            if ((r.known_mask & (1u << boundary)) &&
                (r.costs[boundary][0] > r.costs[boundary][1] || r.costs[boundary][1] > r.costs[boundary][2] ||
                 r.costs[boundary][2] == UINT64_MAX)) return FALSE;
        if (r.eligible && (r.known_mask & (1u << objective)) &&
            (!best || r.costs[objective][1] < results[best - 1].costs[objective][1])) best = index + 1;
    }
    UINT32 separated = best;
    if (!complete_catalog) separated = 0;
    if (best) for (UINT32 index = 0; index < count; ++index)
        if (index + 1 != best && results[index].eligible &&
            (!(results[index].known_mask & (1u << objective)) ||
             results[best - 1].costs[objective][2] >= results[index].costs[objective][0])) separated = 0;
    *nominal = best; *bounded = separated;
    return TRUE;
}

/* Inspect conditional work and estimates separately from selected WHIRL. */
void DSL_bf16_shadow_print(FILE *file, UINT32 ordinal, const DSL_BF16_SHADOW_RESULT *r)
{
    if (!file || !r || r->version != 1) return;
    fprintf(file, "AI_BF16_SHADOW 1 candidate=%u family=%u profile=%u source=%u node=%u generation=%llu "
        "M=%llu N=%llu K=%llu ctas=%llu panels=%llu atoms=%llu useful_flops=%llu executed_flops=%llu "
        "source_reads=%llu source_writes=%llu shared_reads=%llu shared_writes=%llu logical_fragment_bytes=%llu "
        "ready=%llu complete=%llu release_wait=%llu release_arrive=%llu logical_smem=%llu dynamic_smem=%llu "
        "occupancy_known=%u resident=%llu rounded_rf=%llu rounded_smem=%llu full_rounds=%llu tail_ctas=%llu unused_slots=%llu "
        "unit=%u provenance=%u allocation=caller_supplied_or_unknown internal_bits=unknown "
        "scenario=serialized_service_no_overlap rank=shadow_only GPU_timing=unknown source_line=%u\n",
        ordinal,r->family,r->profile,r->owner_pu_st,r->semantic_node_id,(unsigned long long)r->generation,
        (unsigned long long)r->work.m,(unsigned long long)r->work.n,(unsigned long long)r->work.k,
        (unsigned long long)r->work.ctas,(unsigned long long)r->work.panels,(unsigned long long)r->work.atoms,
        (unsigned long long)r->work.useful_flops,(unsigned long long)r->work.executed_flops,
        (unsigned long long)r->work.source_reads,(unsigned long long)r->work.source_writes,
        (unsigned long long)r->work.shared_reads,(unsigned long long)r->work.shared_writes,
        (unsigned long long)r->work.fragment_bytes,(unsigned long long)r->work.ready_waits,
        (unsigned long long)r->work.completions,(unsigned long long)r->work.release_waits,
        (unsigned long long)r->work.release_arrivals,(unsigned long long)r->work.logical_shared,
        (unsigned long long)r->work.dynamic_shared,r->occupancy_known,(unsigned long long)r->resident,
        (unsigned long long)r->rounded_registers,(unsigned long long)r->rounded_shared,
        (unsigned long long)r->full_rounds,(unsigned long long)r->tail_ctas,(unsigned long long)r->unused_slots,
        r->unit,r->provenance,r->source_line);
    for (UINT32 objective = 0; objective < 3; ++objective) {
        fprintf(file, "AI_BF16_SHADOW 1 COST candidate=%u objective=%s ", ordinal,
            objective == 0 ? "kernel" : objective == 1 ? "warm_invocation" : "setup_inclusive");
        if (!(r->known_mask & (1u << objective))) fprintf(file, "estimate=unknown");
        else fprintf(file, "lower=%llu nominal=%llu upper=%llu", (unsigned long long)r->costs[objective][0],
            (unsigned long long)r->costs[objective][1],(unsigned long long)r->costs[objective][2]);
        fprintf(file, " measured=0 execution=unchanged source_line=%u\n", r->source_line);
    }
}
