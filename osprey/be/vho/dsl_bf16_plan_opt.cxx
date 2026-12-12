/* Copyright (C) 2026 Open64 Project */

/* VHO source/target-derived BF16 catalog and selected-only handoff. Admission
 * facts expose complete P7/P8/compute/P9 tuples on demand; forced requests filter
 * this catalog without a historical decision journal or cost winner. Current-contract
 * checks protect final lowering while fixed request/fallback behavior and .B
 * layouts remain unchanged. Runtime records die with the driver-owned PU scope.
 * Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include "dsl_bf16_plan_opt.h"
#include <string.h>
#include <limits.h>

/* Reject a detached request without publishing output or changing WHIRL. */
static BOOL DSL_bf16_plan_error(FILE *diagnostic, const char *reason)
{
    if (diagnostic)
        fprintf(diagnostic, "BF16 fixed plan: %s\n", reason);
    return FALSE;
}

/* Compare actual source identities and semantic precision, not padding. */
BOOL DSL_bf16_source_equal(const VHO_DSL_BF16_GEMM_SOURCE *left,
    const VHO_DSL_BF16_GEMM_SOURCE *right)
{
    if (!left || !right || left->m != right->m || left->n != right->n ||
        left->k != right->k || left->position != right->position ||
        left->owner_pu_st != right->owner_pu_st ||
        left->mapped_source_identity != right->mapped_source_identity ||
        left->semantic_node_id != right->semantic_node_id ||
        !DSL_precision_contract_equal(&left->precision, &right->precision))
        return FALSE;
    for (UINT32 index = 0; index < 3; ++index)
        if (left->values[index] != right->values[index] ||
            left->descriptors[index] != right->descriptors[index])
            return FALSE;
    return TRUE;
}

/* Validate source-bound shared rows before decode, forming links only here.
 * Owned plans stay copy-safe; rejection publishes no controls or IR. */
static BOOL DSL_bf16_plan_verify(const DSL_BF16_FIXED_PLAN &fixed, FILE *diagnostic)
{
    if (fixed.wgmma > 1 || fixed.request > 11 || fixed.pack_stores > 1 ||
        fixed.execution != (fixed.optimization_level >= 3 ?
            VHO_DSL_TYPED_SIMT_GRID : VHO_DSL_TYPED_SIMT_SERIAL))
        return DSL_bf16_plan_error(diagnostic, "invalid execution disposition");
    if (!fixed.wgmma)
        return !fixed.compute.id && !fixed.plan.id && !fixed.disposition.status;
    if (fixed.acceptance_flags != VHO_DSL_WGMMA_ACCEPT_ISA || !fixed.request ||
        fixed.optimization_level < 3 ||
        fixed.tiles[1].instruction_family != DSL_TILE_INSTRUCTION_WGMMA)
        return DSL_bf16_plan_error(diagnostic, "invalid forced compute disposition");
    // Precision is inherited from the actual strict source. Only the reviewed
    // explicit experimental permission differs; self-consistent substitutions
    // of span, evidence or declared state cannot manufacture a new contract.
    DSL_NUMERICAL_CONTRACT_RECORD accepted = fixed.source.precision.effective;
    accepted.permissions = DSL_ACC_PERMISSION_REASSOCIATE;
    DSL_PRECISION_CONTRACT_RECORD expected;
    if (!DSL_precision_contract_resolve(&accepted, fixed.source.precision.acceptance_id,
            fixed.source.precision.generation, &expected, diagnostic) ||
        !DSL_precision_contract_equal(&expected, &fixed.precision))
        return DSL_bf16_plan_error(diagnostic, "source acceptance changed");
    const DSL_TILE_PLAN_RECORD &tile = fixed.tiles[1];
    if (fixed.tile_site.source_evolution_node_id != fixed.tile_site.semantic_root_id ||
        tile.source_evolution_node_id != fixed.tile_site.semantic_root_id ||
        fixed.tiles[0].source_evolution_node_id != fixed.tile_site.semantic_root_id ||
        fixed.tiles[0].result_evolution_node_id != fixed.tile_site.semantic_root_id ||
        fixed.compute.semantic_node_id != fixed.source.semantic_node_id ||
        fixed.candidate.source_evolution_node_id != tile.source_evolution_node_id ||
        fixed.candidate.result_evolution_node_id != tile.result_evolution_node_id ||
        tile.candidate_id != fixed.candidate.id ||
        fixed.movements[1].candidate_id != fixed.candidate.id)
        return DSL_bf16_plan_error(diagnostic, "P9 compute lineage changed");
    for (UINT32 index = 0; index < 2; ++index)
        if (fixed.tiles[index].problem_m != fixed.source.m ||
            fixed.tiles[index].problem_n != fixed.source.n ||
            fixed.tiles[index].problem_k != fixed.source.k)
            return DSL_bf16_plan_error(diagnostic, "source problem extents changed");
    DSL_COMPUTE_REALIZATION_LINKS links = {};
    links.owner_pu_st = fixed.source.owner_pu_st;
    links.arch_id = DSL_HARDWARE_ARCH_SM_90A;
    links.region_id = 1;
    links.source_identity_id = fixed.source.mapped_source_identity ? fixed.source.mapped_source_identity : 1;
    links.generation = fixed.source.precision.generation;
    links.numerical_acceptance_id = fixed.precision.acceptance_id;
    links.site = &fixed.tile_site;
    links.tile = &fixed.tiles[1];
    links.plan = &fixed.plan;
    links.representations = fixed.representations;
    links.representation_count = 4;
    links.numerical = &fixed.precision.effective;
    links.protocol = &fixed.protocol;
    links.resources = &fixed.resources;
    links.fallback = &fixed.fallback;
    const DSL_BF16_CANDIDATE_LINKS candidate = {
        &fixed.precision, &fixed.schedule, &fixed.fetch_site,
        &fixed.movements[1], &fixed.stages[1], &fixed.operands[2]
    };
    if (!DSL_compute_bf16_realization_verify(&fixed.compute, &links, &candidate, diagnostic) ||
        !DSL_opt_plan_forced_disposition_verify(&fixed.plan, &fixed.candidate,
            &fixed.member, &fixed.disposition, fixed.source.owner_pu_st,
            fixed.source.semantic_node_id, fixed.request, fixed.source.precision.generation,
            DSL_TARGET_PROFILE_NVIDIA_HOPPER, diagnostic))
        return FALSE;
    // A closed local projection binds real value/type identities. It does not
    // insert source roots, fragments or physical descriptors into mapped tables.
    for (UINT32 index = 0; index < 4; ++index) {
        const UINT32 source = index < 2 ? index : 2;
        if (fixed.representations[index].semantic_value_id != fixed.source.values[source] ||
            fixed.representations[index].descriptor_ty != fixed.source.descriptors[source] ||
            fixed.representations[index].semantic_root_id != source + 1)
            return DSL_bf16_plan_error(diagnostic, "source representation changed");
    }
    const DSL_TILE_PLAN_IR_CREATE_INFO tile_info = {
        fixed.source.owner_pu_st, &fixed.tile_site, 1, fixed.tiles, 2, fixed.tile_stages, 2
    };
    DSL_TILE_PLAN_IR *tiles = DSL_tile_plan_ir_create(&tile_info, diagnostic);
    if (!tiles) return FALSE;
    DSL_tile_plan_ir_destroy(tiles);
    const DSL_FETCH_PIPELINE_IR_CREATE_INFO fetch_info = {
        fixed.source.owner_pu_st, &fixed.fetch_site, 1, fixed.movements, 2,
        fixed.operands, 4, fixed.stages, fixed.schedule.slots + 1
    };
    DSL_FETCH_PIPELINE_IR *fetch = DSL_fetch_pipeline_ir_create(&fetch_info, diagnostic);
    if (!fetch) return FALSE;
    DSL_fetch_pipeline_ir_destroy(fetch);
    return TRUE;
}

/* Convert one previously admitted recipe into canonical shared rows. Keep
 * strict source precision separate from the explicit experimental acceptance;
 * baseline rows partition structural demand, never executable fallback or cost. */
BOOL DSL_bf16_plan_build(const VHO_DSL_BF16_GEMM_SOURCE *source,
    const DSL_BF16_FIXED_RECIPE *recipe, const DSL_GPU_DEVICE_CONTEXT *context,
    UINT32 request, UINT32 pack_stores, UINT32 optimization_level,
    DSL_BF16_FIXED_PLAN *result, FILE *diagnostic)
{
    if (!source || !recipe || !result || request > 11 || pack_stores > 1 ||
        !source->owner_pu_st || !source->semantic_node_id || !source->position ||
        !source->m || !source->n || !source->k || recipe->wgmma > 1 ||
        recipe->register_fragment > 1 || recipe->execution !=
            (optimization_level >= 3 ? VHO_DSL_TYPED_SIMT_GRID : VHO_DSL_TYPED_SIMT_SERIAL))
        return DSL_bf16_plan_error(diagnostic, "invalid source or fixed request");
    DSL_PRECISION_CONTRACT_RECORD source_precision;
    if (!DSL_precision_contract_resolve(&source->precision.declared, 4, 1, &source_precision, diagnostic) ||
        !DSL_precision_contract_equal(&source_precision, &source->precision) ||
        source_precision.effective.source_format != DSL_ACC_FORMAT_BF16 ||
        source_precision.effective.input_format != DSL_ACC_FORMAT_BF16 ||
        source_precision.effective.output_format != DSL_ACC_FORMAT_BF16 ||
        source_precision.effective.product_format != DSL_ACC_FORMAT_F32 ||
        source_precision.effective.partial_format != DSL_ACC_FORMAT_F32 ||
        source_precision.effective.outer_format != DSL_ACC_FORMAT_F32 ||
        source_precision.effective.permissions || source_precision.effective.maximum_span != source->k)
        return DSL_bf16_plan_error(diagnostic, "stale source precision");
    for (UINT32 index = 0; index < 3; ++index)
        if (!source->values[index] || !source->descriptors[index])
            return DSL_bf16_plan_error(diagnostic, "missing source identity");
    DSL_BF16_FIXED_PLAN fixed = {};
    fixed.source = *source;
    fixed.stamp = DSL_gpu_plan_stamp(context);
    fixed.request = request;
    fixed.pack_stores = pack_stores;
    fixed.optimization_level = optimization_level;
    fixed.execution = recipe->execution;
    fixed.wgmma = recipe->wgmma;
    if (!fixed.wgmma) {
        if (!DSL_bf16_plan_verify(fixed, diagnostic)) return FALSE;
        *result = fixed;
        return TRUE;
    }
    const VHO_DSL_WGMMA_CONTROL &control = recipe->control;
    DSL_COMPUTE_PROFILE_RECORD profile;
    if (!request || optimization_level < 3 || !context || !context->Imported() ||
        context->Device() != "h20_96gb" || context->Architecture() != "sm_90a" ||
        !DSL_compute_profile_get(control.profile_id, &profile) || control.enable != 1 ||
        profile.instruction_n != (control.atom_n ? control.atom_n : 64) ||
        control.arch_id != profile.arch_id || control.acceptance_flags != VHO_DSL_WGMMA_ACCEPT_ISA ||
        control.reserved || (control.stage_k != 0 && control.stage_k != 64) ||
        (control.tma_slots != 0 && (control.tma_slots < 2 || control.tma_slots > 4)) ||
        (control.output_store_bits != 0 && control.output_store_bits != 32) ||
        (control.tile_m == 0) != (control.tile_n == 0) ||
        (control.atom_n != 0 && control.atom_n != 128))
        return DSL_bf16_plan_error(diagnostic, "unsupported fixed admission");
    fixed.acceptance_flags = control.acceptance_flags;
    DSL_NUMERICAL_CONTRACT_RECORD numerical = source_precision.effective;
    numerical.permissions = DSL_ACC_PERMISSION_REASSOCIATE;
    if (!DSL_precision_contract_resolve(&numerical, 4, 1, &fixed.precision, diagnostic)) return FALSE;
    DSL_COMPUTE_REALIZATION_RECORD &compute = fixed.compute;
    compute.id = compute.region_id = 1;
    compute.version = 2;
    compute.owner_pu_st = source->owner_pu_st;
    compute.source_identity_id = source->mapped_source_identity ? source->mapped_source_identity : 1;
    compute.semantic_node_id = source->semantic_node_id;
    compute.plan_id = compute.tile_plan_id = 2;
    compute.profile_id = profile.id;
    compute.descriptor_recipe = profile.descriptor_recipe;
    compute.a_source_tier = compute.b_source_tier = DSL_MEMORY_TIER_SHARED;
    compute.fragment_mapping = profile.fragment_mapping;
    compute.operand_nodes[0] = 4; compute.operand_nodes[1] = 5;
    compute.accumulator_node = 6; compute.result_node = 7;
    compute.numerical_contract_id = numerical.id;
    compute.numerical_acceptance_id = 4;
    compute.protocol_id = compute.fallback_requirement_id = 1;
    compute.generation = 1;
    compute.required_ptx = profile.minimum_ptx;
    compute.required_toolkit = profile.minimum_toolkit;
    compute.lowering_support = compute.native_support = DSL_COMPUTE_REQUIRED;
    compute.source_line = SRCPOS_linenum(source->position);
    DSL_TILE_SITE_RECORD &site = fixed.tile_site;
    site.id = 1; site.owner_pu_st = source->owner_pu_st;
    site.semantic_node_id = source->semantic_node_id;
    site.semantic_value_id = source->values[2];
    site.semantic_root_id = site.source_evolution_node_id = 3;
    site.first_tile_plan_id = 1; site.tile_plan_count = 2; site.baseline_plan_id = 1;
    DSL_TILE_PLAN_RECORD &tile = fixed.tiles[1];
    tile.id = 2; tile.site_id = 1;
    tile.target_profile_id = DSL_TARGET_PROFILE_NVIDIA_HOPPER;
    tile.family = DSL_TILE_FAMILY_CUDA_64;
    tile.source_descriptor_ty = source->descriptors[2];
    tile.first_stage_id = 2; tile.stage_count = 1;
    tile.source_evolution_node_id = 3; tile.result_evolution_node_id = 7; tile.evolution_edge_id = 1;
    tile.problem_m = source->m; tile.problem_n = source->n; tile.problem_k = source->k;
    tile.cta_m = control.tile_m ? control.tile_m : 64;
    tile.cta_n = control.tile_n ? control.tile_n : 64;
    tile.cta_k = control.stage_k ? control.stage_k : 16;
    tile.instruction_m = profile.instruction_m; tile.instruction_n = profile.instruction_n;
    tile.instruction_k = profile.instruction_k;
    tile.instruction_family = DSL_TILE_INSTRUCTION_WGMMA;
    tile.threads_per_cta = (tile.cta_m / profile.instruction_m) *
        (tile.cta_n / profile.instruction_n) * 128 + control.producer_threads;
    tile.warps_per_cta = tile.threads_per_cta / 32;
    tile.a_shared_stride = tile.cta_k;
    tile.edge_policy = DSL_TILE_EDGE_EXACT;
    tile.registers_per_thread = profile.accumulator_registers_per_thread;
    tile.register_capacity_per_thread = 255;
    tile.shared_capacity_bytes = control.shared_limit_bytes;
    tile.maximum_buffer_stages = control.tma_slots ? control.tma_slots : 1;
    tile.shared_bytes_per_stage = UINT64(tile.cta_m + tile.cta_n) * tile.cta_k * 2;
    tile.smem_a_allocation_bytes = UINT64(tile.cta_m) * tile.cta_k * 2 * tile.maximum_buffer_stages;
    tile.smem_b_allocation_bytes = UINT64(tile.cta_n) * tile.cta_k * 2 * tile.maximum_buffer_stages;
    tile.candidate_id = tile.optimization_plan_id = 2;
    tile.rejection_reason = DSL_OPT_REJECT_INCOMPLETE_ANALYSIS;
    tile.flags = DSL_TILE_PLAN_FLAG_PROVISIONAL | DSL_TILE_PLAN_FLAG_COMPUTE_JOIN;
    // Baseline is a structural semantic-demand row. It has no ranked cost and
    // is not used to materialize an alternative during fixed-request planning.
    fixed.tiles[0] = tile;
    DSL_TILE_PLAN_RECORD &baseline = fixed.tiles[0];
    baseline.id = baseline.candidate_id = baseline.optimization_plan_id = 1;
    baseline.family = DSL_TILE_FAMILY_BASELINE;
    baseline.first_stage_id = 1;
    baseline.result_evolution_node_id = baseline.source_evolution_node_id;
    baseline.evolution_edge_id = 0;
    baseline.instruction_family = DSL_TILE_INSTRUCTION_SCALAR_FMA;
    baseline.flags = DSL_TILE_PLAN_FLAG_BASELINE;
    for (UINT32 index = 0; index < 2; ++index) {
        DSL_TILE_STAGE_RECORD &stage = fixed.tile_stages[index];
        stage.id = stage.tile_plan_id = index + 1;
        stage.phase = index ? DSL_TILE_PHASE_P7_11_INSTRUCTION : DSL_TILE_PHASE_P7_0_BASELINE;
        stage.level_kind = index ? DSL_TILE_LEVEL_INSTRUCTION : DSL_TILE_LEVEL_PROBLEM;
        stage.extent_m = tile.cta_m; stage.extent_n = tile.cta_n; stage.extent_k = tile.cta_k;
    }
    DSL_OPT_PLAN_RECORD &plan = fixed.plan;
    plan.id = 2; plan.owner_pu_st = source->owner_pu_st;
    plan.first_member = plan.member_count = 1;
    plan.flags = DSL_OPT_PLAN_FLAG_ANALYSIS_ONLY;
    plan.rejection_reason = DSL_OPT_REJECT_INCOMPLETE_ANALYSIS;
    DSL_OPT_CANDIDATE_RECORD &candidate = fixed.candidate;
    candidate.id = 2; candidate.kind = DSL_OPT_CANDIDATE_KERNEL;
    candidate.owner_pu_st = source->owner_pu_st; candidate.semantic_node_id = source->semantic_node_id;
    candidate.source_evolution_node_id = 3; candidate.result_evolution_node_id = 7;
    candidate.flags = DSL_OPT_CANDIDATE_FLAG_PROVISIONAL;
    candidate.rejection_reason = DSL_OPT_REJECT_INCOMPLETE_ANALYSIS;
    fixed.member.plan_id = fixed.member.candidate_id = 2;
    fixed.disposition.owner_pu_st = source->owner_pu_st;
    fixed.disposition.semantic_node_id = source->semantic_node_id;
    fixed.disposition.plan_id = fixed.disposition.candidate_id = 2;
    fixed.disposition.target_profile_id = DSL_TARGET_PROFILE_NVIDIA_HOPPER;
    fixed.disposition.request = request; fixed.disposition.generation = 1;
    fixed.disposition.status = DSL_OPT_FORCED_PENDING_MATERIALIZATION;
    for (UINT32 index = 0; index < 4; ++index) {
        DSL_TENSOR_EVOLUTION_NODE_RECORD &node = fixed.representations[index];
        const UINT32 source_index = index < 2 ? index : 2;
        node.id = index + 4; node.kind = DSL_TENSOR_EVOLUTION_NODE_INSTRUCTION_FRAGMENT;
        node.owner_pu_st = source->owner_pu_st;
        node.semantic_value_id = source->values[source_index];
        node.descriptor_ty = source->descriptors[source_index];
        node.semantic_root_id = source_index + 1;
        node.flags = DSL_TENSOR_EVOLUTION_NODE_PROVISIONAL;
        node.representation_descriptor_id = index + 1;
    }
    DSL_BF16_SCHEDULE_RECORD &schedule = fixed.schedule;
    schedule.register_fragment = recipe->register_fragment;
    schedule.slots = tile.maximum_buffer_stages;
    schedule.producer_threads = control.producer_threads;
    schedule.store_bits = control.output_store_bits ? control.output_store_bits : 16;
    schedule.alignment_guard = control.output_store_bits ? 4 : 0;
    schedule.shared_alignment = control.tma_slots ? 1024 : 16;
    schedule.swizzle_bytes = control.tma_slots ? 128 : 0;
    schedule.release_event = control.producer_threads ? 6 : 0;
    schedule.profile_revision = profile.revision;
    schedule.device_id = DSL_HARDWARE_DEVICE_H20_96GB;
    schedule.ptx = control.ptx; schedule.toolkit = control.toolkit;
    schedule.optimization_level = optimization_level;
    const BOOL dynamic = control.tma_slots && (control.tile_m || control.tma_slots > 2);
    const UINT64 data_bytes = tile.shared_bytes_per_stage * schedule.slots;
    schedule.dynamic_shared_bytes = dynamic ? data_bytes : 0;
    DSL_COMPUTE_RESOURCE_RECORD &resources = fixed.resources;
    resources.storage.model = 1;
    resources.storage.register_bytes_per_thread = profile.accumulator_registers_per_thread * 4;
    resources.storage.register_capacity_per_thread = 1020;
    resources.storage.threads_per_cta = tile.threads_per_cta;
    resources.storage.thread_limit = context->Resource(DSL_GPU_MAX_THREADS_PER_CTA)->lower;
    resources.storage.shared_bytes = data_bytes + (!control.tma_slots ? 0 : dynamic ? 1024 :
        control.producer_threads ? schedule.slots * 16 : 16);
    resources.storage.shared_limit_bytes = control.shared_limit_bytes;
    resources.allocation_scope = DSL_MEMORY_SCOPE_CTA;
    DSL_COMPUTE_PROTOCOL_RECORD &protocol = fixed.protocol;
    protocol.id = 1; protocol.recipe = profile.completion_recipe;
    protocol.obligations = profile.required_obligations;
    protocol.operand_ready = 1; protocol.issue = 2; protocol.completion = 3;
    protocol.result_read = 4; protocol.reuse_join = 5; protocol.outstanding_groups = 1;
    fixed.fallback.id = 1; fixed.fallback.family = DSL_COMPUTE_SIMT;
    fixed.fallback.numerical_contract_id = numerical.id;
    fixed.fallback.source_format = fixed.fallback.output_format = DSL_ACC_FORMAT_BF16;
    fixed.fallback.support = DSL_COMPUTE_REQUIRED; fixed.fallback.generation = 1;
    DSL_FETCH_SITE_RECORD &fetch_site = fixed.fetch_site;
    fetch_site.id = 1; fetch_site.owner_pu_st = source->owner_pu_st;
    fetch_site.semantic_node_id = source->semantic_node_id;
    fetch_site.semantic_value_id = source->values[2];
    fetch_site.tile_site_id = 1; fetch_site.selected_tile_plan_id = 2;
    fetch_site.first_pipeline_plan_id = 1; fetch_site.pipeline_plan_count = 2;
    fetch_site.baseline_plan_id = 1;
    DSL_FETCH_PLAN_RECORD &movement = fixed.movements[1];
    movement.id = movement.tile_plan_id = movement.candidate_id = movement.optimization_plan_id = 2;
    movement.site_id = 1; movement.target_profile_id = tile.target_profile_id;
    movement.engine = control.tma_slots ? DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC : DSL_MEMORY_MOVEMENT_VECTOR;
    movement.first_fetch_id = 3; movement.fetch_count = 2;
    movement.first_stage_id = 2; movement.stage_count = schedule.slots;
    movement.prefetch_distance = control.tma_slots ? schedule.slots - 1 : 0;
    movement.issue_point = control.tma_slots ? DSL_FETCH_ISSUE_PROLOGUE : DSL_FETCH_ISSUE_CONSUMER;
    movement.arrival_barrier = control.tma_slots ? DSL_FETCH_BARRIER_ARRIVAL : DSL_FETCH_BARRIER_CTA;
    movement.wait_point = control.tma_slots ? DSL_FETCH_WAIT_PIPELINE_STAGE : DSL_FETCH_WAIT_BEFORE_CONSUMER;
    movement.edge_policy = DSL_TILE_EDGE_EXACT;
    movement.buffering_bytes = resources.storage.shared_bytes;
    movement.buffering_capacity_bytes = resources.storage.shared_limit_bytes;
    movement.barrier_count = control.tma_slots ? schedule.slots * (control.producer_threads ? 2 : 1) : 1;
    movement.rejection_reason = DSL_OPT_REJECT_INCOMPLETE_ANALYSIS;
    movement.flags = DSL_FETCH_PLAN_FLAG_PROVISIONAL | DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN |
        (control.tma_slots ? DSL_FETCH_PLAN_FLAG_ASYNC : 0);
    movement.resources = resources.storage;
    movement.raw_movement_cost = movement.hidden_movement_cost = movement.unhidden_movement_cost = DSL_TILE_UNKNOWN_U64;
    fixed.movements[0] = movement;
    DSL_FETCH_PLAN_RECORD &demand = fixed.movements[0];
    demand.id = demand.candidate_id = demand.optimization_plan_id = 1;
    demand.engine = DSL_MEMORY_MOVEMENT_DEMAND;
    demand.first_fetch_id = demand.first_stage_id = 1; demand.stage_count = 1;
    demand.prefetch_distance = 0;
    demand.issue_point = DSL_FETCH_ISSUE_CONSUMER;
    demand.arrival_barrier = DSL_FETCH_BARRIER_CTA;
    demand.wait_point = DSL_FETCH_WAIT_BEFORE_CONSUMER;
    demand.flags = DSL_FETCH_PLAN_FLAG_BASELINE;
    demand.raw_movement_cost = demand.hidden_movement_cost = demand.unhidden_movement_cost = 0;
    // Zero baseline accounting is not a measured estimate or selectable cost.
    // Only the marked compute candidate carries UNKNOWN movement quantities.
    for (UINT32 index = 0; index < 4; ++index) {
        DSL_FETCH_RECORD &operand = fixed.operands[index];
        const BOOL baseline_operand = index < 2;
        const UINT32 ordinal = index % 2;
        operand.id = index + 1; operand.pipeline_plan_id = baseline_operand ? 1 : 2;
        operand.operand_ordinal = ordinal;
        operand.value_id = source->values[ordinal]; operand.descriptor_ty = source->descriptors[ordinal];
        operand.source_tier_kind = DSL_MEMORY_TIER_HBM; operand.destination_tier_kind = DSL_MEMORY_TIER_SHARED;
        operand.engine = baseline_operand ? DSL_MEMORY_MOVEMENT_DEMAND : movement.engine;
        operand.transaction_bytes = operand.minimum_alignment = control.tma_slots ? 16 : 2;
        operand.bytes_per_stage = UINT64(ordinal ? tile.cta_n : tile.cta_m) * tile.cta_k * 2;
        operand.source_evolution_node_id = ordinal + 1;
        operand.result_evolution_node_id = baseline_operand ? ordinal + 1 : ordinal + 4;
        operand.evolution_edge_id = baseline_operand ? 0 : ordinal + 2;
        operand.rejection_reason = DSL_OPT_REJECT_INCOMPLETE_ANALYSIS;
        operand.flags = baseline_operand ? 0 : DSL_FETCH_RECORD_FLAG_STAGED | DSL_FETCH_RECORD_FLAG_REQUIRES_BARRIER |
            (control.tma_slots ? DSL_FETCH_RECORD_FLAG_ASYNC : 0);
        if (!baseline_operand)
            operand.raw_movement_cost = operand.hidden_movement_cost = operand.unhidden_movement_cost = DSL_TILE_UNKNOWN_U64;
    }
    for (UINT32 index = 0; index <= schedule.slots; ++index) {
        DSL_PIPELINE_STAGE_RECORD &stage = fixed.stages[index];
        const DSL_FETCH_PLAN_RECORD &parent = index ? movement : demand;
        stage.id = index + 1; stage.pipeline_plan_id = parent.id;
        stage.ordinal = stage.buffer_slot = index ? index - 1 : 0;
        stage.prefetch_distance = parent.prefetch_distance; stage.issue_point = parent.issue_point;
        stage.arrival_barrier = parent.arrival_barrier; stage.wait_point = parent.wait_point;
    }
    if (!DSL_bf16_plan_verify(fixed, diagnostic)) return FALSE;
    *result = fixed;
    return TRUE;
}

/* Check live driver identities before interpreting a selected request. Legacy
 * zero-valued control defaults are reconstructed from the shared geometry;
 * this decoding neither reruns profitability nor allocates device symbols. */
BOOL DSL_bf16_plan_decode(const DSL_BF16_FIXED_PLAN *fixed,
    const VHO_DSL_BF16_GEMM_SOURCE *source, const DSL_GPU_DEVICE_CONTEXT *context,
    UINT32 request, UINT32 pack_stores, UINT32 optimization_level,
    DSL_BF16_FIXED_RECIPE *recipe, FILE *diagnostic)
{
    if (!fixed || !recipe || !DSL_bf16_source_equal(&fixed->source, source) ||
        request != fixed->request || pack_stores != fixed->pack_stores ||
        optimization_level != fixed->optimization_level ||
        !DSL_gpu_plan_stamp_current(fixed->stamp, context) ||
        !DSL_bf16_plan_verify(*fixed, diagnostic))
        return DSL_bf16_plan_error(diagnostic, "stale or malformed handoff");
    DSL_BF16_FIXED_RECIPE decoded = {};
    decoded.wgmma = fixed->wgmma; decoded.execution = fixed->execution;
    if (fixed->wgmma) {
        const DSL_TILE_PLAN_RECORD &tile = fixed->tiles[1];
        const DSL_BF16_SCHEDULE_RECORD &schedule = fixed->schedule;
        VHO_DSL_WGMMA_CONTROL &control = decoded.control;
        control.enable = 1; control.profile_id = fixed->compute.profile_id;
        control.arch_id = DSL_HARDWARE_ARCH_SM_90A;
        control.ptx = schedule.ptx; control.toolkit = schedule.toolkit;
        control.acceptance_flags = fixed->acceptance_flags;
        control.shared_limit_bytes = fixed->resources.storage.shared_limit_bytes;
        control.stage_k = tile.cta_k == 16 ? 0 : tile.cta_k;
        control.tma_slots = fixed->movements[1].engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC ? schedule.slots : 0;
        if (tile.cta_m != 64 || tile.cta_n != 64) {
            control.tile_m = tile.cta_m; control.tile_n = tile.cta_n;
        }
        control.output_store_bits = schedule.store_bits == 16 ? 0 : schedule.store_bits;
        control.producer_threads = schedule.producer_threads;
        control.atom_n = tile.instruction_n == 64 ? 0 : tile.instruction_n;
        decoded.register_fragment = schedule.register_fragment;
    }
    *recipe = decoded;
    return TRUE;
}

namespace {
/* Queried capacities and exact tool/profile facts for one source-local catalog.
 * This host-only view carries no PU pointers or mutable compiler records. */
struct DSL_BF16_CATALOG_FACTS {
    UINT32 mask, toolkit, ptx, profile, wide_profile;
    UINT32 shared_default, shared_optin, visible_sms;
    UINT64 registers, shared_sm;
};

/* Require a queried conservative capacity before using it as admission evidence.
 * Unknown or inferred facts never become zero-cost or zero-resource defaults. */
static BOOL DSL_bf16_queried(const DSL_GPU_DEVICE_CONTEXT *context,
    DSL_GPU_RESOURCE_FIELD field, UINT64 minimum)
{
    const DSL_GPU_RESOURCE_FACT *fact = context->Resource(field);
    return fact->known && fact->provenance == DSL_GPU_FACT_QUERIED && fact->lower >= minimum;
}

/* Construct independent complete-schedule availability from the source shape,
 * immutable instruction profiles and queried resources. Compatibility preserves
 * predecessor checkpoint obligations: K64 and two-slot baseline capacity remain
 * required even when a final variant uses opt-in shared memory. No journal or
 * previously selected recipe is consulted, and no compiler table is allocated. */
static DSL_BF16_CATALOG_FACTS DSL_bf16_catalog_facts(const VHO_DSL_BF16_GEMM_SOURCE &source,
    const DSL_GPU_DEVICE_CONTEXT *context, UINT32 level)
{
    DSL_BF16_CATALOG_FACTS facts = {};
    facts.mask = 1u << DSL_BF16_CANDIDATE_SIMT;
    if (level < 3 || !context || !context->Imported() || context->Device() != "h20_96gb" ||
        context->Architecture() != "sm_90a") return facts;
    DSL_COMPUTE_PROFILE_RECORD profile;
    if (!DSL_compute_profile_find("sm_90a", "wgmma_m64n64k16_bf16_ss", &profile) ||
        !source.m || !source.n || !source.k || source.m % profile.instruction_m ||
        source.n % profile.instruction_n || source.k % profile.instruction_k) return facts;
    unsigned major, minor, patch, ptx_major, ptx_minor; char suffix;
    if (sscanf(context->Toolchain().c_str(), "cuda-%u.%u.%u-ptx%u.%u%c",
            &major, &minor, &patch, &ptx_major, &ptx_minor, &suffix) != 5 ||
        major > 99 || minor > 9 || patch > 99 || ptx_major > 99 || ptx_minor > 9) return facts;
    const UINT32 toolkit = major * 1000 + minor * 100 + patch, ptx = ptx_major * 100 + ptx_minor;
    if (toolkit < profile.minimum_toolkit || ptx < profile.minimum_ptx ||
        !DSL_bf16_queried(context, DSL_GPU_VISIBLE_SMS, 1) ||
        !DSL_bf16_queried(context, DSL_GPU_WARP_LANES, 32) ||
        context->Resource(DSL_GPU_WARP_LANES)->value != 32 ||
        !DSL_bf16_queried(context, DSL_GPU_MAX_THREADS_PER_CTA, profile.threads_per_cta) ||
        !DSL_bf16_queried(context, DSL_GPU_REGISTERS_PER_SM,
            UINT64(profile.threads_per_cta) * profile.accumulator_registers_per_thread) ||
        !DSL_bf16_queried(context, DSL_GPU_SHARED_BYTES_PER_CTA_DEFAULT,
            UINT64(profile.instruction_m + profile.instruction_n) * profile.instruction_k * 2) ||
        context->Resource(DSL_GPU_SHARED_BYTES_PER_CTA_DEFAULT)->lower > UINT_MAX) return facts;
    facts.ptx = ptx; facts.toolkit = toolkit; facts.profile = profile.id;
    facts.shared_default = context->Resource(DSL_GPU_SHARED_BYTES_PER_CTA_DEFAULT)->lower;
    facts.registers = context->Resource(DSL_GPU_REGISTERS_PER_SM)->lower;
    facts.visible_sms = context->Resource(DSL_GPU_VISIBLE_SMS)->lower;
    facts.shared_sm = context->Resource(DSL_GPU_SHARED_BYTES_PER_SM)->lower;
    facts.mask |= 1u << DSL_BF16_CANDIDATE_ARRAY;
    // The existing register materializers admit this bounded full-tile source.
    // Widening this domain requires a separate numerical/native parity gate.
    if (source.m != 1024 || source.n != 1024 || source.k != 1024) return facts;
    facts.mask |= 1u << DSL_BF16_CANDIDATE_REGISTERS;
    const UINT64 panel_bytes = UINT64(profile.instruction_m + profile.instruction_n) *
        (4 * profile.instruction_k) * 2;
    if (!DSL_bf16_queried(context, DSL_GPU_SHARED_BYTES_PER_SM, panel_bytes) ||
        panel_bytes > facts.shared_default) return facts;
    facts.mask |= 1u << DSL_BF16_CANDIDATE_PANEL;
    const UINT64 tma_bytes = 2 * panel_bytes + 16;
    if (ptx < 806 || toolkit < 12080 || tma_bytes > facts.shared_default ||
        !DSL_bf16_queried(context, DSL_GPU_SHARED_BYTES_PER_SM, tma_bytes)) return facts;
    facts.mask |= (1u << DSL_BF16_CANDIDATE_TMA) | (1u << DSL_BF16_CANDIDATE_PACKED);
    const BOOL optin = DSL_bf16_queried(context, DSL_GPU_SHARED_BYTES_PER_CTA_OPTIN, 0) &&
        context->Resource(DSL_GPU_SHARED_BYTES_PER_CTA_OPTIN)->lower <= UINT_MAX;
    if (optin) facts.shared_optin = context->Resource(DSL_GPU_SHARED_BYTES_PER_CTA_OPTIN)->lower;
    for (UINT32 slots = 2; slots <= 4; ++slots) {
        const UINT64 bytes = slots * panel_bytes + (slots == 2 ? slots * 16 : 1024);
        const UINT64 limit = slots == 2 ? facts.shared_default : facts.shared_optin;
        if (DSL_bf16_queried(context, DSL_GPU_MAX_THREADS_PER_CTA, 160) &&
            bytes <= limit && bytes <= facts.shared_sm) {
            facts.mask |= 1u << (DSL_BF16_CANDIDATE_PRODUCER_2 + slots - 2);
            facts.mask |= 1u << (DSL_BF16_CANDIDATE_PRODUCER_2_PACKED + slots - 2);
        }
    }
    const UINT32 tile_m[] = {128, 128}, tile_n[] = {64, 128};
    for (UINT32 i = 0; i < 2; ++i) {
        const UINT32 threads = (tile_m[i] / profile.instruction_m) *
            (tile_n[i] / profile.instruction_n) * profile.threads_per_cta;
        const UINT64 bytes = UINT64(tile_m[i] + tile_n[i]) * 64 * 2 * 2 + 1024;
        if (optin && DSL_bf16_queried(context, DSL_GPU_MAX_THREADS_PER_CTA, threads) &&
            UINT64(threads) * profile.accumulator_registers_per_thread <= facts.registers &&
            bytes <= facts.shared_optin && bytes <= facts.shared_sm)
            facts.mask |= 1u << (DSL_BF16_CANDIDATE_TILE_128_64 + i);
    }
    DSL_COMPUTE_PROFILE_RECORD wide;
    if (optin && DSL_compute_profile_find("sm_90a", "wgmma_m64n128k16_bf16_ss", &wide)) {
        facts.wide_profile = wide.id;
        const UINT64 bytes = UINT64(wide.instruction_m + wide.instruction_n) * 64 * 2 * 2 + 1024;
        if (ptx >= wide.minimum_ptx && toolkit >= wide.minimum_toolkit &&
            source.m % wide.instruction_m == 0 && source.n % wide.instruction_n == 0 &&
            UINT64(wide.threads_per_cta) * wide.accumulator_registers_per_thread <= facts.registers &&
            bytes <= facts.shared_optin && bytes <= facts.shared_sm)
            facts.mask |= 1u << DSL_BF16_CANDIDATE_WIDE_ATOM;
    }
    return facts;
}

/* Decode one catalog identity's independent geometry into target controls.
 * Availability has already been checked against all source/target obligations;
 * this is a projection, not profitability or a source-to-device transformation. */
static DSL_BF16_FIXED_RECIPE DSL_bf16_catalog_recipe(const DSL_BF16_CATALOG_FACTS &facts,
    UINT32 ordinal, UINT32 level)
{
    DSL_BF16_FIXED_RECIPE recipe = {};
    recipe.execution = level >= 3 ? VHO_DSL_TYPED_SIMT_GRID : VHO_DSL_TYPED_SIMT_SERIAL;
    if (!ordinal) return recipe;
    recipe.wgmma = 1; recipe.register_fragment = ordinal != DSL_BF16_CANDIDATE_ARRAY;
    VHO_DSL_WGMMA_CONTROL &c = recipe.control;
    c.enable = 1; c.profile_id = facts.profile; c.arch_id = DSL_HARDWARE_ARCH_SM_90A;
    c.ptx = facts.ptx; c.toolkit = facts.toolkit; c.acceptance_flags = VHO_DSL_WGMMA_ACCEPT_ISA;
    c.shared_limit_bytes = facts.shared_default;
    if (ordinal >= DSL_BF16_CANDIDATE_PANEL) c.stage_k = 64;
    if (ordinal >= DSL_BF16_CANDIDATE_TMA) c.tma_slots = 2;
    if (ordinal == DSL_BF16_CANDIDATE_PACKED || ordinal >= DSL_BF16_CANDIDATE_PRODUCER_2_PACKED)
        c.output_store_bits = 32;
    if ((ordinal >= DSL_BF16_CANDIDATE_PRODUCER_2 && ordinal <= DSL_BF16_CANDIDATE_PRODUCER_4) ||
        ordinal >= DSL_BF16_CANDIDATE_PRODUCER_2_PACKED) {
        c.producer_threads = 32;
        c.tma_slots = ordinal >= DSL_BF16_CANDIDATE_PRODUCER_2_PACKED ?
            ordinal - DSL_BF16_CANDIDATE_PRODUCER_2_PACKED + 2 : ordinal - DSL_BF16_CANDIDATE_PRODUCER_2 + 2;
        if (c.tma_slots > 2) c.shared_limit_bytes = facts.shared_optin;
    }
    if (ordinal == DSL_BF16_CANDIDATE_WIDE_ATOM) {
        c.profile_id = facts.wide_profile; c.atom_n = 128; c.tile_m = 64; c.tile_n = 128;
        c.shared_limit_bytes = facts.shared_optin;
    } else if (ordinal == DSL_BF16_CANDIDATE_TILE_128_64 || ordinal == DSL_BF16_CANDIDATE_TILE_128_128) {
        c.tile_m = 128; c.tile_n = ordinal == DSL_BF16_CANDIDATE_TILE_128_64 ? 64 : 128;
        c.shared_limit_bytes = facts.shared_optin;
    }
    return recipe;
}

/* Filter complete admitted tuples by the established explicit-request order.
 * This compatibility ordering is never an estimated performance rank. Packed
 * stores apply only to a final compatible scalar/two-slot/producer epilogue. */
static UINT32 DSL_bf16_catalog_choice(UINT32 mask, UINT32 request, UINT32 packed)
{
    if (!request) return DSL_BF16_CANDIDATE_SIMT;
    static const UINT32 requested[] = {0, DSL_BF16_CANDIDATE_ARRAY,
        DSL_BF16_CANDIDATE_REGISTERS, DSL_BF16_CANDIDATE_PANEL, DSL_BF16_CANDIDATE_TMA,
        DSL_BF16_CANDIDATE_PACKED, DSL_BF16_CANDIDATE_PRODUCER_2,
        DSL_BF16_CANDIDATE_PRODUCER_3, DSL_BF16_CANDIDATE_PRODUCER_4,
        DSL_BF16_CANDIDATE_WIDE_ATOM, DSL_BF16_CANDIDATE_TILE_128_64, DSL_BF16_CANDIDATE_TILE_128_128};
    UINT32 choice = requested[request];
    if (!(mask & (1u << choice))) {
        const UINT32 predecessor = request >= 4 ? DSL_BF16_CANDIDATE_TMA : choice;
        choice = DSL_BF16_CANDIDATE_SIMT;
        for (UINT32 i = predecessor; i; --i)
            if (mask & (1u << i)) { choice = i; break; }
    }
    if ((packed || request == 5) && choice >= DSL_BF16_CANDIDATE_TMA &&
        choice <= DSL_BF16_CANDIDATE_PRODUCER_4) {
        const UINT32 paired = choice == DSL_BF16_CANDIDATE_TMA ? DSL_BF16_CANDIDATE_PACKED :
            choice >= DSL_BF16_CANDIDATE_PRODUCER_2 ?
            DSL_BF16_CANDIDATE_PRODUCER_2_PACKED + choice - DSL_BF16_CANDIDATE_PRODUCER_2 : choice;
        if (mask & (1u << paired)) choice = paired;
    }
    return choice;
}
} // namespace

/* Build one complete source/target-derived candidate without any legacy
 * decision-journal input. The canonical explicit request identifies its numeric
 * acceptance; callers can enumerate all implemented ordinals without native IR. */
BOOL DSL_bf16_candidate_get(const VHO_DSL_BF16_GEMM_SOURCE *source,
    const DSL_GPU_DEVICE_CONTEXT *context, UINT32 ordinal, UINT32 level,
    DSL_BF16_FIXED_PLAN *result, FILE *diagnostic)
{
    if (!source || !result || ordinal >= DSL_BF16_CANDIDATE_COUNT || level > 3) return FALSE;
    const DSL_BF16_CATALOG_FACTS facts = DSL_bf16_catalog_facts(*source, context, ordinal ? level : 0);
    if (!(facts.mask & (1u << ordinal))) return FALSE;
    const UINT32 request = ordinal >= DSL_BF16_CANDIDATE_PRODUCER_2_PACKED ?
        ordinal - DSL_BF16_CANDIDATE_PRODUCER_2_PACKED + 6 : ordinal;
    const UINT32 packed = ordinal >= DSL_BF16_CANDIDATE_PRODUCER_2_PACKED;
    const DSL_BF16_FIXED_RECIPE recipe = DSL_bf16_catalog_recipe(facts, ordinal, level);
    DSL_BF16_FIXED_PLAN plan;
    if (!DSL_bf16_plan_build(source, &recipe, context, request, packed, level, &plan, diagnostic)) return FALSE;
    plan.catalog_mask = facts.mask; plan.catalog_choice = ordinal;
    *result = plan;
    return TRUE;
}

/* Bind a user request to an admitted complete tuple. Defaults and lower levels
 * remain straight source-semantic lowering, and unavailable trials retain their
 * compatible predecessor without invoking another phase or legacy selector. */
BOOL DSL_bf16_candidate_select(const VHO_DSL_BF16_GEMM_SOURCE *source,
    const DSL_GPU_DEVICE_CONTEXT *context, UINT32 request, UINT32 pack_stores,
    UINT32 level, DSL_BF16_FIXED_PLAN *result, FILE *diagnostic)
{
    if (!source || !result || request > 11 || pack_stores > 1 || level > 3) return FALSE;
    const DSL_BF16_CATALOG_FACTS facts = DSL_bf16_catalog_facts(*source, context, request ? level : 0);
    const UINT32 ordinal = DSL_bf16_catalog_choice(facts.mask, request, pack_stores);
    const DSL_BF16_FIXED_RECIPE recipe = DSL_bf16_catalog_recipe(facts, ordinal, level);
    DSL_BF16_FIXED_PLAN plan;
    if (!DSL_bf16_plan_build(source, &recipe, context, request, pack_stores, level, &plan, diagnostic)) return FALSE;
    plan.catalog_mask = facts.mask; plan.catalog_choice = ordinal;
    *result = plan;
    return TRUE;
}

/* Validate current admission facts and the selected shared tuple directly.
 * The materializer never rebuilds a plan or replays an old decision journal;
 * request ordering is checked against the copied mask, not estimated costs. */
BOOL DSL_bf16_candidate_selected_verify(const DSL_BF16_FIXED_PLAN *plan,
    const VHO_DSL_BF16_GEMM_SOURCE *source, const DSL_GPU_DEVICE_CONTEXT *context,
    UINT32 request, UINT32 pack_stores, UINT32 level,
    DSL_BF16_FIXED_RECIPE *recipe, FILE *diagnostic)
{
    DSL_BF16_FIXED_RECIPE decoded;
    if (!plan || !source || !recipe || !DSL_bf16_plan_decode(plan, source, context,
        request, pack_stores, level, &decoded, diagnostic)) return FALSE;
    const DSL_BF16_CATALOG_FACTS facts = DSL_bf16_catalog_facts(*source, context, request ? level : 0);
    if (plan->catalog_mask != facts.mask || plan->catalog_choice >= DSL_BF16_CANDIDATE_COUNT ||
        !(facts.mask & (1u << plan->catalog_choice)) ||
        DSL_bf16_catalog_choice(plan->catalog_mask, request, pack_stores) != plan->catalog_choice)
        return DSL_bf16_plan_error(diagnostic, "selected catalog admission changed");
    const DSL_BF16_FIXED_RECIPE expected = DSL_bf16_catalog_recipe(facts, plan->catalog_choice, level);
    if (memcmp(&decoded, &expected, sizeof(decoded)))
        return DSL_bf16_plan_error(diagnostic, "selected shared tuple changed");
    *recipe = decoded;
    return TRUE;
}

/* Render the established diagnostic vocabulary after selection. Intermediate
 * feature availability describes source/target facts; only the already selected
 * shared plan controls execution. Printing can neither select nor mutate it. */
void DSL_bf16_candidate_print(const DSL_BF16_FIXED_PLAN *plan,
    const DSL_GPU_DEVICE_CONTEXT *context, FILE *diagnostic)
{
    if (!plan || !diagnostic) return;
    const VHO_DSL_BF16_GEMM_SOURCE &s = plan->source;
    const UINT32 request = plan->request;
    const DSL_BF16_CATALOG_FACTS f = DSL_bf16_catalog_facts(s, context,
        request ? plan->optimization_level : 0);
    const BOOL candidate = plan->wgmma && s.m == 1024 && s.n == 1024 && s.k == 1024;
    const UINT64 registers = candidate ? 128 * 32 : 0;
    const UINT64 removed = registers ? 2 * 4 * registers * (s.k / 16) : 0;
    const UINT64 registers_sm = candidate ? f.registers : 0;
    const BOOL requested = request >= 2;
    const BOOL feasible = removed && registers <= registers_sm;
    const BOOL reg = requested && candidate && feasible;
    const char *reason = !candidate ? "ineligible_recipe" : !requested ? "baseline_requested" :
        !feasible ? "missing_resource_or_traffic_evidence" : "explicit_trial";
    fprintf(diagnostic, "AI_WGMMA_DECISION 1 CANDIDATE M=%u N=%u K=%u eligible=%u profile=%u\n",
        s.m, s.n, s.k, unsigned(candidate), f.profile);
    fprintf(diagnostic, "AI_WGMMA_DECISION 1 PROFITABILITY removed_fragment_bytes_per_cta=%llu "
        "accumulator_register_floor_per_cta=%llu queried_registers_per_sm=%llu timing=unknown\n",
        (unsigned long long)removed, (unsigned long long)registers, (unsigned long long)registers_sm);
    fprintf(diagnostic, "AI_WGMMA_DECISION 1 DECISION selection=%s reason=%s\n",
        reg ? "register_fragment" : plan->wgmma ? "array_fragment" :
        plan->execution == VHO_DSL_TYPED_SIMT_GRID ? "typed_simt" : "serial", reason);
    const BOOL spatial = request >= 3;
    const BOOL prefetch = request >= 4;
    const UINT32 stage_k = spatial && reg && (f.mask & (1u << DSL_BF16_CANDIDATE_PANEL)) ? 64 : 0;
    const UINT32 tma_slots = prefetch && stage_k && (f.mask & (1u << DSL_BF16_CANDIDATE_TMA)) ? 2 : 0;
    if (spatial) {
        fprintf(diagnostic, "AI_WGMMA_LOCALITY 1 CANDIDATE M=%u N=%u K=%u eligible=%u profile=%u\n",
            s.m, s.n, s.k, unsigned(reg), f.profile);
        if (reg)
            fprintf(diagnostic, "AI_WGMMA_LOCALITY 1 PROFITABILITY baseline_k=16 trial_k=64 "
                "baseline_stages=%u trial_stages=%u baseline_shared_bytes=4096 trial_shared_bytes=16384 "
                "operand_payload_per_cta=%llu shared_limit_per_cta=%u fits=%u timing=unknown\n",
                s.k / 16, s.k / 64, (unsigned long long)256 * s.k, f.shared_default, unsigned(stage_k != 0));
        else fprintf(diagnostic, "AI_WGMMA_LOCALITY 1 PROFITABILITY status=ineligible timing=unknown\n");
        fprintf(diagnostic, "AI_WGMMA_LOCALITY 1 DECISION selection=%s reason=%s\n",
            stage_k ? "spatial_locality" : "baseline", stage_k ? "explicit_trial" :
            reg ? "missing_resource_evidence" : "ineligible_recipe");
    }
    if (prefetch) {
        const BOOL eligible = stage_k && f.ptx >= 806 && f.toolkit >= 12080;
        fprintf(diagnostic, "AI_WGMMA_PREFETCH 1 CANDIDATE stage_k=%u eligible=%u lead=1\n", stage_k, unsigned(eligible));
        if (eligible)
            fprintf(diagnostic, "AI_WGMMA_PREFETCH 1 PROFITABILITY stages=%u first_load_exposed=1 "
                "overlap_opportunities=%u live_bytes=32784 shared_limit_per_cta=%u fits=%u timing=unknown\n",
                s.k / 64, s.k / 64 - 1, f.shared_default, unsigned(tma_slots != 0));
        else fprintf(diagnostic, "AI_WGMMA_PREFETCH 1 PROFITABILITY status=ineligible timing=unknown\n");
        fprintf(diagnostic, "AI_WGMMA_PREFETCH 1 DECISION selection=%s reason=%s\n",
            tma_slots ? "tma_prefetch" : "baseline", tma_slots ? "explicit_trial" :
            eligible ? "missing_resource_evidence" : "ineligible_recipe");
    }
    const UINT32 selected = plan->catalog_choice;
    if (request == 10 || request == 11) {
        if (tma_slots) {
            const UINT32 m[] = {64,128,128}, n[] = {64,64,128};
            for (UINT32 i = 0; i < 3; ++i) {
                const UINT32 threads = (m[i] / 64) * (n[i] / 64) * 128;
                const UINT32 bytes = (m[i] + n[i]) * stage_k * 2 * tma_slots + (m[i] == 64 ? 16 : 1024);
                const BOOL eligible = context && DSL_bf16_queried(context, DSL_GPU_MAX_THREADS_PER_CTA, threads) &&
                    UINT64(threads) * 32 <= registers_sm &&
                    DSL_bf16_queried(context, DSL_GPU_SHARED_BYTES_PER_CTA_OPTIN, bytes) &&
                    context->Resource(DSL_GPU_SHARED_BYTES_PER_CTA_OPTIN)->lower <= UINT_MAX &&
                    DSL_bf16_queried(context, DSL_GPU_SHARED_BYTES_PER_SM, bytes);
                fprintf(diagnostic, "AI_WGMMA_OUTPUT_TILE 1 CANDIDATE tile_m=%u tile_n=%u threads=%u eligible=%u\n",
                    m[i], n[i], threads, unsigned(eligible));
            }
            for (UINT32 i = 0; i < 3; ++i) {
                const UINT32 ctas = (s.m / m[i]) * (s.n / n[i]);
                const UINT32 bytes = (m[i] + n[i]) * stage_k * 2 * tma_slots + (m[i] == 64 ? 16 : 1024);
                fprintf(diagnostic, "AI_WGMMA_OUTPUT_TILE 1 PROFITABILITY tile_m=%u tile_n=%u ctas=%u "
                    "visible_sms=%u shared_bytes_per_cta=%u logical_read_bytes=%llu logical_write_bytes=%llu timing=unknown\n",
                    m[i], n[i], ctas, f.visible_sms, bytes, (unsigned long long)ctas * (m[i] + n[i]) * s.k * 2,
                    (unsigned long long)s.m * s.n * 2);
            }
        }
        const BOOL wide = selected == DSL_BF16_CANDIDATE_TILE_128_64 || selected == DSL_BF16_CANDIDATE_TILE_128_128;
        fprintf(diagnostic, "AI_WGMMA_OUTPUT_TILE 1 DECISION tile_m=%u tile_n=%u selection=%s\n",
            wide ? plan->tiles[1].cta_m : 64, wide ? plan->tiles[1].cta_n : 64,
            wide ? "explicit_trial" : "previous_recipe");
    }
    if (request >= 6 && request <= 8) {
        const UINT32 slots = request - 4, bytes = slots * 16384 + (slots == 2 ? slots * 16 : 1024);
        const BOOL eligible = (f.mask & (1u << (DSL_BF16_CANDIDATE_PRODUCER_2 + slots - 2))) != 0;
        fprintf(diagnostic, "AI_WGMMA_PRODUCER 1 CANDIDATE slots=%u threads=160 eligible=%u\n", slots, unsigned(eligible));
        fprintf(diagnostic, "AI_WGMMA_PRODUCER 1 PROFITABILITY reserved_shared_bytes=%u "
            "per_panel_cta_joins_removed=%u release_votes_per_panel=4 timing=unknown\n", bytes, eligible ? s.k / 64 : 0);
        fprintf(diagnostic, "AI_WGMMA_PRODUCER 1 DECISION selection=%s\n", eligible ? "dedicated_tma_warp" : "previous_recipe");
    }
    if (request == 9) {
        DSL_COMPUTE_PROFILE_RECORD wide = {};
        const BOOL supported = DSL_compute_profile_find("sm_90a", "wgmma_m64n128k16_bf16_ss", &wide);
        const UINT32 bytes = (wide.instruction_m + wide.instruction_n) * stage_k * 2 * tma_slots;
        const UINT32 floor = wide.threads_per_cta * wide.accumulator_registers_per_thread;
        const BOOL eligible = selected == DSL_BF16_CANDIDATE_WIDE_ATOM;
        const UINT32 ctas = supported ? (s.m / wide.instruction_m) * (s.n / wide.instruction_n) : 0;
        fprintf(diagnostic, "AI_WGMMA_WIDE_ATOM 1 CANDIDATE profile=%u atom=m64n128k16 eligible=%u\n", wide.id, unsigned(eligible));
        fprintf(diagnostic, "AI_WGMMA_WIDE_ATOM 1 PROFITABILITY ctas=%u accumulator_register_floor_per_cta=%u "
            "shared_bytes_per_cta=%u logical_read_bytes=%llu timing=unknown\n", ctas, floor, bytes ? bytes + 1024 : 0,
            (unsigned long long)ctas * (wide.instruction_m + wide.instruction_n) * 2 * s.k);
        fprintf(diagnostic, "AI_WGMMA_WIDE_ATOM 1 DECISION selection=%s\n", eligible ? "native_wide_atom" : "previous_recipe");
    }
    if (request == 5 || plan->pack_stores) {
        const BOOL paired = selected == DSL_BF16_CANDIDATE_PACKED || selected >= DSL_BF16_CANDIDATE_PRODUCER_2_PACKED;
        fprintf(diagnostic, "AI_WGMMA_STORE 1 CANDIDATE eligible=%u element_bits=16 store_bits=32 values_per_store=2 output_alignment_guard=4\n", unsigned(paired));
        fprintf(diagnostic, "AI_WGMMA_STORE 1 PROFITABILITY scalar_stores_per_thread=%u packed_stores_per_thread=%u timing=unknown\n", paired ? 32 : 0, paired ? 16 : 0);
        fprintf(diagnostic, "AI_WGMMA_STORE 1 DECISION selection=%s\n", paired ? "guarded_bf16_pair" : "scalar");
    }
}
