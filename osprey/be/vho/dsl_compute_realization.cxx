/* VHO-owned structural compute-realization joins in caller-owned PU scope.
 * Immutable profiles/lookup live in common/targ_info/access; this file retains
 * only the phase-facing validation and diagnostic stream.
 * HBT1 resolves source policy and verifies detached BF16 catalog joins; it
 * performs no WN creation, mapped-image changes, costing, selection or CUDA
 * emission. Designs: doc/AI-COMPILER-MMA-COMPUTE-REALIZATION-DESIGN-v0.1.md and
 * doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include "dsl_compute_realization.h"
#include <string.h>
#include <limits.h>

/* A diagnostic is optional; no plan or image is ever published on failure. */
static BOOL DSL_compute_error(FILE *diagnostic, const char *reason)
{
    if (diagnostic != NULL)
        fprintf(diagnostic, "compute realization: %s\n", reason);
    return FALSE;
}

/* Validate only structural references and the reviewed bounded inventory.
 * Alias, exact descriptor/fragment bit mapping, progress and numerical proofs
 * remain the VHO materializer's responsibility. HBT2 marks WGMMA runtime
 * projections explicitly; older unbound inventory keeps UNKNOWN. Read caller-owned records
 * without mutation and return FALSE with optional diagnostics on rejection. */
static BOOL DSL_compute_realization_verify_impl(const DSL_COMPUTE_REALIZATION_RECORD *record,
    const DSL_COMPUTE_REALIZATION_LINKS *links, BOOL bf16, FILE *diagnostic)
{
    if (record == NULL || links == NULL || links->site == NULL || links->tile == NULL ||
        links->plan == NULL || links->representations == NULL || links->representation_count != 4 ||
        links->numerical == NULL || links->protocol == NULL || links->resources == NULL || links->fallback == NULL)
        return DSL_compute_error(diagnostic, "missing links");
    DSL_COMPUTE_PROFILE_RECORD profile;
    if (!DSL_compute_profile_get(record->profile_id, &profile) || profile.arch_id != links->arch_id)
        return DSL_compute_error(diagnostic, "unknown profile");
    const DSL_TILE_SITE_RECORD &site = *links->site;
    const DSL_TILE_PLAN_RECORD &tile = *links->tile;
    const DSL_OPT_PLAN_RECORD &plan = *links->plan;
    if (!record->id || record->version != (bf16 ? 2u : 1u) || record->reserved || !record->source_line ||
        !record->owner_pu_st || record->owner_pu_st != links->owner_pu_st ||
        site.owner_pu_st != record->owner_pu_st || plan.owner_pu_st != record->owner_pu_st ||
        !record->region_id || record->region_id != links->region_id ||
        !record->source_identity_id || record->source_identity_id != links->source_identity_id ||
        !record->semantic_node_id || record->semantic_node_id != site.semantic_node_id ||
        !record->generation || record->generation != links->generation ||
        !record->plan_id || record->plan_id != plan.id ||
        !record->tile_plan_id || record->tile_plan_id != tile.id ||
        !site.id || tile.site_id != site.id || site.reserved || tile.reserved)
        return DSL_compute_error(diagnostic, "identity or invalidation mismatch");
    if (record->lowering_support != DSL_COMPUTE_REQUIRED || record->native_support != DSL_COMPUTE_REQUIRED ||
        plan.flags != DSL_OPT_PLAN_FLAG_ANALYSIS_ONLY || plan.cost_id || plan.fallback_plan_id ||
        plan.legality != DSL_OPT_LEGALITY_UNKNOWN || plan.rejection_reason != DSL_OPT_REJECT_INCOMPLETE_ANALYSIS ||
        record->required_ptx != profile.minimum_ptx || record->required_toolkit != profile.minimum_toolkit)
        return DSL_compute_error(diagnostic, "planning-only or toolchain boundary");
    UINT32 target = profile.family == DSL_COMPUTE_WGMMA ? DSL_TARGET_PROFILE_NVIDIA_HOPPER : DSL_TARGET_PROFILE_NVIDIA_BLACKWELL;
    if (record->descriptor_recipe != profile.descriptor_recipe ||
        record->a_source_tier != DSL_MEMORY_TIER_SHARED || record->b_source_tier != DSL_MEMORY_TIER_SHARED ||
        record->fragment_mapping != profile.fragment_mapping ||
        tile.target_profile_id != target ||
        (tile.instruction_family != DSL_TILE_INSTRUCTION_UNKNOWN &&
         !(bf16 && tile.instruction_family == DSL_TILE_INSTRUCTION_WGMMA &&
           tile.flags == (DSL_TILE_PLAN_FLAG_PROVISIONAL | DSL_TILE_PLAN_FLAG_COMPUTE_JOIN))) ||
        tile.instruction_m != profile.instruction_m || tile.instruction_n != profile.instruction_n ||
        tile.instruction_k != profile.instruction_k || (!bf16 && tile.cta_m != profile.instruction_m) ||
        (!bf16 && tile.cta_n != profile.instruction_n) || !tile.cta_k || tile.cta_k % profile.instruction_k ||
        !tile.cta_m || !tile.cta_n || !tile.problem_m || !tile.problem_n || !tile.problem_k || tile.problem_m % tile.cta_m ||
        tile.problem_n % tile.cta_n || tile.problem_k % tile.cta_k ||
        (!bf16 && (tile.threads_per_cta != profile.threads_per_cta || tile.warps_per_cta != 4)) ||
        tile.edge_policy != DSL_TILE_EDGE_EXACT || tile.a_shared_layout != DSL_TILE_A_LAYOUT_ROW_MAJOR ||
        tile.b_shared_layout != DSL_TILE_B_LAYOUT_ROW_MAJOR || tile.a_shared_stride != tile.cta_k)
        return DSL_compute_error(diagnostic, "unsupported geometry or representation recipe");
    const DSL_NUMERICAL_CONTRACT_RECORD &numerical = *links->numerical;
    if (!record->numerical_contract_id || record->numerical_contract_id != numerical.id || numerical.reserved ||
        numerical.source_format != profile.input_format || numerical.input_format != profile.input_format ||
        numerical.product_format != DSL_ACC_FORMAT_F32 || numerical.partial_format != DSL_ACC_FORMAT_F32 ||
        numerical.outer_format != DSL_ACC_FORMAT_F32 ||
        numerical.output_format != (bf16 ? DSL_ACC_FORMAT_BF16 : DSL_ACC_FORMAT_F32) ||
        numerical.permissions != DSL_ACC_PERMISSION_REASSOCIATE || numerical.maximum_span < tile.problem_k ||
        (bf16 ? (numerical.evidence_kind != DSL_ACC_EVIDENCE_PUBLISHED ||
         numerical.evidence_id != record->numerical_acceptance_id) :
         (numerical.evidence_kind != DSL_ACC_EVIDENCE_ISA || numerical.evidence_id != profile.evidence_toolkit)) ||
        !record->numerical_acceptance_id || record->numerical_acceptance_id != links->numerical_acceptance_id)
        return DSL_compute_error(diagnostic, "numerical contract mismatch");
    const DSL_TENSOR_EVOLUTION_NODE_ID expected[] = {record->operand_nodes[0], record->operand_nodes[1],
        record->accumulator_node, record->result_node};
    for (UINT32 index = 0; index < 4; ++index) {
        const DSL_TENSOR_EVOLUTION_NODE_RECORD &node = links->representations[index];
        if (!expected[index] || node.id != expected[index] || node.owner_pu_st != record->owner_pu_st ||
            !node.semantic_value_id || !node.descriptor_ty || !node.semantic_root_id || !node.representation_descriptor_id ||
            node.kind != DSL_TENSOR_EVOLUTION_NODE_INSTRUCTION_FRAGMENT ||
            node.flags != DSL_TENSOR_EVOLUTION_NODE_PROVISIONAL || node.reserved)
            return DSL_compute_error(diagnostic, "unresolved representation identity");
        for (UINT32 previous = 0; previous < index; ++previous)
            if (node.id == links->representations[previous].id)
                return DSL_compute_error(diagnostic, "duplicate representation identity");
        if (index >= 2 && node.semantic_value_id != site.semantic_value_id)
            return DSL_compute_error(diagnostic, "result semantic value mismatch");
    }
    const DSL_COMPUTE_FALLBACK_RECORD &fallback = *links->fallback;
    if (!record->fallback_requirement_id || record->fallback_requirement_id != fallback.id ||
        fallback.family != DSL_COMPUTE_SIMT || fallback.numerical_contract_id != numerical.id ||
        fallback.source_format != numerical.source_format || fallback.output_format != numerical.output_format ||
        fallback.support != DSL_COMPUTE_REQUIRED || fallback.plan_id || fallback.reserved ||
        fallback.generation != record->generation)
        return DSL_compute_error(diagnostic, "same-contract fallback requirement mismatch");
    const DSL_COMPUTE_PROTOCOL_RECORD &protocol = *links->protocol;
    if (!record->protocol_id || record->protocol_id != protocol.id || protocol.recipe != profile.completion_recipe ||
        protocol.obligations != profile.required_obligations || protocol.outstanding_groups != 1 || protocol.reserved)
        return DSL_compute_error(diagnostic, "completion recipe mismatch");
    const UINT32 events[] = {protocol.operand_ready, protocol.issue, protocol.completion,
        protocol.result_read, protocol.reuse_join, protocol.allocation, protocol.deallocation, protocol.permit_release};
    for (UINT32 index = 0; index < 8; ++index) {
        if ((index < 5 || profile.family == DSL_COMPUTE_TCGEN05) != (events[index] != 0))
            return DSL_compute_error(diagnostic, "missing or extraneous event requirement");
        for (UINT32 previous = 0; previous < index; ++previous)
            if (events[index] && events[index] == events[previous])
                return DSL_compute_error(diagnostic, "issue is not completion or reusable storage");
    }
    const DSL_COMPUTE_RESOURCE_RECORD &resources = *links->resources;
    const DSL_FETCH_RESOURCE_RECORD &storage = resources.storage;
    UINT64 minimum_shared = (UINT64)(tile.cta_m + tile.cta_n) * tile.cta_k * 2;
    if (resources.reserved || storage.reserved || storage.model != 1 ||
        storage.threads_per_cta != (bf16 ? tile.threads_per_cta : profile.threads_per_cta) || !storage.thread_limit ||
        storage.threads_per_cta > storage.thread_limit || !storage.register_capacity_per_thread ||
        storage.register_bytes_per_thread > storage.register_capacity_per_thread ||
        storage.register_bytes_per_thread < profile.accumulator_registers_per_thread * 4 ||
        storage.shared_bytes < minimum_shared || storage.shared_bytes > storage.shared_limit_bytes ||
        !storage.shared_limit_bytes || resources.allocation_scope != DSL_MEMORY_SCOPE_CTA)
        return DSL_compute_error(diagnostic, "invalid resource requirements");
    if (resources.tmem_lanes != profile.tmem_lanes || resources.tmem_columns != profile.tmem_columns ||
        (profile.family == DSL_COMPUTE_WGMMA ? resources.tmem_allocation_columns != 0 :
         (resources.tmem_allocation_columns < profile.tmem_columns ||
          resources.tmem_allocation_columns < profile.tmem_min_allocation ||
          resources.tmem_allocation_columns > profile.tmem_max_allocation ||
          (resources.tmem_allocation_columns & (resources.tmem_allocation_columns - 1)) != 0)))
        return DSL_compute_error(diagnostic, "invalid TMEM allocation requirement");
    return TRUE;
}

/* Preserve the original MMA1 inventory contract; HBT1 joins use a separate
 * versioned API. Borrow inputs and never publish state on failure. */
BOOL DSL_compute_realization_verify(const DSL_COMPUTE_REALIZATION_RECORD *record,
    const DSL_COMPUTE_REALIZATION_LINKS *links, FILE *diagnostic)
{
    return DSL_compute_realization_verify_impl(record, links, FALSE, diagnostic);
}

/* Emit an isolated analysis contract, including unknown timing and absent
 * lowerability; source line is the final field on every candidate row.
 * Null stream or invalid borrowed records returns FALSE before printing;
 * stream errors return FALSE after potentially partial output. No input or
 * WHIRL mutation, publication transaction or rollback is performed. */
BOOL DSL_compute_realization_print(FILE *file, const DSL_COMPUTE_REALIZATION_RECORD *record,
    const DSL_COMPUTE_REALIZATION_LINKS *links)
{
    if (file == NULL || !DSL_compute_realization_verify(record, links, NULL))
        return FALSE;
    DSL_COMPUTE_PROFILE_RECORD profile;
    DSL_compute_profile_get(record->profile_id, &profile);
    fprintf(file, "# What it summarizes: MMA1 structural compute inventory and required fallback/resources/events; no selection or WHIRL actions.\n");
    fprintf(file, "# AI_COMPUTE 1 PROFILE id revision arch variant family M N K threads issuers alloc_threads fragment accumulator_storage acc_rf tmem_lanes tmem_cols ptx_floor toolkit_floor evidence_ptx evidence_toolkit rate latency lowering native\n");
    fprintf(file, "AI_COMPUTE 1 PROFILE %u %u %s %s %u %u %u %u %u %u %u %u %u %u %u %u %u %u %u %u unknown unknown required required\n",
        profile.id, profile.revision, profile.architecture, profile.variant, profile.family,
        profile.instruction_m, profile.instruction_n, profile.instruction_k, profile.threads_per_cta,
        profile.mma_issuers, profile.allocation_threads, profile.fragment_mapping, profile.accumulator_tier,
        profile.accumulator_registers_per_thread, profile.tmem_lanes, profile.tmem_columns,
        profile.minimum_ptx, profile.minimum_toolkit, profile.evidence_ptx, profile.evidence_toolkit);
    fprintf(file, "# AI_COMPUTE 1 LIMITS profile cta_group descriptor_alignment tmem_min tmem_max descriptor_recipe completion_recipe capability descriptor_state\n");
    fprintf(file, "AI_COMPUTE 1 LIMITS %u %u %u %u %u %u %u isa_documented encoding_required\n",
        profile.id, profile.cta_group, profile.descriptor_alignment, profile.tmem_min_allocation,
        profile.tmem_max_allocation, profile.descriptor_recipe, profile.completion_recipe);
    fprintf(file, "# AI_COMPUTE 1 CAND id owner source region node plan tile numerical acceptance protocol fallback generation status source_line\n");
    fprintf(file, "AI_COMPUTE 1 CAND %u %u %u %u %u %u %u %u %u %u %u %llu planning_only %u\n",
        record->id, record->owner_pu_st, record->source_identity_id, record->region_id,
        record->semantic_node_id, record->plan_id, record->tile_plan_id, record->numerical_contract_id,
        record->numerical_acceptance_id, record->protocol_id, record->fallback_requirement_id,
        (unsigned long long)record->generation, record->source_line);
    fprintf(file, "# AI_COMPUTE 1 REPRESENTATION candidate role node value tensor_ty semantic_root representation descriptor_recipe source_tier source_line\n");
    for (UINT32 index = 0; index < 4; ++index) {
        const DSL_TENSOR_EVOLUTION_NODE_RECORD &node = links->representations[index];
        UINT32 tier = index < 2 ? DSL_MEMORY_TIER_SHARED : 0;
        fprintf(file, "AI_COMPUTE 1 REPRESENTATION %u %u %u %u %u %u %u %u %u %u\n",
            record->id, index, node.id, node.semantic_value_id, node.descriptor_ty,
            node.semantic_root_id, node.representation_descriptor_id, record->descriptor_recipe,
            tier, record->source_line);
    }
    fprintf(file, "# AI_COMPUTE 1 PROTOCOL id recipe required_bits ready issue complete read reuse alloc free permit outstanding proof source_line\n");
    const DSL_COMPUTE_PROTOCOL_RECORD &protocol = *links->protocol;
    fprintf(file, "AI_COMPUTE 1 PROTOCOL %u %u %u %u %u %u %u %u %u %u %u %u required %u\n",
        protocol.id, protocol.recipe, protocol.obligations, protocol.operand_ready, protocol.issue,
        protocol.completion, protocol.result_read, protocol.reuse_join, protocol.allocation,
        protocol.deallocation, protocol.permit_release, protocol.outstanding_groups, record->source_line);
    fprintf(file, "# AI_COMPUTE 1 RESOURCE id logical_rf_bytes rf_limit shared_bytes shared_limit threads thread_limit tmem_lanes tmem_columns alloc_columns scope native_registers source_line\n");
    const DSL_COMPUTE_RESOURCE_RECORD &resources = *links->resources;
    fprintf(file, "AI_COMPUTE 1 RESOURCE %u %u %u %llu %llu %u %u %u %u %u %u unknown %u\n", record->id,
        resources.storage.register_bytes_per_thread, resources.storage.register_capacity_per_thread,
        (unsigned long long)resources.storage.shared_bytes, (unsigned long long)resources.storage.shared_limit_bytes,
        resources.storage.threads_per_cta, resources.storage.thread_limit,
        resources.tmem_lanes, resources.tmem_columns, resources.tmem_allocation_columns,
        resources.allocation_scope, record->source_line);
    fprintf(file, "# AI_COMPUTE 1 FALLBACK requirement family contract source output plan status source_line\n");
    const DSL_COMPUTE_FALLBACK_RECORD &fallback = *links->fallback;
    fprintf(file, "AI_COMPUTE 1 FALLBACK %u simt %u %u %u %u required_unimplemented %u\n",
        fallback.id, fallback.numerical_contract_id, fallback.source_format, fallback.output_format,
        fallback.plan_id, record->source_line);
    return !ferror(file);
}

/* Recognize the runtime format vocabulary without reinterpreting it as WHIRL
 * MTYPEs. Unsupported/unknown formats fail resolution before search. */
static BOOL DSL_precision_format(UINT32 format)
{
    return format >= DSL_ACC_FORMAT_F32 && format <= DSL_ACC_FORMAT_F64;
}

/* Conservatively require permission except for identity or promotion to
 * F32/F64. This does not implement or certify target conversion lowering. */
static BOOL DSL_precision_loses_source(UINT32 source, UINT32 result)
{
    return source != result && result != DSL_ACC_FORMAT_F64 &&
        (result != DSL_ACC_FORMAT_F32 || source == DSL_ACC_FORMAT_F64);
}

/* Default only unbound fields, retaining the declared policy for freshness.
 * The source contract, never an architecture, supplies arithmetic permission.
 * Publish once after all checks, so rejection preserves caller output. */
BOOL DSL_precision_contract_resolve(const DSL_NUMERICAL_CONTRACT_RECORD *declared,
    UINT32 acceptance_id, UINT64 generation, DSL_PRECISION_CONTRACT_RECORD *resolved,
    FILE *diagnostic)
{
    if (!declared || !resolved || !declared->id || declared->reserved ||
        !acceptance_id || !generation || !declared->maximum_span ||
        (declared->permissions & ~(DSL_ACC_PERMISSION_REASSOCIATE | DSL_ACC_PERMISSION_NARROW)) ||
        declared->evidence_kind > DSL_ACC_EVIDENCE_NATIVE ||
        ((declared->evidence_kind == DSL_ACC_EVIDENCE_UNKNOWN) != (declared->evidence_id == 0)) ||
        (declared->permissions && !declared->evidence_id))
        return DSL_compute_error(diagnostic, "unresolved numerical policy or evidence");
    DSL_PRECISION_CONTRACT_RECORD result = {};
    result.declared = result.effective = *declared;
    DSL_NUMERICAL_CONTRACT_RECORD &effective = result.effective;
    if (!effective.source_format) effective.source_format = DSL_ACC_FORMAT_F32;
    if (!effective.input_format) effective.input_format = effective.source_format;
    const UINT32 default_state = effective.source_format == DSL_ACC_FORMAT_F64 ?
        DSL_ACC_FORMAT_F64 : DSL_ACC_FORMAT_F32;
    if (!effective.product_format) effective.product_format = default_state;
    if (!effective.partial_format) effective.partial_format = default_state;
    if (!effective.outer_format) effective.outer_format = default_state;
    if (!effective.output_format) effective.output_format = effective.source_format;
    if (!DSL_precision_format(effective.source_format) || !DSL_precision_format(effective.input_format) ||
        !DSL_precision_format(effective.product_format) || !DSL_precision_format(effective.partial_format) ||
        !DSL_precision_format(effective.outer_format) || !DSL_precision_format(effective.output_format) ||
        ((DSL_precision_loses_source(effective.source_format, effective.input_format) ||
          DSL_precision_loses_source(effective.source_format, effective.product_format) ||
          DSL_precision_loses_source(effective.source_format, effective.partial_format) ||
          DSL_precision_loses_source(effective.source_format, effective.outer_format) ||
          DSL_precision_loses_source(effective.source_format, effective.output_format)) &&
         !(effective.permissions & DSL_ACC_PERMISSION_NARROW)))
        return DSL_compute_error(diagnostic, "unsupported format or unauthorized precision conversion");
    result.acceptance_id = acceptance_id;
    result.generation = generation;
    result.operand_precision = DSL_COMPUTE_PRECISION_SOURCE;
    *resolved = result;
    return TRUE;
}

/* Numerical records contain twelve UINT32 fields, with no padding. Compare
 * the enclosing record fieldwise so ABI padding never becomes cache identity.
 * This full equality is the pre-hash freshness predicate for HBT2 consumers. */
BOOL DSL_precision_contract_equal(const DSL_PRECISION_CONTRACT_RECORD *left,
    const DSL_PRECISION_CONTRACT_RECORD *right)
{
    return left && right &&
        !memcmp(&left->declared, &right->declared, sizeof(left->declared)) &&
        !memcmp(&left->effective, &right->effective, sizeof(left->effective)) &&
        left->acceptance_id == right->acceptance_id && left->generation == right->generation &&
        left->operand_precision == right->operand_precision &&
        left->internal_precision_bits == right->internal_precision_bits &&
        left->internal_evidence_kind == right->internal_evidence_kind &&
        left->internal_evidence_id == right->internal_evidence_id;
}

/* Join only implemented BF16 recipes. Geometry starts from the immutable atom;
 * the panel, outer ownership, delivery, fragment and epilogue must agree before
 * any caller may materialize. These are bounded requirements, not profitability,
 * actual allocation/spill evidence or proof of event-graph completion. */
BOOL DSL_compute_bf16_realization_verify(const DSL_COMPUTE_REALIZATION_RECORD *record,
    const DSL_COMPUTE_REALIZATION_LINKS *links,
    const DSL_BF16_CANDIDATE_LINKS *candidate, FILE *diagnostic)
{
    if (!candidate || !candidate->precision || !candidate->schedule ||
        !candidate->site || !candidate->movement || !candidate->operands || !candidate->stages ||
        !DSL_compute_realization_verify_impl(record, links, TRUE, diagnostic))
        return DSL_compute_error(diagnostic, "missing or rejected BF16 joins");
    const DSL_PRECISION_CONTRACT_RECORD &precision = *candidate->precision;
    const DSL_BF16_SCHEDULE_RECORD &schedule = *candidate->schedule;
    const DSL_TILE_PLAN_RECORD &tile = *links->tile;
    const DSL_FETCH_PLAN_RECORD &movement = *candidate->movement;
    const DSL_FETCH_RESOURCE_RECORD &storage = links->resources->storage;
    DSL_COMPUTE_PROFILE_RECORD profile;
    DSL_compute_profile_get(record->profile_id, &profile);

    // Re-resolve the retained declaration, not a target-supplied policy. This
    // rejects stale effective state and unsupported internal-precision claims.
    DSL_PRECISION_CONTRACT_RECORD resolved;
    if (!DSL_precision_contract_resolve(&precision.declared,
            record->numerical_acceptance_id, record->generation, &resolved, diagnostic) ||
        !DSL_precision_contract_equal(&precision, &resolved) ||
        memcmp(&precision.effective, links->numerical, sizeof(precision.effective)) ||
        precision.effective.source_format != DSL_ACC_FORMAT_BF16 ||
        precision.acceptance_id != DSL_BF16_MATMUL_V4_ACCEPTANCE ||
        schedule.device_id != DSL_HARDWARE_DEVICE_H20_96GB ||
        profile.arch_id != DSL_HARDWARE_ARCH_SM_90A || profile.family != DSL_COMPUTE_WGMMA ||
        profile.input_format != DSL_ACC_FORMAT_BF16 || profile.instruction_m != 64 ||
        profile.instruction_k != 16 || schedule.profile_revision != profile.revision ||
        schedule.optimization_level != 3 || schedule.ptx < profile.minimum_ptx ||
        schedule.toolkit < profile.minimum_toolkit)
        return DSL_compute_error(diagnostic, "BF16 precision freshness or exact target mismatch");

    // The advanced experiment remains restricted to the existing 1024^3 case.
    // A K144 pilot can admit K16, never a K64 recipe by truncating its tail.
    const BOOL tma = movement.engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC;
    const BOOL large = tile.problem_m == 1024 && tile.problem_n == 1024 && tile.problem_k == 1024;
    const BOOL wide_atom = profile.instruction_n == 128;
    const BOOL outer = tile.cta_m != profile.instruction_m || tile.cta_n != profile.instruction_n;
    const UINT32 groups = (tile.cta_m / profile.instruction_m) * (tile.cta_n / profile.instruction_n);
    if (tile.problem_m >= INT_MAX || tile.problem_n >= INT_MAX || tile.problem_k >= INT_MAX ||
        tile.problem_m * tile.problem_n > ((((UINT64)1 << 63) - 1) / 4) ||
        (profile.instruction_n != 64 && !wide_atom) ||
        (tile.cta_k != 16 && tile.cta_k != 64) || schedule.register_fragment > 1 ||
        (!large && (schedule.register_fragment || tile.cta_k != 16 || tma || outer || wide_atom)) ||
        (tile.cta_k == 64 && !schedule.register_fragment) ||
        (wide_atom && (!tma || outer)) ||
        (outer && (!tma || wide_atom || tile.cta_m != 128 ||
                   (tile.cta_n != 64 && tile.cta_n != 128))) ||
        (!outer && (tile.cta_m != 64 || tile.cta_n != profile.instruction_n)) ||
        tile.cta_m % profile.instruction_m || tile.cta_n % profile.instruction_n ||
        !groups || tile.threads_per_cta != groups * profile.threads_per_cta + schedule.producer_threads ||
        tile.warps_per_cta != tile.threads_per_cta / 32 ||
        (schedule.producer_threads != 0 && schedule.producer_threads != 32) ||
        (schedule.producer_threads && (!tma || outer || wide_atom)) ||
        (tma ? (!schedule.register_fragment || tile.cta_k != 64 ||
                schedule.slots < 2 || schedule.slots > 4 ||
                (!schedule.producer_threads && schedule.slots != 2) ||
                schedule.ptx < 806 || schedule.toolkit < 12080) :
               (movement.engine != DSL_MEMORY_MOVEMENT_VECTOR || schedule.slots != 1 || schedule.producer_threads)) ||
        (schedule.store_bits != 16 && schedule.store_bits != 32) ||
        (schedule.store_bits == 32 && (!tma || outer || wide_atom || tile.problem_n % 2)) ||
        schedule.alignment_guard != (schedule.store_bits == 32 ? 4u : 0u) ||
        schedule.shared_alignment != (tma ? 1024u : 16u) ||
        schedule.swizzle_bytes != (tma ? 128u : 0u))
        return DSL_compute_error(diagnostic, "unsupported BF16 recipe combination");

    // Count-sized arrays must be rejected before even their first row is read.
    if (movement.fetch_count != 2 || movement.stage_count != schedule.slots)
        return DSL_compute_error(diagnostic, "BF16 operand or slot count mismatch");

    // Logical panel/barrier reservation is distinct from assembler static
    // padding. Dynamic arenas retain their existing 1024-byte base obligation.
    const UINT64 panel_bytes = (UINT64)(tile.cta_m + tile.cta_n) * tile.cta_k * 2;
    const UINT64 data_bytes = panel_bytes * schedule.slots;
    const BOOL dynamic = tma && (outer || wide_atom || schedule.slots > 2);
    const UINT64 overhead = !tma ? 0 : dynamic ? 1024 :
        schedule.producer_threads ? schedule.slots * 16 : 16;
    if (schedule.dynamic_shared_bytes != (dynamic ? data_bytes : 0) ||
        storage.shared_bytes != data_bytes + overhead ||
        storage.register_bytes_per_thread < profile.accumulator_registers_per_thread * 4 ||
        tile.registers_per_thread != profile.accumulator_registers_per_thread ||
        tile.shared_bytes_per_stage != panel_bytes || tile.maximum_buffer_stages != schedule.slots ||
        tile.smem_a_allocation_bytes != (UINT64)tile.cta_m * tile.cta_k * 2 * schedule.slots ||
        tile.smem_b_allocation_bytes != (UINT64)tile.cta_n * tile.cta_k * 2 * schedule.slots ||
        candidate->site->owner_pu_st != record->owner_pu_st || candidate->site->reserved ||
        candidate->site->semantic_node_id != record->semantic_node_id ||
        candidate->site->semantic_value_id != links->site->semantic_value_id ||
        candidate->site->tile_site_id != tile.site_id || candidate->site->selected_tile_plan_id != tile.id ||
        links->site->semantic_root_id != links->representations[3].semantic_root_id ||
        tile.source_descriptor_ty != links->representations[3].descriptor_ty ||
        tile.optimization_plan_id != record->plan_id || tile.result_evolution_node_id != record->result_node ||
        movement.optimization_plan_id != record->plan_id ||
        movement.tile_plan_id != tile.id || !movement.id || !movement.site_id ||
        movement.site_id != candidate->site->id || movement.first_fetch_id != candidate->operands[0].id ||
        movement.first_stage_id != candidate->stages[0].id ||
        movement.prefetch_distance != (tma ? schedule.slots - 1 : 0u) ||
        movement.issue_point != (tma ? DSL_FETCH_ISSUE_PROLOGUE : DSL_FETCH_ISSUE_CONSUMER) ||
        movement.arrival_barrier != (tma ? DSL_FETCH_BARRIER_ARRIVAL : DSL_FETCH_BARRIER_CTA) ||
        movement.wait_point != (tma ? DSL_FETCH_WAIT_PIPELINE_STAGE : DSL_FETCH_WAIT_BEFORE_CONSUMER) ||
        movement.edge_policy != DSL_TILE_EDGE_EXACT ||
        movement.barrier_count != (tma ? schedule.slots * (schedule.producer_threads ? 2 : 1) : 1u) ||
        movement.target_profile_id != tile.target_profile_id ||
        movement.buffering_bytes != storage.shared_bytes ||
        movement.buffering_capacity_bytes != storage.shared_limit_bytes ||
        movement.resources.model != storage.model ||
        movement.resources.shared_bytes != storage.shared_bytes ||
        movement.resources.shared_limit_bytes != storage.shared_limit_bytes ||
        movement.resources.threads_per_cta != storage.threads_per_cta ||
        movement.resources.thread_limit != storage.thread_limit ||
        movement.resources.register_bytes_per_thread != storage.register_bytes_per_thread ||
        movement.resources.register_capacity_per_thread != storage.register_capacity_per_thread ||
        movement.resources.reserved || movement.reserved ||
        movement.flags != (DSL_FETCH_PLAN_FLAG_PROVISIONAL | (tma ? DSL_FETCH_PLAN_FLAG_ASYNC : 0) |
            (tile.instruction_family == DSL_TILE_INSTRUCTION_WGMMA ? DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN : 0)) ||
        movement.raw_movement_cost != DSL_TILE_UNKNOWN_U64 ||
        movement.hidden_movement_cost != DSL_TILE_UNKNOWN_U64 ||
        movement.unhidden_movement_cost != DSL_TILE_UNKNOWN_U64)
        return DSL_compute_error(diagnostic, "BF16 movement/resource reservation mismatch");
    if ((schedule.producer_threads != 0) != (schedule.release_event != 0) ||
        (schedule.release_event && (schedule.release_event == links->protocol->operand_ready ||
         schedule.release_event == links->protocol->issue || schedule.release_event == links->protocol->completion ||
         schedule.release_event == links->protocol->result_read || schedule.release_event == links->protocol->reuse_join)))
        return DSL_compute_error(diagnostic, "producer release aliases readiness or MMA completion");
    for (UINT32 index = 0; index < 2; ++index) {
        const DSL_FETCH_RECORD &operand = candidate->operands[index];
        if (!operand.id || (index && operand.id == candidate->operands[0].id) ||
            operand.pipeline_plan_id != movement.id || operand.operand_ordinal != index ||
            operand.value_id != links->representations[index].semantic_value_id ||
            operand.descriptor_ty != links->representations[index].descriptor_ty ||
            operand.source_tier_kind != DSL_MEMORY_TIER_HBM || operand.destination_tier_kind != DSL_MEMORY_TIER_SHARED ||
            operand.source_evolution_node_id != links->representations[index].semantic_root_id ||
            operand.result_evolution_node_id != record->operand_nodes[index] ||
            operand.engine != movement.engine || operand.minimum_alignment != (tma ? 16u : 2u) ||
            operand.raw_movement_cost != DSL_TILE_UNKNOWN_U64 ||
            operand.hidden_movement_cost != DSL_TILE_UNKNOWN_U64 ||
            operand.unhidden_movement_cost != DSL_TILE_UNKNOWN_U64 ||
            operand.bytes_per_stage != (UINT64)(index ? tile.cta_n : tile.cta_m) * tile.cta_k * 2 ||
            operand.flags != (DSL_FETCH_RECORD_FLAG_STAGED | DSL_FETCH_RECORD_FLAG_REQUIRES_BARRIER |
                              (tma ? DSL_FETCH_RECORD_FLAG_ASYNC : 0)) || operand.reserved)
            return DSL_compute_error(diagnostic, "BF16 A/B representation/delivery mismatch");
    }
    // Each reusable slot has a distinct stage identity. Copy readiness remains
    // separate from MMA completion and all-reader release in the protocol join.
    for (UINT32 index = 0; index < schedule.slots; ++index) {
        const DSL_PIPELINE_STAGE_RECORD &stage = candidate->stages[index];
        if (!stage.id || stage.pipeline_plan_id != movement.id || stage.ordinal != index ||
            stage.buffer_slot != index || stage.prefetch_distance != movement.prefetch_distance ||
            stage.issue_point != movement.issue_point || stage.arrival_barrier != movement.arrival_barrier ||
            stage.wait_point != movement.wait_point || stage.reserved)
            return DSL_compute_error(diagnostic, "BF16 slot lifetime requirement mismatch");
        for (UINT32 previous = 0; previous < index; ++previous)
            if (stage.id == candidate->stages[previous].id)
                return DSL_compute_error(diagnostic, "duplicate BF16 slot identity");
    }
    return TRUE;
}

/* Report the detached joined contract, never a selected executable or estimate.
 * Rejected input prints nothing; stream failure may leave partial diagnostics.
 * Keep source position last and all unavailable timing/accuracy facts explicit. */
BOOL DSL_compute_bf16_realization_print(FILE *file,
    const DSL_COMPUTE_REALIZATION_RECORD *record, const DSL_COMPUTE_REALIZATION_LINKS *links,
    const DSL_BF16_CANDIDATE_LINKS *candidate)
{
    if (!file || !DSL_compute_bf16_realization_verify(record, links, candidate, NULL))
        return FALSE;
    const DSL_TILE_PLAN_RECORD &tile = *links->tile;
    const DSL_BF16_SCHEDULE_RECORD &schedule = *candidate->schedule;
    fprintf(file, "AI_COMPUTE 2 BF16 candidate=%u profile=%u revision=%u numerical=%u acceptance=%u generation=%llu "
        "source=%u storage=%u operand=%u product=%u partial=%u outer=%u output=%u permissions=%u "
        "evidence=%u:%u conversion=rne_bf16 internal_bits=unknown timing=unknown native_registers=unknown "
        "tile=%ux%ux%u atom=%ux%ux%u threads=%u fragment=%u slots=%u producer=%u "
        "store_bits=%u alignment_guard=%u dynamic_shared=%llu fallback=typed_simt_required source_line=%u\n",
        record->id, record->profile_id, schedule.profile_revision, record->numerical_contract_id,
        record->numerical_acceptance_id, (unsigned long long)record->generation,
        links->numerical->source_format, links->numerical->source_format, links->numerical->input_format,
        links->numerical->product_format, links->numerical->partial_format, links->numerical->outer_format,
        links->numerical->output_format, links->numerical->permissions, links->numerical->evidence_kind,
        links->numerical->evidence_id, tile.cta_m, tile.cta_n, tile.cta_k, tile.instruction_m,
        tile.instruction_n, tile.instruction_k, tile.threads_per_cta, record->fragment_mapping,
        schedule.slots, schedule.producer_threads, schedule.store_bits, schedule.alignment_guard,
        (unsigned long long)schedule.dynamic_shared_bytes, record->source_line);
    return !ferror(file);
}
