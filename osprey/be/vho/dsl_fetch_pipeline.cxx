/*
 * Copyright (C) 2026 Open64 Project
 */

/*
 * VHO-owned copied storage, structural validation and runtime inspection for
 * CommonFetchPlanIR/CommonPipelineIR. The caller controls PU scope and store lifetime;
 * this service does not inspect active WHIRL or make optimization decisions.
 * Relocation preserves executable behavior and adds no .B rows, sections or
 * reader/writer changes. Policy remains in the companion *_opt implementation.
 * Design: doc/AI-COMPILER-OPTIMIZATION-AIO10-FETCH-PIPELINE.md.
 * HBT2 adds explicitly provisional compute joins, never cost/selection authority.
 * Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md.
 * Ownership: doc/DSL-BACKEND-OWNERSHIP-RELOCATION.md.
 */

#include <vector>

#include "dsl_fetch_pipeline.h"

struct DSL_FETCH_PIPELINE_IR {
    ST_IDX owner_pu_st;
    std::vector<DSL_FETCH_SITE_RECORD> sites;
    std::vector<DSL_FETCH_PLAN_RECORD> plans;
    std::vector<DSL_FETCH_RECORD> fetches;
    std::vector<DSL_PIPELINE_STAGE_RECORD> stages;
};

static const char *DSL_fetch_issue_name_table[] = {
    "unknown", "consumer", "previous_k_tile", "prologue"
};

static const char *DSL_fetch_barrier_name_table[] = {
    "none", "cta", "arrival"
};

static const char *DSL_fetch_wait_name_table[] = {
    "none", "before_consumer", "pipeline_stage"
};

/* Return FALSE for the caller's rejected structural check, optionally writing
 * message and a runtime table ID to the borrowed stream. ID zero denotes an
 * owner/create/table-wide failure; no record, output buffer or IR is mutated. */
static BOOL
DSL_Fetch_IR_Report (FILE *diagnostic, const char *message, UINT32 id)
{
    if (diagnostic != NULL)
        fprintf(diagnostic, "DSL fetch pipeline IR error: %s id=%u\n",
                message, id);
    return FALSE;
}

/* Borrow a static issue point spelling indexed by its numeric value;
 * return "unknown" outside the name table without allocation or state changes. */
const char *
DSL_fetch_issue_point_name (UINT32 point)
{
    return point < sizeof(DSL_fetch_issue_name_table) /
                       sizeof(DSL_fetch_issue_name_table[0]) ?
           DSL_fetch_issue_name_table[point] : "unknown";
}

/* Borrow a static barrier kind spelling indexed by its numeric value;
 * return "unknown" outside the name table without allocation or state changes. */
const char *
DSL_fetch_barrier_name (UINT32 barrier)
{
    return barrier < sizeof(DSL_fetch_barrier_name_table) /
                         sizeof(DSL_fetch_barrier_name_table[0]) ?
           DSL_fetch_barrier_name_table[barrier] : "unknown";
}

/* Borrow a static wait point spelling indexed by its numeric value;
 * return "unknown" outside the name table without allocation or state changes. */
const char *
DSL_fetch_wait_point_name (UINT32 point)
{
    return point < sizeof(DSL_fetch_wait_name_table) /
                       sizeof(DSL_fetch_wait_name_table[0]) ?
           DSL_fetch_wait_name_table[point] : "unknown";
}

/* Recognize an unavailable triple without adding sentinel values. Borrow
 * caller costs; this predicate grants neither a zero estimate nor selection. */
static BOOL
DSL_fetch_costs_unknown (UINT64 raw, UINT64 hidden, UINT64 unhidden)
{
    return raw == DSL_TILE_UNKNOWN_U64 && hidden == DSL_TILE_UNKNOWN_U64 &&
        unhidden == DSL_TILE_UNKNOWN_U64;
}

/* Validate ordinary cost arithmetic without wraparound or sentinel aliases.
 * Read caller values only; FALSE rejects mixed/unavailable costs atomically. */
static BOOL
DSL_fetch_costs_known (UINT64 raw, UINT64 hidden, UINT64 unhidden)
{
    return raw != DSL_TILE_UNKNOWN_U64 && hidden != DSL_TILE_UNKNOWN_U64 &&
        unhidden != DSL_TILE_UNKNOWN_U64 &&
        hidden <= DSL_TILE_UNKNOWN_U64 - unhidden && raw == hidden + unhidden;
}

/* Bound the detached compute movement shape and deny all selection/legality
 * authority. Operand payload geometry is reconciled after its two rows pass
 * structural checks; target/profile/precision/protocol proof stays external. */
static BOOL
DSL_fetch_compute_join_valid (const DSL_FETCH_PLAN_RECORD &plan)
{
    const BOOL tma = plan.engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC;
    const UINT32 required = DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN |
        DSL_FETCH_PLAN_FLAG_PROVISIONAL | (tma ? DSL_FETCH_PLAN_FLAG_ASYNC : 0);
    return plan.flags == required &&
        plan.target_profile_id == DSL_TARGET_PROFILE_NVIDIA_HOPPER &&
        plan.legality == DSL_OPT_LEGALITY_UNKNOWN &&
        plan.rejection_reason == DSL_OPT_REJECT_INCOMPLETE_ANALYSIS &&
        plan.fetch_count == 2 && plan.edge_policy == DSL_TILE_EDGE_EXACT &&
        (tma ? (plan.stage_count >= 2 && plan.stage_count <= 4 &&
                plan.prefetch_distance == plan.stage_count - 1 &&
                plan.issue_point == DSL_FETCH_ISSUE_PROLOGUE &&
                plan.arrival_barrier == DSL_FETCH_BARRIER_ARRIVAL &&
                plan.wait_point == DSL_FETCH_WAIT_PIPELINE_STAGE &&
                (plan.barrier_count == plan.stage_count * 2 ||
                 (plan.stage_count == 2 && plan.barrier_count == 2))) :
               (plan.engine == DSL_MEMORY_MOVEMENT_VECTOR &&
                plan.stage_count == 1 && plan.prefetch_distance == 0 &&
                plan.issue_point == DSL_FETCH_ISSUE_CONSUMER &&
                plan.arrival_barrier == DSL_FETCH_BARRIER_CTA &&
                plan.wait_point == DSL_FETCH_WAIT_BEFORE_CONSUMER &&
                plan.barrier_count == 1)) &&
        plan.resources.model == 1 &&
        plan.resources.shared_bytes == plan.buffering_bytes &&
        plan.resources.shared_limit_bytes == plan.buffering_capacity_bytes &&
        plan.buffering_bytes != 0 &&
        plan.buffering_bytes <= plan.buffering_capacity_bytes;
}

/* Read-only structural check of copied site/plan/fetch/stage ranges,
 * selection and tile joins, direct-versus-staged fields, stored cost sums and
 * optional resource ledgers. A version-one ledger must fit its recorded limits
 * for a proven plan; target formulas and semantic legality are not re-proved.
 * Marked compute joins are unselected UNKNOWN/INCOMPLETE vector/TMA rows with
 * all plan/operand costs UNKNOWN; those sentinels never enter arithmetic.
 * Ordinary known costs use checked sums and cannot carry UNKNOWN sentinels.
 * The H4 flag is runtime-only vocabulary; owning VHO preflights its meaning.
 * Return FALSE at the first detected defect with optional diagnostics, leaving
 * caller records and the store unchanged. */
BOOL
DSL_fetch_pipeline_ir_verify
        (const DSL_FETCH_PIPELINE_IR *ir, FILE *diagnostic)
{
    if (ir == NULL || ir->owner_pu_st == ST_IDX_ZERO)
        return DSL_Fetch_IR_Report(diagnostic, "invalid owner", 0);

    /* Each site partitions plans, and each plan partitions fetch/stage rows;
     * the first plan is the demand baseline, distinct from a direct alternative. */
    UINT32 expected_plan = 1;
    UINT32 expected_fetch = 1;
    UINT32 expected_stage = 1;
    for (UINT32 i = 0; i < ir->sites.size(); ++i) {
        const DSL_FETCH_SITE_RECORD &site = ir->sites[i];
        if (site.id != i + 1 || site.owner_pu_st != ir->owner_pu_st ||
            site.semantic_node_id == 0 || site.semantic_value_id == 0 ||
            site.tile_site_id == 0 || site.selected_tile_plan_id == 0 ||
            site.first_pipeline_plan_id != expected_plan ||
            site.pipeline_plan_count == 0 || site.baseline_plan_id == 0 ||
            site.reserved != 0)
            return DSL_Fetch_IR_Report(diagnostic, "invalid site", site.id);
        BOOL selected_found = site.selected_plan_id == 0;
        for (UINT32 j = 0; j < site.pipeline_plan_count; ++j) {
            if (expected_plan > ir->plans.size())
                return DSL_Fetch_IR_Report
                           (diagnostic, "plan range overflow", site.id);
            const DSL_FETCH_PLAN_RECORD &plan = ir->plans[expected_plan - 1];
            BOOL baseline = j == 0;
            const BOOL compute_join =
                (plan.flags & DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN) != 0;
            if (compute_join && (baseline || site.selected_plan_id != 0 ||
                                 !DSL_fetch_compute_join_valid(plan)))
                return DSL_Fetch_IR_Report(diagnostic, "invalid compute join", plan.id);
            UINT32 known_flags = DSL_FETCH_PLAN_FLAG_BASELINE |
                                 DSL_FETCH_PLAN_FLAG_PROVISIONAL |
                                 DSL_FETCH_PLAN_FLAG_ASYNC |
                                 DSL_FETCH_PLAN_FLAG_DIRECT |
                                 DSL_FETCH_PLAN_FLAG_RETAIN_B |
                                 DSL_FETCH_PLAN_FLAG_SEMANTICS_PRESERVING |
                                 DSL_FETCH_PLAN_FLAG_COMPUTE_JOIN;
            if (plan.id != expected_plan || plan.site_id != site.id ||
                plan.tile_plan_id != site.selected_tile_plan_id ||
                plan.target_profile_id == 0 ||
                plan.engine < DSL_MEMORY_MOVEMENT_DEMAND ||
                plan.engine > DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC ||
                plan.first_fetch_id != expected_fetch || plan.fetch_count == 0 ||
                plan.first_stage_id != expected_stage || plan.stage_count == 0 ||
                plan.issue_point < DSL_FETCH_ISSUE_CONSUMER ||
                plan.issue_point > DSL_FETCH_ISSUE_PROLOGUE ||
                plan.arrival_barrier > DSL_FETCH_BARRIER_ARRIVAL ||
                plan.wait_point > DSL_FETCH_WAIT_PIPELINE_STAGE ||
                plan.edge_policy <= DSL_TILE_EDGE_UNKNOWN ||
                plan.edge_policy > DSL_TILE_EDGE_PREDICATED ||
                !(compute_join ? DSL_fetch_costs_unknown(plan.raw_movement_cost,
                    plan.hidden_movement_cost, plan.unhidden_movement_cost) :
                    DSL_fetch_costs_known(plan.raw_movement_cost,
                    plan.hidden_movement_cost, plan.unhidden_movement_cost)) ||
                plan.legality > DSL_OPT_LEGALITY_REJECTED ||
                plan.rejection_reason > DSL_OPT_REJECT_PROVIDER_UNAVAILABLE ||
                plan.candidate_id == 0 || plan.optimization_plan_id == 0 ||
                (plan.flags & ~known_flags) != 0 || plan.reserved != 0 ||
                baseline !=
                    ((plan.flags & DSL_FETCH_PLAN_FLAG_BASELINE) != 0) ||
                (baseline && plan.engine != DSL_MEMORY_MOVEMENT_DEMAND))
                return DSL_Fetch_IR_Report
                           (diagnostic, "invalid plan", plan.id);
            /* Stored resource limits are checked only as supplied; an absent
             * ledger stays absent and is not replaced by a target estimate. */
            const BOOL direct = (plan.flags & DSL_FETCH_PLAN_FLAG_DIRECT) != 0;
            const DSL_FETCH_RESOURCE_RECORD &resource = plan.resources;
            if (resource.model > 1 || resource.reserved != 0 ||
                (resource.model == 0 &&
                 (resource.register_bytes_per_thread != 0 ||
                  resource.register_capacity_per_thread != 0 ||
                  resource.threads_per_cta != 0 || resource.thread_limit != 0 ||
                  resource.shared_bytes != 0 || resource.shared_limit_bytes != 0)) ||
                (resource.model == 1 &&
                 (resource.register_bytes_per_thread == 0 ||
                  resource.register_capacity_per_thread == 0 ||
                  resource.threads_per_cta == 0 || resource.thread_limit == 0 ||
                  (direct && resource.shared_bytes != 0) ||
                  (!direct && resource.shared_bytes < plan.buffering_bytes) ||
                  (plan.legality == DSL_OPT_LEGALITY_PROVEN &&
                   (resource.register_bytes_per_thread > resource.register_capacity_per_thread ||
                    resource.threads_per_cta > resource.thread_limit ||
                    resource.shared_bytes > resource.shared_limit_bytes)))))
                return DSL_Fetch_IR_Report(diagnostic, "invalid movement resources", plan.id);
            if (direct && (baseline || plan.engine != DSL_MEMORY_MOVEMENT_DEMAND ||
                plan.stage_count != 1 || plan.buffering_bytes != 0 || plan.prefetch_distance != 0 ||
                plan.barrier_count != 0 || plan.arrival_barrier != DSL_FETCH_BARRIER_NONE ||
                plan.wait_point != DSL_FETCH_WAIT_NONE ||
                (plan.flags & DSL_FETCH_PLAN_FLAG_ASYNC) != 0))
                return DSL_Fetch_IR_Report(diagnostic, "invalid direct plan", plan.id);
            if (site.selected_plan_id == plan.optimization_plan_id)
                selected_found = TRUE;
            /* Reconcile copied per-fetch cost terms with their plan totals;
             * this is internal accounting, not a timing or overlap proof. */
            UINT64 raw = 0;
            UINT64 hidden = 0;
            UINT64 unhidden = 0;
            UINT64 payload[2] = {0, 0};
            for (UINT32 f = 0; f < plan.fetch_count; ++f) {
                if (expected_fetch > ir->fetches.size())
                    return DSL_Fetch_IR_Report
                               (diagnostic, "fetch range overflow", plan.id);
                const DSL_FETCH_RECORD &fetch =
                    ir->fetches[expected_fetch - 1];
                UINT32 fetch_flags = DSL_FETCH_RECORD_FLAG_STAGED |
                                     DSL_FETCH_RECORD_FLAG_ASYNC |
                                     DSL_FETCH_RECORD_FLAG_REQUIRES_BARRIER;
                if (fetch.id != expected_fetch ||
                    fetch.pipeline_plan_id != plan.id ||
                    fetch.operand_ordinal != f || fetch.value_id == 0 ||
                    fetch.descriptor_ty == TY_IDX_ZERO ||
                    fetch.source_tier_kind == DSL_MEMORY_TIER_UNKNOWN ||
                    fetch.destination_tier_kind == DSL_MEMORY_TIER_UNKNOWN ||
                    fetch.engine != plan.engine ||
                    fetch.transaction_bytes == 0 ||
                    fetch.minimum_alignment == 0 ||
                    fetch.bytes_per_stage == 0 ||
                    !(compute_join ? DSL_fetch_costs_unknown(fetch.raw_movement_cost,
                        fetch.hidden_movement_cost, fetch.unhidden_movement_cost) :
                        DSL_fetch_costs_known(fetch.raw_movement_cost,
                        fetch.hidden_movement_cost, fetch.unhidden_movement_cost)) ||
                    fetch.legality != plan.legality ||
                    fetch.rejection_reason != plan.rejection_reason ||
                    (fetch.flags & ~fetch_flags) != 0 ||
                    fetch.reserved != 0 ||
                    (baseline &&
                     (fetch.result_evolution_node_id !=
                          fetch.source_evolution_node_id ||
                      fetch.evolution_edge_id != 0 || fetch.flags != 0)))
                    return DSL_Fetch_IR_Report
                               (diagnostic, "invalid fetch", fetch.id);
                /* Unavailable compute costs stay unavailable, never fabricated
                 * as zero by summing UINT64 sentinels. Ordinary totals reject
                 * overflow before mutation of the local accounting state. */
                if (compute_join) {
                    const BOOL tma = plan.engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC;
                    const UINT32 required = DSL_FETCH_RECORD_FLAG_STAGED |
                        DSL_FETCH_RECORD_FLAG_REQUIRES_BARRIER |
                        (tma ? DSL_FETCH_RECORD_FLAG_ASYNC : 0);
                    if (fetch.flags != required ||
                        fetch.source_tier_kind != DSL_MEMORY_TIER_HBM ||
                        fetch.destination_tier_kind != DSL_MEMORY_TIER_SHARED ||
                        fetch.minimum_alignment != (tma ? 16u : 2u) ||
                        !fetch.source_evolution_node_id || !fetch.result_evolution_node_id ||
                        (tma ? (fetch.bytes_per_stage != 8192 && fetch.bytes_per_stage != 16384) :
                               (fetch.bytes_per_stage != 2048 && fetch.bytes_per_stage != 8192)))
                        return DSL_Fetch_IR_Report(diagnostic, "invalid compute operand", fetch.id);
                    payload[f] = fetch.bytes_per_stage;
                } else {
                    if (fetch.raw_movement_cost >= DSL_TILE_UNKNOWN_U64 - raw ||
                        fetch.hidden_movement_cost >= DSL_TILE_UNKNOWN_U64 - hidden ||
                        fetch.unhidden_movement_cost >= DSL_TILE_UNKNOWN_U64 - unhidden)
                        return DSL_Fetch_IR_Report(diagnostic, "movement cost overflow", fetch.id);
                    raw += fetch.raw_movement_cost;
                    hidden += fetch.hidden_movement_cost;
                    unhidden += fetch.unhidden_movement_cost;
                }
                if (direct && (fetch.destination_tier_kind != DSL_MEMORY_TIER_REGISTER ||
                    fetch.flags != 0 || fetch.evolution_edge_id != 0 ||
                    fetch.source_evolution_node_id != fetch.result_evolution_node_id))
                    return DSL_Fetch_IR_Report(diagnostic, "invalid direct fetch", fetch.id);
                ++expected_fetch;
            }
            /* Payloads are bounded above before this arithmetic. Logical
             * panel/barrier reservations do not certify native padding or RF. */
            if (compute_join) {
                const BOOL tma = plan.engine == DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC;
                const BOOL dynamic = tma &&
                    (payload[0] != 8192 || payload[1] != 8192 || plan.stage_count > 2);
                const BOOL producer = tma && plan.barrier_count == plan.stage_count * 2;
                const UINT32 threads = plan.resources.threads_per_cta;
                const UINT64 overhead = !tma ? 0 : dynamic ? 1024 : plan.barrier_count * 8;
                const UINT32 cooperative_threads = payload[0] == 16384 ?
                    (payload[1] == 16384 ? 512 : 256) : 128;
                if ((!tma && (payload[0] != payload[1] || threads != 128)) ||
                    (producer && (payload[0] != 8192 || payload[1] != 8192 || threads != 160)) ||
                    (tma && !producer && threads != cooperative_threads) ||
                    plan.buffering_bytes != (payload[0] + payload[1]) * plan.stage_count + overhead)
                    return DSL_Fetch_IR_Report(diagnostic, "compute payload reservation mismatch", plan.id);
            }
            if (!compute_join && (plan.raw_movement_cost != raw ||
                plan.hidden_movement_cost != hidden ||
                plan.unhidden_movement_cost != unhidden))
                return DSL_Fetch_IR_Report
                           (diagnostic, "plan cost mismatch", plan.id);
            for (UINT32 s = 0; s < plan.stage_count; ++s) {
                if (expected_stage > ir->stages.size())
                    return DSL_Fetch_IR_Report
                               (diagnostic, "stage range overflow", plan.id);
                const DSL_PIPELINE_STAGE_RECORD &stage =
                    ir->stages[expected_stage - 1];
                if (stage.id != expected_stage ||
                    stage.pipeline_plan_id != plan.id ||
                    stage.ordinal != s || stage.buffer_slot != s ||
                    stage.prefetch_distance != plan.prefetch_distance ||
                    stage.issue_point != plan.issue_point ||
                    stage.arrival_barrier != plan.arrival_barrier ||
                    stage.wait_point != plan.wait_point ||
                    stage.reserved != 0)
                    return DSL_Fetch_IR_Report
                               (diagnostic, "invalid stage", stage.id);
                ++expected_stage;
            }
            ++expected_plan;
        }
        if (!selected_found)
            return DSL_Fetch_IR_Report
                       (diagnostic, "selected plan is absent", site.id);
    }
    if (expected_plan != ir->plans.size() + 1 ||
        expected_fetch != ir->fetches.size() + 1 ||
        expected_stage != ir->stages.size() + 1)
        return DSL_Fetch_IR_Report(diagnostic, "table range mismatch", 0);
    return TRUE;
}

/* Copy the caller's readable, count-sized record arrays into a new owned
 * runtime store for owner_pu_st; nonempty arrays must be nonnull. Return NULL
 * on invalid input or structural verification failure, deleting a rejected
 * copy without changing caller arrays. The caller destroys success; allocation
 * exceptions are not caught. */
DSL_FETCH_PIPELINE_IR *
DSL_fetch_pipeline_ir_create
        (const DSL_FETCH_PIPELINE_IR_CREATE_INFO *info, FILE *diagnostic)
{
    if (info == NULL || info->owner_pu_st == ST_IDX_ZERO ||
        (info->site_count != 0 && info->sites == NULL) ||
        (info->plan_count != 0 && info->plans == NULL) ||
        (info->fetch_count != 0 && info->fetches == NULL) ||
        (info->stage_count != 0 && info->stages == NULL)) {
        DSL_Fetch_IR_Report(diagnostic, "invalid create info", 0);
        return NULL;
    }
    DSL_FETCH_PIPELINE_IR *ir = new DSL_FETCH_PIPELINE_IR;
    ir->owner_pu_st = info->owner_pu_st;
    if (info->site_count != 0)
        ir->sites.assign(info->sites, info->sites + info->site_count);
    if (info->plan_count != 0)
        ir->plans.assign(info->plans, info->plans + info->plan_count);
    if (info->fetch_count != 0)
        ir->fetches.assign(info->fetches, info->fetches + info->fetch_count);
    if (info->stage_count != 0)
        ir->stages.assign(info->stages, info->stages + info->stage_count);
    if (!DSL_fetch_pipeline_ir_verify(ir, diagnostic)) {
        delete ir;
        return NULL;
    }
    return ir;
}

/* Release this caller-owned runtime store and its copied vectors; NULL is
 * safe. Other aliases become invalid; referenced WHIRL, types and plan IDs are
 * not owned or destroyed here. */
void
DSL_fetch_pipeline_ir_destroy (DSL_FETCH_PIPELINE_IR *ir)
{
    delete ir;
}

/* Print stored runtime movement evidence to the borrowed stream; absent
 * resource ledgers stay absent. A nonnull store must have valid structural
 * ranges because nested rows are indexed without re-verification; null stream
 * or store is a no-op. Do not derive limits, validate schedules, select plans
 * or change WHIRL/mapped-image state. */
void
DSL_fetch_pipeline_ir_print (FILE *file, const DSL_FETCH_PIPELINE_IR *ir)
{
    if (file == NULL || ir == NULL)
        return;
    fprintf(file,
            "CommonFetchPlanIR/CommonPipelineIR: owner=0x%x sites=%u "
            "plans=%u fetches=%u stages=%u\n",
            ir->owner_pu_st, (UINT32)ir->sites.size(),
            (UINT32)ir->plans.size(), (UINT32)ir->fetches.size(),
            (UINT32)ir->stages.size());
    for (UINT32 i = 0; i < ir->sites.size(); ++i) {
        const DSL_FETCH_SITE_RECORD &site = ir->sites[i];
        fprintf(file,
                "  fetch-site id=%u node=%u value=%u tile_site=%u "
                "tile_plan=%u plans=%u selected=%u\n",
                site.id, site.semantic_node_id, site.semantic_value_id,
                site.tile_site_id, site.selected_tile_plan_id,
                site.pipeline_plan_count, site.selected_plan_id);
        for (UINT32 j = 0; j < site.pipeline_plan_count; ++j) {
            const DSL_FETCH_PLAN_RECORD &plan =
                ir->plans[site.first_pipeline_plan_id - 1 + j];
            fprintf(file,
                    "    pipeline-plan id=%u engine=%s buffers=%u "
                    "distance=%u issue=%s arrival=%s wait=%s edge=%s "
                    "buffering=%llu/%llu barriers=%u legality=%s "
                    "reason=%s candidate=%u plan=%u\n",
                    plan.id, DSL_memory_movement_name(plan.engine),
                    plan.stage_count, plan.prefetch_distance,
                    DSL_fetch_issue_point_name(plan.issue_point),
                    DSL_fetch_barrier_name(plan.arrival_barrier),
                    DSL_fetch_wait_point_name(plan.wait_point),
                    DSL_tile_edge_policy_name(plan.edge_policy),
                    (unsigned long long)plan.buffering_bytes,
                    (unsigned long long)plan.buffering_capacity_bytes,
                    plan.barrier_count, DSL_opt_legality_name(plan.legality),
                    DSL_opt_rejection_reason_name(plan.rejection_reason),
                    plan.candidate_id, plan.optimization_plan_id);
            if (plan.resources.model != 0)
                fprintf(file,
                    "      resources model=%u register_bytes=%u/%u shared=%llu/%llu threads=%u/%u\n",
                    plan.resources.model, plan.resources.register_bytes_per_thread,
                    plan.resources.register_capacity_per_thread,
                    (unsigned long long)plan.resources.shared_bytes,
                    (unsigned long long)plan.resources.shared_limit_bytes,
                    plan.resources.threads_per_cta, plan.resources.thread_limit);
            for (UINT32 f = 0; f < plan.fetch_count; ++f) {
                const DSL_FETCH_RECORD &fetch =
                    ir->fetches[plan.first_fetch_id - 1 + f];
                fprintf(file,
                        "      fetch id=%u operand=%u value=%u ty=%u "
                        "source=%s destination=%s bytes=%llu transaction=%u "
                        "alignment=%u raw=%llu hidden=%llu unhidden=%llu "
                        "evolution=%u flags=0x%x\n",
                        fetch.id, fetch.operand_ordinal, fetch.value_id,
                        TY_IDX_index(fetch.descriptor_ty),
                        DSL_memory_tier_name(fetch.source_tier_kind),
                        DSL_memory_tier_name(fetch.destination_tier_kind),
                        (unsigned long long)fetch.bytes_per_stage,
                        fetch.transaction_bytes, fetch.minimum_alignment,
                        (unsigned long long)fetch.raw_movement_cost,
                        (unsigned long long)fetch.hidden_movement_cost,
                        (unsigned long long)fetch.unhidden_movement_cost,
                        fetch.result_evolution_node_id, fetch.flags);
            }
            for (UINT32 s = 0; s < plan.stage_count; ++s) {
                const DSL_PIPELINE_STAGE_RECORD &stage =
                    ir->stages[plan.first_stage_id - 1 + s];
                fprintf(file,
                        "      pipeline-stage id=%u ordinal=%u slot=%u "
                        "distance=%u issue=%s arrival=%s wait=%s\n",
                        stage.id, stage.ordinal, stage.buffer_slot,
                        stage.prefetch_distance,
                        DSL_fetch_issue_point_name(stage.issue_point),
                        DSL_fetch_barrier_name(stage.arrival_barrier),
                        DSL_fetch_wait_point_name(stage.wait_point));
            }
        }
    }
}

/* Read the recorded PU symbol identity without consulting or activating a
 * PU; return ST_IDX_ZERO for NULL and leave the runtime store unchanged. */
ST_IDX
DSL_fetch_pipeline_ir_owner (const DSL_FETCH_PIPELINE_IR *ir)
{
    return ir == NULL ? ST_IDX_ZERO : ir->owner_pu_st;
}

/* Read the copied site table size, returning zero for NULL; no
 * verification, ownership transfer or store mutation occurs. */
UINT32
DSL_fetch_pipeline_ir_site_count (const DSL_FETCH_PIPELINE_IR *ir)
{
    return ir == NULL ? 0 : ir->sites.size();
}

/* Read the copied plan table size, returning zero for NULL; no
 * verification, ownership transfer or store mutation occurs. */
UINT32
DSL_fetch_pipeline_ir_plan_count (const DSL_FETCH_PIPELINE_IR *ir)
{
    return ir == NULL ? 0 : ir->plans.size();
}

/* Read the copied fetch table size, returning zero for NULL; no
 * verification, ownership transfer or store mutation occurs. */
UINT32
DSL_fetch_pipeline_ir_fetch_count (const DSL_FETCH_PIPELINE_IR *ir)
{
    return ir == NULL ? 0 : ir->fetches.size();
}

/* Read the copied stage table size, returning zero for NULL; no
 * verification, ownership transfer or store mutation occurs. */
UINT32
DSL_fetch_pipeline_ir_stage_count (const DSL_FETCH_PIPELINE_IR *ir)
{
    return ir == NULL ? 0 : ir->stages.size();
}

/* Copy the site row at one-based table ID id into caller-owned record.
 * Return FALSE for a null store/output, zero ID or out-of-range ID, preserving
 * any supplied output on failure. This lookup does not resolve external IDs. */
BOOL
DSL_fetch_pipeline_ir_get_site
        (const DSL_FETCH_PIPELINE_IR *ir, DSL_FETCH_SITE_ID id,
         DSL_FETCH_SITE_RECORD *record)
{
    if (ir == NULL || record == NULL || id == 0 || id > ir->sites.size())
        return FALSE;
    *record = ir->sites[id - 1];
    return TRUE;
}

/* Copy the plan row at one-based table ID id into caller-owned record.
 * Return FALSE for a null store/output, zero ID or out-of-range ID, preserving
 * any supplied output on failure. This lookup does not resolve external IDs. */
BOOL
DSL_fetch_pipeline_ir_get_plan
        (const DSL_FETCH_PIPELINE_IR *ir, DSL_FETCH_PLAN_ID id,
         DSL_FETCH_PLAN_RECORD *record)
{
    if (ir == NULL || record == NULL || id == 0 || id > ir->plans.size())
        return FALSE;
    *record = ir->plans[id - 1];
    return TRUE;
}

/* Copy the fetch row at one-based table ID id into caller-owned record.
 * Return FALSE for a null store/output, zero ID or out-of-range ID, preserving
 * any supplied output on failure. This lookup does not resolve external IDs. */
BOOL
DSL_fetch_pipeline_ir_get_fetch
        (const DSL_FETCH_PIPELINE_IR *ir, DSL_FETCH_RECORD_ID id,
         DSL_FETCH_RECORD *record)
{
    if (ir == NULL || record == NULL || id == 0 || id > ir->fetches.size())
        return FALSE;
    *record = ir->fetches[id - 1];
    return TRUE;
}

/* Copy the stage row at one-based table ID id into caller-owned record.
 * Return FALSE for a null store/output, zero ID or out-of-range ID, preserving
 * any supplied output on failure. This lookup does not resolve external IDs. */
BOOL
DSL_fetch_pipeline_ir_get_stage
        (const DSL_FETCH_PIPELINE_IR *ir, DSL_PIPELINE_STAGE_ID id,
         DSL_PIPELINE_STAGE_RECORD *record)
{
    if (ir == NULL || record == NULL || id == 0 || id > ir->stages.size())
        return FALSE;
    *record = ir->stages[id - 1];
    return TRUE;
}
