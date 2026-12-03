/*
 * Copyright (C) 2026 Open64 Project
 */

/*
 * Common targ_info/access implementation of immutable AIO-8 descriptions.
 * These are shared planning envelopes, not device discovery, measured
 * performance or profitability policy. No caller PU or WHIRL image is changed.
 * Design:
 * doc/AI-COMPILER-OPTIMIZATION-AIO8-RESIDENCY.md.
 * Public architecture names and quantitative runtime descriptions:
 * doc/AI-COMPILER-HARDWARE-DESCRIPTION-TARGET-SELECTION.md.
 */

#include <string.h>

#include "dsl_memory_hierarchy.h"

/* Stable variant identities and their default ISA. Explicit accelerated
 * admission below still requires bound runtime/toolchain evidence at use.
 * Design: doc/AI-COMPILER-H20-MEMORY-HIERARCHY-IMPLEMENTATION-PLAN-v1.1.md. */
static const DSL_HARDWARE_DEVICE_RECORD DSL_hardware_devices[] = {
    { DSL_HARDWARE_DEVICE_H20_96GB, 1, DSL_HARDWARE_ARCH_SM_90,
      "h20_96gb" },
    { DSL_HARDWARE_DEVICE_H20_141GB, 1, DSL_HARDWARE_ARCH_SM_90,
      "h20_141gb" }
};

/* Exact structural lookup with borrowed names and no caller-output mutation
 * on failure. Do not infer a variant from capacity or an architecture label. */
BOOL DSL_hardware_device_find(const char *name,
    DSL_HARDWARE_DEVICE_RECORD *device)
{
    if (!name || !device) return FALSE;
    for (UINT32 i = 0; i < sizeof(DSL_hardware_devices) /
                            sizeof(DSL_hardware_devices[0]); ++i) {
        if (strcmp(name, DSL_hardware_devices[i].name) == 0) {
            *device = DSL_hardware_devices[i];
            return TRUE;
        }
    }
    return FALSE;
}

/* Validate the whole request before publishing identity data. Admit explicit
 * sm_90a for the H20 96 GB target. The owning phase still verifies resources,
 * toolchain evidence and compute eligibility. */
BOOL DSL_hardware_target_resolve(const char *architecture, const char *device,
    DSL_HARDWARE_TARGET_SELECTION *selection, FILE *diagnostics)
{
    if (!selection) return FALSE;
    DSL_HARDWARE_TARGET_SELECTION resolved;
    memset(&resolved, 0, sizeof(resolved));
    resolved.revision = 1;
    resolved.device.name = "unspecified";
    if (device && !DSL_hardware_device_find(device, &resolved.device)) {
        if (diagnostics) fprintf(diagnostics,
            "DSL_GPU_DEVICE-001: unsupported gpu_device='%s'; "
            "expected h20_96gb or h20_141gb\n", device);
        return FALSE;
    }
    DSL_HARDWARE_DESCRIPTION_RECORD arch;
    const char *name = architecture ? architecture : "sm_90";
    if (!DSL_hardware_description_find_arch(name, &arch)) {
        if (diagnostics) fprintf(diagnostics,
            "DSL_GPU_DEVICE-002: unsupported exact gpu_arch='%s'\n", name);
        return FALSE;
    }
    const BOOL h20_accelerated = resolved.device.device_id == DSL_HARDWARE_DEVICE_H20_96GB &&
                                 arch.arch_id == DSL_HARDWARE_ARCH_SM_90A;
    if (device && arch.arch_id != resolved.device.baseline_arch_id && !h20_accelerated) {
        if (diagnostics) fprintf(diagnostics,
            "DSL_GPU_DEVICE-003: gpu_arch='%s' is not admitted for "
            "gpu_device='%s'; the accelerated pair requires h20_96gb and sm_90a\n",
            name, device);
        return FALSE;
    }
    resolved.arch_id = arch.arch_id;
    resolved.architecture = arch.architecture;
    *selection = resolved;
    return TRUE;
}

/* Independent table rows selected by exact sm_* names. These quantitative
 * values preserve the initial synthetic envelope, NOT NVIDIA specifications.
 * No SKU/clock/measurement is implied; replacing estimates changes revision.
 * Path latency is startup only; byte service is charged by the consumer. */
static const DSL_HARDWARE_DESCRIPTION_RECORD DSL_hardware_descriptions[] = {
    { DSL_HARDWARE_ARCH_SM_90, DSL_TARGET_PROFILE_NVIDIA_HOPPER, 2, 0,
      "sm_90", "sm90_estimated_v2", "reference_cycles", "estimated",
      { 4, 32, 32, 128, 4, 128, 16, 100, 100, 100, 100, 8, 8, 8, 1 },
      {32, 64, 2048, 1024, 65536, 255, 256, 4, 233472, 65536, 128, 1024} },
    { DSL_HARDWARE_ARCH_SM_90A, DSL_TARGET_PROFILE_NVIDIA_HOPPER, 2, 0,
      "sm_90a", "sm90a_estimated_v2", "reference_cycles", "estimated",
      { 4, 32, 32, 128, 4, 128, 16, 100, 100, 100, 100, 8, 8, 8, 1 },
      {32, 64, 2048, 1024, 65536, 255, 256, 4, 233472, 65536, 128, 1024} },
    { DSL_HARDWARE_ARCH_SM_100, DSL_TARGET_PROFILE_NVIDIA_BLACKWELL, 2, 0,
      "sm_100", "sm100_estimated_v2", "reference_cycles", "estimated",
      { 4, 32, 32, 128, 4, 128, 16, 100, 100, 100, 100, 8, 8, 8, 1 },
      {32, 64, 2048, 1024, 65536, 255, 256, 4, 233472, 65536, 128, 1024} },
    { DSL_HARDWARE_ARCH_SM_100A, DSL_TARGET_PROFILE_NVIDIA_BLACKWELL, 2, 0,
      "sm_100a", "sm100a_estimated_v2", "reference_cycles", "estimated",
      { 4, 32, 32, 128, 4, 128, 16, 100, 100, 100, 100, 8, 8, 8, 1 },
      {32, 64, 2048, 1024, 65536, 255, 256, 4, 233472, 65536, 128, 1024} }
};

/* Return a validated copy of one built-in description, preserving caller
 * output on null output, invalid ID or failed structural row validation. Strings
 * remain borrowed static data; the service makes no profitability decision. */
BOOL DSL_hardware_description_get_arch(UINT32 arch_id,
    DSL_HARDWARE_DESCRIPTION_RECORD *description)
{
    if (!description) return FALSE;
    for (UINT32 i = 0; i < sizeof(DSL_hardware_descriptions) / sizeof(DSL_hardware_descriptions[0]); ++i)
        if (DSL_hardware_descriptions[i].arch_id == arch_id &&
            DSL_hardware_performance_valid(DSL_hardware_descriptions[i].performance) &&
            DSL_hardware_resources_valid(DSL_hardware_descriptions[i].resources)) {
            *description = DSL_hardware_descriptions[i];
            return TRUE;
        }
    return FALSE;
}

/* Match the complete option spelling, including architecture suffixes. Never
 * infer support from a numeric prefix or alias a different ISA family. Null
 * arguments, missing key or failed row validation preserve caller output. */
BOOL DSL_hardware_description_find_arch(const char *architecture,
    DSL_HARDWARE_DESCRIPTION_RECORD *description)
{
    if (!architecture || !description) return FALSE;
    for (UINT32 i = 0; i < sizeof(DSL_hardware_descriptions) / sizeof(DSL_hardware_descriptions[0]); ++i)
        if (strcmp(architecture, DSL_hardware_descriptions[i].architecture) == 0)
            return DSL_hardware_description_get_arch(DSL_hardware_descriptions[i].arch_id, description);
    return FALSE;
}

/* Missing scalar-path information is not zero latency or a borrowed GEMM rate.
 * This runtime-only extension preserves every existing description and image. */
BOOL DSL_hardware_scalar_execution_profile_get_arch(UINT32 arch_id,
    DSL_SCALAR_EXECUTION_PROFILE *profile)
{
    DSL_HARDWARE_DESCRIPTION_RECORD hw;
    if (!profile || !DSL_hardware_description_get_arch(arch_id,&hw)) return FALSE;
    DSL_SCALAR_EXECUTION_PROFILE p;
    memset(&p,0,sizeof(p));p.version=1;p.arch_id=arch_id;p.description_revision=hw.revision;p.model_id=1;
    *profile=p;return TRUE;
}

static const char *DSL_target_profile_name_table[] = {
    "unknown", "cpu_baseline", "nvidia_hopper", "nvidia_blackwell"
};

static const char *DSL_memory_tier_name_table[] = {
    "unknown", "system", "pinned_host", "hbm", "l2", "shared",
    "register", "remote"
};

static const char *DSL_memory_scope_name_table[] = {
    "unknown", "system", "device", "sm", "cta", "thread"
};

static const char *DSL_memory_movement_name_table[] = {
    "unknown", "demand", "vector", "async_copy", "tma_like"
};

/*
 * These typed profiles are planning envelopes, not runtime device discovery.
 * PROFILE_ASSUMPTION marks generic assumptions. CAPACITY_EXACT preserves an
 * existing row flag, not a claim that an sm_* key identifies a physical SKU.
 * Capacities remain bounded family envelopes; see the hardware-description
 * design for provenance and device-refinement limits.
 */
static const DSL_MEMORY_TIER_RECORD DSL_cpu_tiers[] = {
    { 1, DSL_MEMORY_TIER_SYSTEM, DSL_MEMORY_SCOPE_SYSTEM,
      DSL_MEMORY_CAPACITY_UNKNOWN, 64, 64, 24,
      DSL_MEMORY_TIER_FLAG_SPILLABLE, 0 },
    { 2, DSL_MEMORY_TIER_L2, DSL_MEMORY_SCOPE_DEVICE,
      1024ULL * 1024ULL, 64, 64, 6,
      DSL_MEMORY_TIER_FLAG_CACHE |
      DSL_MEMORY_TIER_FLAG_PROFILE_ASSUMPTION, 0 },
    { 3, DSL_MEMORY_TIER_REGISTER, DSL_MEMORY_SCOPE_THREAD,
      256, 8, 8, 1,
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED |
      DSL_MEMORY_TIER_FLAG_PROFILE_ASSUMPTION, 0 }
};

static const DSL_MEMORY_TIER_RECORD DSL_hopper_tiers[] = {
    { 1, DSL_MEMORY_TIER_SYSTEM, DSL_MEMORY_SCOPE_SYSTEM,
      DSL_MEMORY_CAPACITY_UNKNOWN, 64, 64, 24,
      DSL_MEMORY_TIER_FLAG_SPILLABLE, 0 },
    { 2, DSL_MEMORY_TIER_PINNED_HOST, DSL_MEMORY_SCOPE_SYSTEM,
      DSL_MEMORY_CAPACITY_UNKNOWN, 64, 64, 18,
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED |
      DSL_MEMORY_TIER_FLAG_SPILLABLE, 0 },
    { 3, DSL_MEMORY_TIER_HBM, DSL_MEMORY_SCOPE_DEVICE,
      80ULL * 1024ULL * 1024ULL * 1024ULL, 256, 256, 10,
      DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT |
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED |
      DSL_MEMORY_TIER_FLAG_SPILLABLE, 0 },
    { 4, DSL_MEMORY_TIER_L2, DSL_MEMORY_SCOPE_DEVICE,
      50ULL * 1024ULL * 1024ULL, 128, 128, 5,
      DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT |
      DSL_MEMORY_TIER_FLAG_CACHE, 0 },
    { 5, DSL_MEMORY_TIER_SHARED, DSL_MEMORY_SCOPE_CTA,
      227ULL * 1024ULL, 256, 16, 2,
      DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT |
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED, 0 },
    { 6, DSL_MEMORY_TIER_REGISTER, DSL_MEMORY_SCOPE_THREAD,
      255ULL * 4ULL, 4, 4, 1,
      DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT |
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED, 0 }
};

static const DSL_MEMORY_TIER_RECORD DSL_blackwell_tiers[] = {
    { 1, DSL_MEMORY_TIER_SYSTEM, DSL_MEMORY_SCOPE_SYSTEM,
      DSL_MEMORY_CAPACITY_UNKNOWN, 64, 64, 24,
      DSL_MEMORY_TIER_FLAG_SPILLABLE, 0 },
    { 2, DSL_MEMORY_TIER_PINNED_HOST, DSL_MEMORY_SCOPE_SYSTEM,
      DSL_MEMORY_CAPACITY_UNKNOWN, 64, 64, 18,
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED |
      DSL_MEMORY_TIER_FLAG_SPILLABLE, 0 },
    { 3, DSL_MEMORY_TIER_HBM, DSL_MEMORY_SCOPE_DEVICE,
      180ULL * 1024ULL * 1024ULL * 1024ULL, 256, 256, 9,
      DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT |
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED |
      DSL_MEMORY_TIER_FLAG_SPILLABLE, 0 },
    { 4, DSL_MEMORY_TIER_L2, DSL_MEMORY_SCOPE_DEVICE,
      126ULL * 1024ULL * 1024ULL, 128, 128, 4,
      DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT |
      DSL_MEMORY_TIER_FLAG_CACHE, 0 },
    { 5, DSL_MEMORY_TIER_SHARED, DSL_MEMORY_SCOPE_CTA,
      227ULL * 1024ULL, 256, 16, 2,
      DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT |
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED, 0 },
    { 6, DSL_MEMORY_TIER_REGISTER, DSL_MEMORY_SCOPE_THREAD,
      255ULL * 4ULL, 4, 4, 1,
      DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT |
      DSL_MEMORY_TIER_FLAG_SOFTWARE_MANAGED, 0 }
};

/*
 * Movement capabilities are conservative planning envelopes. They describe
 * generic engines and resource limits for AIO-10; target lowering still owns
 * instruction selection and must revalidate the selected plan.
 */
static const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD DSL_cpu_movements[] = {
    { 1, DSL_MEMORY_MOVEMENT_DEMAND, DSL_MEMORY_TIER_SYSTEM,
      DSL_MEMORY_TIER_REGISTER, 8, 4, 1, 8,
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 },
    { 2, DSL_MEMORY_MOVEMENT_VECTOR, DSL_MEMORY_TIER_SYSTEM,
      DSL_MEMORY_TIER_REGISTER, 16, 16, 1, 5,
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 }
};

static const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD DSL_hopper_movements[] = {
    { 1, DSL_MEMORY_MOVEMENT_DEMAND, DSL_MEMORY_TIER_HBM,
      DSL_MEMORY_TIER_REGISTER, 4, 4, 1, 10,
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 },
    { 2, DSL_MEMORY_MOVEMENT_VECTOR, DSL_MEMORY_TIER_HBM,
      DSL_MEMORY_TIER_SHARED, 16, 16, 1, 7,
      DSL_MEMORY_MOVEMENT_FLAG_REQUIRES_BARRIER |
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 },
    { 3, DSL_MEMORY_MOVEMENT_ASYNC_COPY, DSL_MEMORY_TIER_HBM,
      DSL_MEMORY_TIER_SHARED, 16, 16, 4, 6,
      DSL_MEMORY_MOVEMENT_FLAG_ASYNC |
      DSL_MEMORY_MOVEMENT_FLAG_REQUIRES_BARRIER |
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 },
    { 4, DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC,
      DSL_MEMORY_TIER_HBM, DSL_MEMORY_TIER_SHARED, 128, 16, 3, 4,
      DSL_MEMORY_MOVEMENT_FLAG_ASYNC |
      DSL_MEMORY_MOVEMENT_FLAG_REQUIRES_BARRIER |
      DSL_MEMORY_MOVEMENT_FLAG_MULTIDIMENSIONAL |
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 }
};

static const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD DSL_blackwell_movements[] = {
    { 1, DSL_MEMORY_MOVEMENT_DEMAND, DSL_MEMORY_TIER_HBM,
      DSL_MEMORY_TIER_REGISTER, 4, 4, 1, 9,
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 },
    { 2, DSL_MEMORY_MOVEMENT_VECTOR, DSL_MEMORY_TIER_HBM,
      DSL_MEMORY_TIER_SHARED, 32, 16, 1, 6,
      DSL_MEMORY_MOVEMENT_FLAG_REQUIRES_BARRIER |
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 },
    { 3, DSL_MEMORY_MOVEMENT_ASYNC_COPY, DSL_MEMORY_TIER_HBM,
      DSL_MEMORY_TIER_SHARED, 32, 16, 4, 5,
      DSL_MEMORY_MOVEMENT_FLAG_ASYNC |
      DSL_MEMORY_MOVEMENT_FLAG_REQUIRES_BARRIER |
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 },
    { 4, DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC,
      DSL_MEMORY_TIER_HBM, DSL_MEMORY_TIER_SHARED, 256, 16, 4, 3,
      DSL_MEMORY_MOVEMENT_FLAG_ASYNC |
      DSL_MEMORY_MOVEMENT_FLAG_REQUIRES_BARRIER |
      DSL_MEMORY_MOVEMENT_FLAG_MULTIDIMENSIONAL |
      DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION, 0 }
};

/* Borrow one immutable family tier array and copy its count to non-null
 * outputs. Unknown family or missing output returns FALSE without changing
 * either output; the callee retains storage ownership. */
static BOOL
DSL_Memory_Hierarchy_Rows
        (UINT32 profile_id, const DSL_MEMORY_TIER_RECORD **rows,
         UINT32 *count)
{
    if (rows == NULL || count == NULL)
        return FALSE;
    switch (profile_id) {
    case DSL_TARGET_PROFILE_CPU_BASELINE:
        *rows = DSL_cpu_tiers;
        *count = sizeof(DSL_cpu_tiers) / sizeof(DSL_cpu_tiers[0]);
        return TRUE;
    case DSL_TARGET_PROFILE_NVIDIA_HOPPER:
        *rows = DSL_hopper_tiers;
        *count = sizeof(DSL_hopper_tiers) / sizeof(DSL_hopper_tiers[0]);
        return TRUE;
    case DSL_TARGET_PROFILE_NVIDIA_BLACKWELL:
        *rows = DSL_blackwell_tiers;
        *count = sizeof(DSL_blackwell_tiers) /
                 sizeof(DSL_blackwell_tiers[0]);
        return TRUE;
    default:
        return FALSE;
    }
}

/* Borrow one immutable family movement array and copy its count to non-null
 * outputs. Unknown family or missing output returns FALSE without changing
 * either output; this helper performs no engine selection. */
static BOOL
DSL_Memory_Hierarchy_Movement_Rows
        (UINT32 profile_id,
         const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD **rows,
         UINT32 *count)
{
    if (rows == NULL || count == NULL)
        return FALSE;
    switch (profile_id) {
    case DSL_TARGET_PROFILE_CPU_BASELINE:
        *rows = DSL_cpu_movements;
        *count = sizeof(DSL_cpu_movements) / sizeof(DSL_cpu_movements[0]);
        return TRUE;
    case DSL_TARGET_PROFILE_NVIDIA_HOPPER:
        *rows = DSL_hopper_movements;
        *count = sizeof(DSL_hopper_movements) /
                 sizeof(DSL_hopper_movements[0]);
        return TRUE;
    case DSL_TARGET_PROFILE_NVIDIA_BLACKWELL:
        *rows = DSL_blackwell_movements;
        *count = sizeof(DSL_blackwell_movements) /
                 sizeof(DSL_blackwell_movements[0]);
        return TRUE;
    default:
        return FALSE;
    }
}

/* Return a borrowed static family label, or "unknown" for an out-of-range
 * value. The label neither validates a device nor changes a description. */
const char *
DSL_target_profile_name (UINT32 profile_id)
{
    return profile_id < sizeof(DSL_target_profile_name_table) /
                            sizeof(DSL_target_profile_name_table[0]) ?
           DSL_target_profile_name_table[profile_id] : "unknown";
}

/* Return the borrowed static tier-kind label, or "unknown" outside the
 * vocabulary. This read-only spelling query performs no tier lookup. */
const char *
DSL_memory_tier_name (UINT32 kind)
{
    return kind < sizeof(DSL_memory_tier_name_table) /
                      sizeof(DSL_memory_tier_name_table[0]) ?
           DSL_memory_tier_name_table[kind] : "unknown";
}

/* Return a borrowed static allocation-scope label, or "unknown" outside the
 * vocabulary; spelling confers no allocation or ownership rights. */
const char *
DSL_memory_scope_name (UINT32 scope)
{
    return scope < sizeof(DSL_memory_scope_name_table) /
                       sizeof(DSL_memory_scope_name_table[0]) ?
           DSL_memory_scope_name_table[scope] : "unknown";
}

/* Return the borrowed static engine label, or "unknown" outside the
 * vocabulary. Naming an engine does not certify its executable
 * implementation. */
const char *
DSL_memory_movement_name (UINT32 engine)
{
    return engine < sizeof(DSL_memory_movement_name_table) /
                        sizeof(DSL_memory_movement_name_table[0]) ?
           DSL_memory_movement_name_table[engine] : "unknown";
}

/* Copy a recognized family ID, borrowed static name and tier count to caller
 * storage; zero the successful output's remaining fields. Null output or
 * unknown profile returns FALSE without mutation or target inference. */
BOOL
DSL_memory_hierarchy_get_profile
        (UINT32 profile_id, DSL_MEMORY_HIERARCHY_PROFILE *profile)
{
    const DSL_MEMORY_TIER_RECORD *rows;
    UINT32 count;
    if (profile == NULL ||
        !DSL_Memory_Hierarchy_Rows(profile_id, &rows, &count))
        return FALSE;
    memset(profile, 0, sizeof(*profile));
    profile->id = profile_id;
    profile->name = DSL_target_profile_name(profile_id);
    profile->tier_count = count;
    return TRUE;
}

/* Copy one immutable tier selected by a one-based ID within the exact
 * family. Null output, zero/out-of-range ID or unknown family preserves
 * caller output and returns FALSE; capacity unknown remains explicit. */
BOOL
DSL_memory_hierarchy_get_tier
        (UINT32 profile_id, DSL_MEMORY_TIER_ID tier_id,
         DSL_MEMORY_TIER_RECORD *tier)
{
    const DSL_MEMORY_TIER_RECORD *rows;
    UINT32 count;
    if (tier == NULL || tier_id == 0 ||
        !DSL_Memory_Hierarchy_Rows(profile_id, &rows, &count) ||
        tier_id > count)
        return FALSE;
    *tier = rows[tier_id - 1];
    return TRUE;
}

/* Copy the built-in 32-bank, four-byte, 32-lane model for Hopper or
 * Blackwell. CPU, unknown profile or null output returns FALSE without
 * changing caller storage; no runtime measurement or bank-cost choice. */
BOOL
DSL_memory_hierarchy_shared_bank_model
        (UINT32 profile_id, DSL_SHARED_BANK_MODEL_RECORD *model)
{
    if (model == NULL ||
        (profile_id != DSL_TARGET_PROFILE_NVIDIA_HOPPER &&
         profile_id != DSL_TARGET_PROFILE_NVIDIA_BLACKWELL))
        return FALSE;
    model->bank_count = 32;
    model->word_bytes = 4;
    model->warp_lanes = 32;
    return TRUE;
}

/* Copy the first tier of the requested kind in the exact built-in family.
 * Null output, unknown family or absent kind returns FALSE without changing
 * caller storage; no nearest-tier fallback or allocation. */
BOOL
DSL_memory_hierarchy_find_tier
        (UINT32 profile_id, UINT32 kind, DSL_MEMORY_TIER_RECORD *tier)
{
    const DSL_MEMORY_TIER_RECORD *rows;
    UINT32 count;
    if (tier == NULL ||
        !DSL_Memory_Hierarchy_Rows(profile_id, &rows, &count))
        return FALSE;
    for (UINT32 i = 0; i < count; ++i) {
        if (rows[i].kind == kind) {
            *tier = rows[i];
            return TRUE;
        }
    }
    return FALSE;
}

/* Return the built-in family movement-row count, or zero for an unknown
 * profile. This read-only query does not probe devices or select an engine. */
UINT32
DSL_memory_hierarchy_movement_count (UINT32 profile_id)
{
    const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD *rows;
    UINT32 count;
    return DSL_Memory_Hierarchy_Movement_Rows(profile_id, &rows, &count) ?
           count : 0;
}

/* Copy a one-based movement capability from the exact family inventory. Null
 * output, invalid ID or unknown profile returns FALSE without changing
 * caller storage; the row is not lowering permission. */
BOOL
DSL_memory_hierarchy_get_movement
        (UINT32 profile_id, DSL_MEMORY_MOVEMENT_CAPABILITY_ID id,
         DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD *record)
{
    const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD *rows;
    UINT32 count;
    if (record == NULL || id == 0 ||
        !DSL_Memory_Hierarchy_Movement_Rows(profile_id, &rows, &count) ||
        id > count)
        return FALSE;
    *record = rows[id - 1];
    return TRUE;
}

/* Copy the first capability matching the engine in the exact family. Missing
 * engine/profile or null output returns FALSE and preserves output; success
 * does not prove instruction or synchronization legality. */
BOOL
DSL_memory_hierarchy_find_movement
        (UINT32 profile_id, UINT32 engine,
         DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD *record)
{
    const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD *rows;
    UINT32 count;
    if (record == NULL ||
        !DSL_Memory_Hierarchy_Movement_Rows(profile_id, &rows, &count))
        return FALSE;
    for (UINT32 i = 0; i < count; ++i) {
        if (rows[i].engine == engine) {
            *record = rows[i];
            return TRUE;
        }
    }
    return FALSE;
}

/* Check immutable tier IDs/kinds/scopes, required allocation fields and
 * uniqueness, then movement IDs/fields/flags and endpoint-tier existence.
 * Return FALSE without repair on rejection; tier failures may diagnose to
 * the borrowed stream, while some movement failures return FALSE silently. */
BOOL
DSL_memory_hierarchy_validate (UINT32 profile_id, FILE *diagnostic)
{
    const DSL_MEMORY_TIER_RECORD *rows;
    UINT32 count;
    if (!DSL_Memory_Hierarchy_Rows(profile_id, &rows, &count)) {
        if (diagnostic != NULL)
            fprintf(diagnostic,
                    "DSL memory hierarchy error: unknown profile id=%u\n",
                    profile_id);
        return FALSE;
    }
    /* Check table structure, not physical device capacity or SKU identity. */
    for (UINT32 i = 0; i < count; ++i) {
        const DSL_MEMORY_TIER_RECORD &tier = rows[i];
        if (tier.id != i + 1 || tier.kind == DSL_MEMORY_TIER_UNKNOWN ||
            tier.kind > DSL_MEMORY_TIER_REMOTE ||
            tier.scope == DSL_MEMORY_SCOPE_UNKNOWN ||
            tier.scope > DSL_MEMORY_SCOPE_THREAD ||
            tier.allocation_granularity == 0 ||
            tier.minimum_alignment == 0 || tier.latency_class == 0 ||
            tier.reserved != 0 ||
            ((tier.flags & DSL_MEMORY_TIER_FLAG_CAPACITY_EXACT) != 0 &&
             tier.capacity_bytes == DSL_MEMORY_CAPACITY_UNKNOWN)) {
            if (diagnostic != NULL)
                fprintf(diagnostic,
                        "DSL memory hierarchy error: invalid tier id=%u\n",
                        tier.id);
            return FALSE;
        }
        for (UINT32 j = 0; j < i; ++j) {
            if (rows[j].kind == tier.kind) {
                if (diagnostic != NULL)
                    fprintf(diagnostic,
                            "DSL memory hierarchy error: duplicate tier "
                            "kind=%u\n", tier.kind);
                return FALSE;
            }
        }
    }
    /* Movement endpoints must join the same immutable family's tier table. */
    const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD *movements;
    UINT32 movement_count;
    if (!DSL_Memory_Hierarchy_Movement_Rows
             (profile_id, &movements, &movement_count))
        return FALSE;
    for (UINT32 i = 0; i < movement_count; ++i) {
        const DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD &movement = movements[i];
        DSL_MEMORY_TIER_RECORD source_tier;
        DSL_MEMORY_TIER_RECORD destination_tier;
        if (movement.id != i + 1 ||
            movement.engine == DSL_MEMORY_MOVEMENT_UNKNOWN ||
            movement.engine >
                DSL_MEMORY_MOVEMENT_MULTIDIMENSIONAL_ASYNC ||
            movement.source_tier_kind == DSL_MEMORY_TIER_UNKNOWN ||
            movement.destination_tier_kind == DSL_MEMORY_TIER_UNKNOWN ||
            movement.transaction_bytes == 0 ||
            movement.minimum_alignment == 0 ||
            movement.maximum_stages == 0 || movement.latency_class == 0 ||
            (movement.flags &
             ~(DSL_MEMORY_MOVEMENT_FLAG_ASYNC |
               DSL_MEMORY_MOVEMENT_FLAG_REQUIRES_BARRIER |
               DSL_MEMORY_MOVEMENT_FLAG_MULTIDIMENSIONAL |
               DSL_MEMORY_MOVEMENT_FLAG_PROFILE_ASSUMPTION)) != 0 ||
            movement.reserved != 0 ||
            !DSL_memory_hierarchy_find_tier
                 (profile_id, movement.source_tier_kind, &source_tier) ||
            !DSL_memory_hierarchy_find_tier
                 (profile_id, movement.destination_tier_kind,
                  &destination_tier))
            return FALSE;
        for (UINT32 j = 0; j < i; ++j) {
            if (movements[j].engine == movement.engine)
                return FALSE;
        }
    }
    return TRUE;
}

/* Print the recognized family's tiers and movements to a borrowed stream,
 * spelling unknown capacity explicitly. Null stream or unknown family emits
 * nothing. Output is sequential, not atomic; no I/O status is returned. */
void
DSL_memory_hierarchy_print (FILE *file, UINT32 profile_id)
{
    DSL_MEMORY_HIERARCHY_PROFILE profile;
    if (file == NULL ||
        !DSL_memory_hierarchy_get_profile(profile_id, &profile))
        return;
    fprintf(file, "MemoryHierarchyDescriptorIR: profile=%u name=%s "
                  "tiers=%u\n", profile.id, profile.name,
            profile.tier_count);
    for (UINT32 i = 1; i <= profile.tier_count; ++i) {
        DSL_MEMORY_TIER_RECORD tier;
        if (!DSL_memory_hierarchy_get_tier(profile_id, i, &tier))
            return;
        fprintf(file, "  tier[%u] kind=%s scope=%s capacity=", tier.id,
                DSL_memory_tier_name(tier.kind),
                DSL_memory_scope_name(tier.scope));
        if (tier.capacity_bytes == DSL_MEMORY_CAPACITY_UNKNOWN)
            fprintf(file, "<unknown>");
        else
            fprintf(file, "%llu", (unsigned long long)tier.capacity_bytes);
        fprintf(file, " granularity=%llu alignment=%u latency_class=%u "
                      "flags=0x%x\n",
                (unsigned long long)tier.allocation_granularity,
                tier.minimum_alignment, tier.latency_class, tier.flags);
    }
    UINT32 movement_count =
        DSL_memory_hierarchy_movement_count(profile_id);
    for (UINT32 i = 1; i <= movement_count; ++i) {
        DSL_MEMORY_MOVEMENT_CAPABILITY_RECORD movement;
        if (!DSL_memory_hierarchy_get_movement
                 (profile_id, i, &movement))
            return;
        fprintf(file,
                "  movement[%u] engine=%s source=%s destination=%s "
                "transaction=%u alignment=%u stages=%u latency_class=%u "
                "flags=0x%x\n",
                movement.id, DSL_memory_movement_name(movement.engine),
                DSL_memory_tier_name(movement.source_tier_kind),
                DSL_memory_tier_name(movement.destination_tier_kind),
                movement.transaction_bytes, movement.minimum_alignment,
                movement.maximum_stages, movement.latency_class,
                movement.flags);
    }
}
