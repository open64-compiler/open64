/* Copyright (C) 2026 Open64 Project */

/* Compare legacy rows only after independent same-PU executable derivation.
 * The legacy store is a read-only oracle, never an analysis seed or permission.
 * No persistent data, producer, scope or executable WHIRL is changed.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-B.md. */
#include "dsl_executable_interface.h"
#include <algorithm>
#include <vector>
#include "mempool_allocator.h"
#include "dsl_region.h"
#include "../../common/ir_image/dsl_region_store_internal.h"
#include "symtab.h"
#include "wn.h"

typedef std::vector<DSL_REGION_INTERFACE_RECORD,
    mempool_allocator<DSL_REGION_INTERFACE_RECORD> > DSL_IF_LEGACY_ROWS;

/* Preserve legacy source ordinals, including nonzero result ordinals. */
static bool
DSL_if_legacy_ordinal(const DSL_REGION_INTERFACE_RECORD &left,
                      const DSL_REGION_INTERFACE_RECORD &right)
{
    return left.ordinal < right.ordinal;
}

/* Report comparison failure without changing executable IR or legacy rows. */
static DSL_INTERFACE_STATUS
DSL_if_legacy_error(FILE *diagnostic, DSL_INTERFACE_STATUS status, const char *reason)
{
    if (diagnostic != NULL)
        fprintf(diagnostic, "DSL-INTERFACE-COMPARE: %s\n", reason);
    return status;
}

/* Require ordered one-to-one agreement after derivation, not a last-STID
 * heuristic. A result ordinal is ordered but deliberately not forced to zero. */
static BOOL
DSL_if_legacy_equal(DSL_IF_LEGACY_ROWS &rows, const DSL_INTERFACE_FACT *facts,
                     UINT32 count, BOOL inputs)
{
    if (rows.size() != count)
        return FALSE;
    std::sort(rows.begin(), rows.end(), DSL_if_legacy_ordinal);
    for (UINT32 i = 0; i < count; ++i) {
        if ((i != 0 && rows[i - 1].ordinal == rows[i].ordinal) ||
            (inputs && rows[i].ordinal != i) || rows[i].st != facts[i].st ||
            ST_type(St_Table[rows[i].st]) != facts[i].ty)
            return FALSE;
        for (UINT32 j = 0; j < i; ++j)
            if (rows[j].st == rows[i].st)
                return FALSE;
    }
    return TRUE;
}

/* A callable interface can have a different execution first-use order. Accept
 * it only by the independent physical input-formal ordinal and exact identity,
 * never by an old declaration's count or preferred order alone. */
static BOOL
DSL_if_legacy_formals(DSL_IF_LEGACY_ROWS &rows, const DSL_INTERFACE_FACT *facts,
                       UINT32 count)
{
    if (rows.size() != count)
        return FALSE;
    for (UINT32 i = 0; i < count; ++i) {
        if (rows[i].ordinal != i)
            return FALSE;
        UINT32 matches = 0;
        for (UINT32 j = 0; j < count; ++j)
            if ((facts[j].flags & DSL_INTERFACE_FORMAL_INPUT) != 0 &&
                facts[j].source_ordinal == i && facts[j].st == rows[i].st &&
                facts[j].ty == ST_type(St_Table[rows[i].st]))
                ++matches;
        if (matches != 1)
            return FALSE;
    }
    return TRUE;
}

/* Compute first; only the comparison phase can see legacy store records.
 * Caller-owned facts survive a row mismatch to make omissions reviewable. */
DSL_INTERFACE_STATUS
DSL_executable_interface_compare_legacy(PU_Info *pu, const WN *region,
    MEM_POOL *pool, UINT32 node_limit, DSL_EXECUTABLE_INTERFACE *result, FILE *diagnostic)
{
    if (region == NULL || WN_operator(region) != OPR_REGION || result == NULL)
        return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_INVALID, "missing legacy REGION request");
    DSL_EXECUTABLE_INTERFACE derived;
    DSL_INTERFACE_STATUS status = DSL_executable_interface_derive
        (pu, WN_region_body(region), pool, node_limit, &derived, diagnostic);
    if (status != DSL_INTERFACE_OK)
        return status;
    *result = derived;
    DSL_REGION_STORE *store = DSL_Region_Find_Store(pu);
    if (store == NULL)
        return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_INVALID, "no legacy store for this PU");
    UINT32 region_id = 0;
    for (UINT32 i = 0; i < store->regions.size(); ++i) {
        if (store->regions[i]->wn != region)
            continue;
        if (region_id != 0)
            return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_INVALID, "duplicate legacy region identity");
        region_id = store->regions[i]->image.region_id;
    }
    if (region_id == 0)
        return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_INVALID, "legacy REGION not registered to this PU");
    DSL_IF_LEGACY_ROWS inputs(pool), results(pool);
    for (UINT32 i = 0; i < store->interfaces.size(); ++i) {
        const DSL_REGION_INTERFACE_RECORD &row = store->interfaces[i];
        if (row.region_id != region_id)
            continue;
        if (ST_IDX_level(row.st) != CURRENT_SYMTAB || ST_IDX_index(row.st) == 0 ||
            ST_IDX_index(row.st) >= ST_Table_Size(CURRENT_SYMTAB) ||
            ST_class(St_Table[row.st]) != CLASS_VAR || row.reserved != 0 || row.roles == 0 ||
            (row.roles & ~(DSL_REGION_VALUE_INPUT | DSL_REGION_VALUE_OUTPUT |
                           DSL_REGION_VALUE_INOUT | DSL_REGION_VALUE_RESULT)) != 0)
            return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_INVALID, "invalid legacy role/symbol row");
        if (row.flags != 0)
            return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_UNSUPPORTED,
                "legacy state/ownership flags need independent authority proof");
        if (row.roles & (DSL_REGION_VALUE_INPUT | DSL_REGION_VALUE_INOUT))
            inputs.push_back(row);
        if (row.roles & (DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_INOUT))
            results.push_back(row);
        else if (row.roles & DSL_REGION_VALUE_RESULT)
            return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_INVALID, "result row lacks output role");
    }
    if (!DSL_if_legacy_equal(inputs, derived.inputs, derived.input_count, TRUE) &&
        !DSL_if_legacy_formals(inputs, derived.inputs, derived.input_count))
        return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_MISMATCH, "legacy inputs differ from executable first uses");
    if (!DSL_if_legacy_equal(results, derived.results, derived.result_count, FALSE))
        return DSL_if_legacy_error(diagnostic, DSL_INTERFACE_MISMATCH, "legacy results omit or disagree with executable escapes");
    return DSL_INTERFACE_OK;
}
