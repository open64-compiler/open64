/* Copyright (C) 2026 Open64 Project */

/* VHO mandatory profile dispatch and lifetime checks, independent of optional
 * pattern discovery. Reuse native declaration validation and same-PU facts;
 * refuse missing domain/alias/state proofs rather than lowering unchecked
 * obligations. No persistent records, legacy ownership or producer changes.
 * Designs: doc/AI-COMPILER-DSL-REGION-DRR1-C.md and
 * doc/AI-COMPILER-DSL-REGION-DRR1-D.md. */
#include "dsl_entry_admission.h"
#include "dsl_cache_access.h"
#include <set>
#include <vector>
#include "cxx_memory.h"
#include "mempool_allocator.h"
#include "wn.h"
#include "wn_pragmas.h"
#include "symtab.h"

typedef std::vector<const WN *, mempool_allocator<const WN *> > VHO_DSL_ENTRY_NODES;
typedef std::set<const WN *, std::less<const WN *>,
                mempool_allocator<const WN *> > VHO_DSL_ENTRY_SEEN;

/* Bound malformed/shared trees without recursively following a cycle. */
static const UINT32 VHO_DSL_ENTRY_NODE_LIMIT = 1000000;

/* Release diagnostics are stable subsystem failures, not optimizer fallbacks. */
static DSL_INTERFACE_STATUS
VHO_DSL_entry_refuse(FILE *diagnostic, DSL_INTERFACE_STATUS status,
                     const char *reason)
{
    if (diagnostic != NULL)
        fprintf(diagnostic, "DRR1C-ENTRY: status=%u %s\n", (UINT32)status, reason);
    return status;
}

/* Check the driver's live ownership before dereferencing selected locals. */
static BOOL
VHO_DSL_entry_owner(PU_Info *pu)
{
    if (pu == NULL || CURRENT_SYMTAB <= GLOBAL_SYMTAB ||
        PU_Info_state(pu, WT_TREE) != Subsect_InMem ||
        PU_Info_state(pu, WT_SYMTAB) != Subsect_InMem ||
        PU_Info_tree_ptr(pu) == NULL ||
        WN_operator(PU_Info_tree_ptr(pu)) != OPR_FUNC_ENTRY ||
        WN_kid_count(PU_Info_tree_ptr(pu)) < 3)
        return FALSE;
    ST_IDX owner = PU_Info_proc_sym(pu);
    if (ST_IDX_level(owner) != GLOBAL_SYMTAB || ST_IDX_index(owner) == 0 ||
        ST_IDX_index(owner) >= ST_Table_Size(GLOBAL_SYMTAB) ||
        ST_class(St_Table[owner]) != CLASS_FUNC || ST_pu(St_Table[owner]) == 0 ||
        ST_pu(St_Table[owner]) >= PU_Table_Size())
        return FALSE;
    return Current_PU_Info == pu && Current_pu == &PU_Info_pu(pu) &&
        CURRENT_SYMTAB == PU_lexical_level(PU_Info_pu(pu)) &&
        Current_Map_Tab != NULL && Current_Map_Tab == PU_Info_maptab(pu) &&
        WN_st_idx(PU_Info_tree_ptr(pu)) == owner &&
        Scope_tab[CURRENT_SYMTAB].st != NULL &&
        ST_st_idx(Scope_tab[CURRENT_SYMTAB].st) == owner;
}

/* Enqueue one physical node once; strict WHIRL trees cannot share kids. */
static BOOL
VHO_DSL_entry_enqueue(const WN *wn, VHO_DSL_ENTRY_NODES &nodes,
                       VHO_DSL_ENTRY_SEEN &seen)
{
    if (wn == NULL)
        return TRUE;
    if (seen.size() >= VHO_DSL_ENTRY_NODE_LIMIT || !seen.insert(wn).second)
        return FALSE;
    nodes.push_back(wn);
    return TRUE;
}

/* Count directives anywhere, including misplaced ones, before calling the
 * recursive structural validator. Comments and their text have no authority.
 * Local containers die before their owning scratch pool is popped. */
static DSL_INTERFACE_STATUS
VHO_DSL_entry_scan(const WN *tree, UINT32 *count, FILE *diagnostic)
{
    PU_INFO_STORAGE storage("DRR1-C physical scan");
    if (tree == NULL || !storage.Begin())
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_INVALID, "missing tree or scratch pool");
    VHO_DSL_ENTRY_NODES nodes(storage.Pool());
    VHO_DSL_ENTRY_SEEN seen(std::less<const WN *>(), storage.Pool());
    UINT32 found = 0;
    VHO_DSL_entry_enqueue(tree, nodes, seen);
    while (!nodes.empty()) {
        const WN *wn = nodes.back(); nodes.pop_back();
        OPERATOR opr = WN_operator(wn);
        if (opr == OPR_PRAGMA || opr == OPR_XPRAGMA) {
            INT32 id = WN_pragma(wn);
            if (id < 0 || id >= MAX_WN_PRAGMA)
                return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_INVALID, "unknown pragma ID");
            if (id >= WN_PRAGMA_DSL_ENTRY_PROFILE && id <= WN_PRAGMA_DSL_CACHE_GRANT)
                ++found;
        }
        if (opr == OPR_BLOCK) {
            for (const WN *stmt = WN_first(wn); stmt != NULL; stmt = WN_next(stmt))
                if (!VHO_DSL_entry_enqueue(stmt, nodes, seen))
                    return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_UNSUPPORTED,
                        "shared/cyclic physical tree or node budget exhausted");
        } else {
            for (INT32 kid = 0; kid < WN_kid_count(wn); ++kid)
                if (!VHO_DSL_entry_enqueue(WN_kid(wn, kid), nodes, seen))
                    return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_UNSUPPORTED,
                        "shared/cyclic physical tree or node budget exhausted");
        }
    }
    *count = found;
    return DSL_INTERFACE_OK;
}

/* Read already structurally verified scalar declarations by native ID. */
static const WN *
VHO_DSL_entry_directive(const WN *entry, INT32 id, ST_IDX symbol = ST_IDX_ZERO)
{
    for (const WN *wn = WN_first(WN_func_pragmas(entry)); wn != NULL; wn = WN_next(wn))
        if ((WN_operator(wn) == OPR_PRAGMA || WN_operator(wn) == OPR_XPRAGMA) &&
            WN_pragma(wn) == id && (symbol == ST_IDX_ZERO || WN_st_idx(wn) == symbol))
            return wn;
    return NULL;
}

/* Copy validated native bindings, ordered by direction-local ordinal. These
 * are obligations only; the fresh executable query never reads this array. */
static VHO_DSL_ENTRY_ROLE_BINDING *
VHO_DSL_entry_bindings(const WN *entry, BOOL results, MEM_POOL *pool, UINT32 *count)
{
    INT32 id = results ? WN_PRAGMA_DSL_ENTRY_RESULT : WN_PRAGMA_DSL_ENTRY_INPUT;
    INT32 value_id = results ? WN_PRAGMA_DSL_ENTRY_RESULT_VALUE : WN_PRAGMA_DSL_ENTRY_INPUT_VALUE;
    UINT32 size = 0;
    for (const WN *wn = WN_first(WN_func_pragmas(entry)); wn != NULL; wn = WN_next(wn))
        if (WN_operator(wn) == OPR_PRAGMA && WN_pragma(wn) == id)
            ++size;
    VHO_DSL_ENTRY_ROLE_BINDING *bindings = size == 0 ? NULL :
        TYPE_MEM_POOL_ALLOC_N(VHO_DSL_ENTRY_ROLE_BINDING, pool, size);
    for (const WN *wn = WN_first(WN_func_pragmas(entry)); wn != NULL; wn = WN_next(wn)) {
        if (WN_operator(wn) != OPR_PRAGMA || WN_pragma(wn) != id)
            continue;
        const WN *reference = VHO_DSL_entry_directive(entry, value_id, WN_st_idx(wn));
        Is_True(reference != NULL, ("DRR1-C: validated entry lost its paired value"));
        VHO_DSL_ENTRY_ROLE_BINDING &copy = bindings[WN_pragma_arg1(wn)];
        copy.binding.symbol = WN_st_idx(wn);
        copy.binding.value = WN_st_idx(WN_kid0(reference));
        copy.binding.ordinal = WN_pragma_arg1(wn);
        copy.binding.role = (DSL_ENTRY_ROLE)WN_pragma_arg2(wn);
        copy.ty = WN_ty(WN_kid0(reference));
    }
    *count = size;
    return bindings;
}

/* Compare obligations, not tree addresses/counts. Substitution needs a real
 * semantic correspondence; an equally shaped but different value is no proof. */
static BOOL
VHO_DSL_entry_same(const VHO_DSL_ENTRY_ROLE_BINDING *before, UINT32 before_count,
                   const VHO_DSL_ENTRY_ROLE_BINDING *after, UINT32 after_count)
{
    if (before_count != after_count)
        return FALSE;
    for (UINT32 i = 0; i < before_count; ++i)
        if (before[i].binding.symbol != after[i].binding.symbol ||
            before[i].binding.value != after[i].binding.value ||
            before[i].binding.ordinal != after[i].binding.ordinal ||
            before[i].binding.role != after[i].binding.role || before[i].ty != after[i].ty)
            return FALSE;
    return TRUE;
}

/* Check required role cardinalities without inferring intent from shapes or
 * names. Decode state/value authorization remains a separate proof gate. */
static BOOL
VHO_DSL_entry_roles(UINT32 profile, INT32 layers,
                    const VHO_DSL_ENTRY_ROLE_BINDING *inputs, UINT32 input_count,
                    const VHO_DSL_ENTRY_ROLE_BINDING *results, UINT32 result_count)
{
    BOOL decode = profile == DSL_ENTRY_PROFILE_DECODE || profile == DSL_ENTRY_PROFILE_DECODE_CALLEE;
    BOOL callee = profile == DSL_ENTRY_PROFILE_PREFILL_CALLEE || profile == DSL_ENTRY_PROFILE_DECODE_CALLEE;
    UINT64 semantic_inputs = decode ? 2ULL + 2ULL * layers : 1;
    UINT64 semantic_results = decode ? 1ULL + 2ULL * layers : 1;
    if (input_count < semantic_inputs || result_count != semantic_results ||
        inputs[0].binding.role != (callee ? DSL_ENTRY_ROLE_ACTIVATION : DSL_ENTRY_ROLE_TOKENS) ||
        results[0].binding.role != (callee ? DSL_ENTRY_ROLE_ACTIVATION : DSL_ENTRY_ROLE_LOGITS))
        return FALSE;
    for (UINT32 i = 1; i < input_count; ++i) {
        DSL_ENTRY_ROLE role = i >= semantic_inputs ? DSL_ENTRY_ROLE_PARAMETER :
            i == 1 ? DSL_ENTRY_ROLE_POSITION : (i % 2 == 0 ? DSL_ENTRY_ROLE_KEY_CACHE : DSL_ENTRY_ROLE_VALUE_CACHE);
        if (inputs[i].binding.role != role)
            return FALSE;
    }
    for (UINT32 i = 1; i < result_count; ++i)
        if (results[i].binding.role != (i % 2 == 1 ? DSL_ENTRY_ROLE_KEY_CACHE : DSL_ENTRY_ROLE_VALUE_CACHE))
            return FALSE;
    return TRUE;
}

/* Match actual independently derived interface values and physical channels.
 * Parameters backed by internal constants need the later domain proof and
 * remain explicitly unsupported rather than invented external inputs. */
static DSL_INTERFACE_STATUS
VHO_DSL_entry_match(const VHO_DSL_ENTRY_ROLE_BINDING *bindings, UINT32 count,
                    const DSL_INTERFACE_FACT *facts, UINT32 fact_count,
                    BOOL results, FILE *diagnostic)
{
    UINT32 parameters = 0;
    for (UINT32 i = 0; i < count; ++i)
        if (bindings[i].binding.role == DSL_ENTRY_ROLE_PARAMETER)
            ++parameters;
    if (parameters != 0)
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_UNSUPPORTED,
            "parameter definition/use classification needs the owning profile proof");
    if (count != fact_count)
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "declared/executable interface count differs");
    for (UINT32 i = 0; i < count; ++i) {
        const DSL_ENTRY_BINDING &binding = bindings[i].binding;
        const DSL_INTERFACE_FACT *match = NULL;
        for (UINT32 j = 0; j < fact_count; ++j)
            if (facts[j].st == binding.value)
                match = &facts[j];
        if (match == NULL || match->ty != bindings[i].ty ||
            binding.symbol != (results && match->interface_st != ST_IDX_ZERO ?
                               match->interface_st : match->physical_st) ||
            (!results && (match->source_ordinal == (UINT32)-1 ? match->ordinal : match->source_ordinal) != i))
            return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH,
                "declared value/order/channel lacks an executable binding");
    }
    return DSL_INTERFACE_OK;
}

/* Initialize only scalar lifetime state; native memory setup belongs to Capture. */
VHO_DSL_ENTRY_GUARD::VHO_DSL_ENTRY_GUARD()
    : _storage("DRR1-C retained entry obligations"), _pu(NULL), _owner(0),
      _symbols(NULL), _map(NULL), _profile(0), _layers(0), _inputs(NULL),
      _results(NULL), _input_count(0), _result_count(0), _captured(FALSE),
      _unprofiled_lowering(FALSE), _caches(NULL), _cache_count(0) {}

/* Capture entry/cache structure and declared grants before optional mutation;
 * no executable or authority success is implied. */
DSL_INTERFACE_STATUS
VHO_DSL_ENTRY_GUARD::Capture(PU_Info *pu, FILE *diagnostic)
{
    if (_captured || !VHO_DSL_entry_owner(pu) || !_storage.Begin())
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_INVALID, "capture requires one selected resident PU and fresh guard");
    UINT32 declarations = 0;
    DSL_INTERFACE_STATUS status = VHO_DSL_entry_scan(PU_Info_tree_ptr(pu), &declarations, diagnostic);
    if (status != DSL_INTERFACE_OK)
        return status;
    if (declarations != 0 && !DSL_entry_declarations_validate(pu, TRUE, diagnostic))
        return DSL_INTERFACE_INVALID;
    if (declarations != 0) {
        const WN *entry = PU_Info_tree_ptr(pu);
        _profile = WN_pragma_arg2(VHO_DSL_entry_directive(entry, WN_PRAGMA_DSL_ENTRY_PROFILE));
        _layers = WN_pragma_arg1(VHO_DSL_entry_directive(entry, WN_PRAGMA_DSL_ENTRY_LAYERS));
        _inputs = VHO_DSL_entry_bindings(entry, FALSE, _storage.Pool(), &_input_count);
        _results = VHO_DSL_entry_bindings(entry, TRUE, _storage.Pool(), &_result_count);
    }
    if (!DSL_cache_declarations_read(pu, NULL, 0, &_cache_count, diagnostic))
        return DSL_INTERFACE_INVALID;
    if (_cache_count != 0) {
        _caches = TYPE_MEM_POOL_ALLOC_N(DSL_CACHE_DECLARATION, _storage.Pool(), _cache_count);
        if (!DSL_cache_declarations_read(pu, _caches, _cache_count, &_cache_count, diagnostic))
            return DSL_INTERFACE_INVALID;
    }
    _pu = pu; _owner = PU_Info_proc_sym(pu);
    _symbols = Scope_tab[CURRENT_SYMTAB].st_tab; _map = Current_Map_Tab;
    _captured = TRUE;
    return DSL_INTERFACE_OK;
}

/* The historical lowerer accepts unprofiled native fragments as well as PUs.
 * Prove absence in both trees before using that narrower structural lane;
 * private obligations always require full resident scope and source proof. */
DSL_INTERFACE_STATUS
VHO_DSL_ENTRY_GUARD::Capture_lowering(PU_Info *pu, WN *tree, FILE *diagnostic)
{
    if (_captured || pu == NULL || tree == NULL)
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_INVALID, "lowering capture needs a fresh guard and working tree");
    UINT32 declarations = 0;
    DSL_INTERFACE_STATUS status = VHO_DSL_entry_scan(tree, &declarations, diagnostic);
    if (status != DSL_INTERFACE_OK)
        return status;
    if (declarations != 0)
        return Capture(pu, diagnostic);
    if (PU_Info_state(pu, WT_TREE) == Subsect_InMem && PU_Info_tree_ptr(pu) != NULL) {
        status = VHO_DSL_entry_scan(PU_Info_tree_ptr(pu), &declarations, diagnostic);
        if (status != DSL_INTERFACE_OK)
            return status;
        if (declarations != 0)
            return Capture(pu, diagnostic);
    }
    _pu = pu; _captured = TRUE; _unprofiled_lowering = TRUE;
    return DSL_INTERFACE_OK;
}

/* Retained obligations select mandatory checks even when every directive was
 * removed, including cache state/value/grants. Fresh executable/access facts
 * are temporary and cannot survive this invocation. */
DSL_INTERFACE_STATUS
VHO_DSL_ENTRY_GUARD::Revalidate(PU_Info *pu, FILE *diagnostic) const
{
    if (_captured && _unprofiled_lowering && pu == _pu) {
        UINT32 declarations = 0;
        if (PU_Info_state(pu, WT_TREE) == Subsect_InMem && PU_Info_tree_ptr(pu) != NULL) {
            DSL_INTERFACE_STATUS status = VHO_DSL_entry_scan(PU_Info_tree_ptr(pu), &declarations, diagnostic);
            if (status != DSL_INTERFACE_OK)
                return status;
        }
        return declarations == 0 ? DSL_INTERFACE_OK :
            VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "unprofiled lowering acquired unchecked source obligations");
    }
    if (!_captured || pu != _pu || !VHO_DSL_entry_owner(pu) ||
        PU_Info_proc_sym(pu) != _owner || Scope_tab[CURRENT_SYMTAB].st_tab != _symbols || Current_Map_Tab != _map)
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_INVALID, "stale/foreign PU, scope or map");
    UINT32 declarations = 0;
    DSL_INTERFACE_STATUS status = VHO_DSL_entry_scan(PU_Info_tree_ptr(pu), &declarations, diagnostic);
    if (status != DSL_INTERFACE_OK)
        return status;
    if (_profile == 0)
        return declarations == 0 ? DSL_INTERFACE_OK :
            VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "optional pass introduced uncaptured obligations");
    if (!DSL_entry_declarations_validate(pu, TRUE, diagnostic))
        return DSL_INTERFACE_INVALID;
    const WN *entry = PU_Info_tree_ptr(pu);
    if (WN_pragma_arg2(VHO_DSL_entry_directive(entry, WN_PRAGMA_DSL_ENTRY_PROFILE)) != _profile ||
        WN_pragma_arg1(VHO_DSL_entry_directive(entry, WN_PRAGMA_DSL_ENTRY_LAYERS)) != _layers)
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "profile/layer obligation changed");
    PU_INFO_STORAGE scratch("DRR1-C fresh revalidation");
    if (!scratch.Begin())
        return DSL_INTERFACE_INVALID;
    UINT32 input_count = 0, result_count = 0;
    VHO_DSL_ENTRY_ROLE_BINDING *inputs = VHO_DSL_entry_bindings(entry, FALSE, scratch.Pool(), &input_count);
    VHO_DSL_ENTRY_ROLE_BINDING *results = VHO_DSL_entry_bindings(entry, TRUE, scratch.Pool(), &result_count);
    if (!VHO_DSL_entry_same(_inputs, _input_count, inputs, input_count) ||
        !VHO_DSL_entry_same(_results, _result_count, results, result_count))
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "role/value/type obligation changed without correspondence");
    UINT32 cache_count = 0;
    if (!DSL_cache_declarations_read(pu, NULL, 0, &cache_count, diagnostic))
        return DSL_INTERFACE_INVALID;
    if (cache_count != _cache_count)
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "cache ownership/grant obligations disappeared or appeared");
    DSL_CACHE_DECLARATION *caches = cache_count == 0 ? NULL :
        TYPE_MEM_POOL_ALLOC_N(DSL_CACHE_DECLARATION, scratch.Pool(), cache_count);
    if (cache_count != 0 && !DSL_cache_declarations_read(pu, caches, cache_count, &cache_count, diagnostic))
        return DSL_INTERFACE_INVALID;
    for (UINT32 i = 0; i < cache_count; ++i) {
        const DSL_CACHE_DECLARATION &a = _caches[i], &b = caches[i];
        if (a.binding.state != b.binding.state || a.binding.input != b.binding.input || a.binding.result != b.binding.result ||
            a.binding.layer != b.binding.layer || a.binding.role != b.binding.role || a.state_id != b.state_id ||
            a.input_ty != b.input_ty || a.result_ty != b.result_ty || a.grants != b.grants)
            return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "cache state/value/type/grant changed without correspondence");
    }
    if (!VHO_DSL_entry_roles(_profile, _layers, inputs, input_count, results, result_count))
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "mandatory profile role cardinality/order differs");
    if (_profile == DSL_ENTRY_PROFILE_DECODE || _profile == DSL_ENTRY_PROFILE_DECODE_CALLEE) {
        VHO_DSL_CACHE_ACCESS_RESULT cache_access;
        status = VHO_DSL_cache_access_check(pu, scratch.Pool(), VHO_DSL_ENTRY_NODE_LIMIT, &cache_access, diagnostic);
        if (status != DSL_INTERFACE_OK) return status;
    }
    DSL_EXECUTABLE_INTERFACE facts;
    status = DSL_executable_interface_derive(pu, WN_func_body(entry), scratch.Pool(),
                                            VHO_DSL_ENTRY_NODE_LIMIT, &facts, diagnostic);
    if (status != DSL_INTERFACE_OK)
        return status;
    status = VHO_DSL_entry_match(inputs, input_count, facts.inputs, facts.input_count, FALSE, diagnostic);
    if (status == DSL_INTERFACE_OK)
        status = VHO_DSL_entry_match(results, result_count, facts.results, facts.result_count, TRUE, diagnostic);
    if (status != DSL_INTERFACE_OK)
        return status;
    return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_UNSUPPORTED,
        "complete transformer topology/numerical/alias/state proof is not implemented; no legacy fallback");
}

/* Consumption is forbidden for every not-yet-proven strict profile. Even a
 * stripped tree cannot forge a source/lowered semantic correspondence. */
DSL_INTERFACE_STATUS
VHO_DSL_ENTRY_GUARD::Check_consumption(PU_Info *pu, WN *tree, FILE *diagnostic) const
{
    if (_captured && _unprofiled_lowering && pu == _pu) {
        DSL_INTERFACE_STATUS status = Revalidate(pu, diagnostic);
        if (status != DSL_INTERFACE_OK)
            return status;
        UINT32 declarations = 0;
        status = VHO_DSL_entry_scan(tree, &declarations, diagnostic);
        return status != DSL_INTERFACE_OK ? status : declarations == 0 ? DSL_INTERFACE_OK :
            VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "unchecked declarations in lowering working tree");
    }
    if (!_captured || pu != _pu || !VHO_DSL_entry_owner(pu) ||
        PU_Info_proc_sym(pu) != _owner || Scope_tab[CURRENT_SYMTAB].st_tab != _symbols || Current_Map_Tab != _map)
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_INVALID, "consumption requires the captured selected PU");
    UINT32 declarations = 0;
    DSL_INTERFACE_STATUS status = VHO_DSL_entry_scan(tree, &declarations, diagnostic);
    if (status != DSL_INTERFACE_OK)
        return status;
    if (_profile != 0)
        return VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_UNSUPPORTED,
            "strict declaration consumption needs verified source/lowered correspondence");
    return declarations == 0 ? DSL_INTERFACE_OK :
        VHO_DSL_entry_refuse(diagnostic, DSL_INTERFACE_MISMATCH, "unchecked declarations survived semantic lowering");
}

/* Direct callers must cross the same mandatory gate as the normal driver. */
DSL_INTERFACE_STATUS
VHO_DSL_entry_admit(PU_Info *pu, FILE *diagnostic)
{
    VHO_DSL_ENTRY_GUARD guard;
    DSL_INTERFACE_STATUS status = guard.Capture(pu, diagnostic);
    return status == DSL_INTERFACE_OK ? guard.Revalidate(pu, diagnostic) : status;
}
