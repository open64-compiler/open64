/* Copyright (C) 2026 Open64 Project */

/* VHO-owned independent cache binding/grant preflight. Declarations, logical
 * values and actual operands are separate evidence; observed state effects
 * never create permission. Read-only singleton Attention is bounded support,
 * while legacy v2 and unproved append/alias/stage contracts refuse explicitly.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-D.md. */
#include "dsl_cache_access.h"
#include "dsl_entry_admission.h"
#include <string.h>
#include <vector>
#include "cxx_memory.h"
#include "mempool_allocator.h"
#include "dsl_gatekeeper.h"
#include "dsl_ir_rewrite.h"
#include "../../common/ir_image/dsl_image_service.h"
#include "pu_info_storage.h"
#include "pu_info.h"
#include "symtab.h"
#include "wn.h"

/* A physical active actor, not a declared grantee or persisted traversal ID. */
typedef struct {
    const WN *expression;
    DSL_IR_NODE_ID node;
    DSL_OPERATOR operation;
    UINT32 version;
} VHO_DSL_CACHE_ACTOR;

typedef std::vector<VHO_DSL_CACHE_ACTOR, mempool_allocator<VHO_DSL_CACHE_ACTOR> > VHO_DSL_CACHE_ACTORS;

/* Invocation scratch keeps declarations, independent actors and observed
 * accesses separate; its pool outlives this container and every nested query. */
struct VHO_DSL_CACHE_SCAN {
    PU_Info *pu;
    VHO_DSL_CACHE_ACCESS_FACT *facts;
    BOOL *initialized;
    BOOL *formal;
    UINT32 count;
    UINT32 limit;
    UINT32 visited;
    BOOL legacy_v2;
    VHO_DSL_CACHE_ACTORS actors;
    FILE *diagnostic;
    DSL_INTERFACE_STATUS status;

    /* Borrow invocation facts/pool only; containers destruct before pool pop. */
    VHO_DSL_CACHE_SCAN(PU_Info *owner, MEM_POOL *pool, UINT32 budget, FILE *stream)
        : pu(owner), facts(NULL), initialized(NULL), formal(NULL), count(0),
          limit(budget), visited(0), legacy_v2(FALSE), actors(pool),
          diagnostic(stream), status(DSL_INTERFACE_OK) {}
};

/* Keep malformed, mismatched and unavailable proof diagnostics distinct. */
static BOOL
VHO_DSL_cache_refuse(VHO_DSL_CACHE_SCAN &scan, DSL_INTERFACE_STATUS status, const char *reason)
{
    scan.status = status;
    if (scan.diagnostic != NULL) fprintf(scan.diagnostic, "DRR1D-CACHE: status=%u %s\n", (UINT32)status, reason);
    return FALSE;
}

/* Check current logical identity using the selected native symbol/owner.
 * Existing names are identity joins, never cache-role or permission inference. */
static BOOL
VHO_DSL_cache_value(VHO_DSL_CACHE_SCAN &scan, ST_IDX st, TY_IDX ty, DSL_IR_VALUE_RECORD *value)
{
    return DSL_IR_Image_Find_PU_Value(st, ST_name(St_Table[st]),
        ST_name(St_Table[PU_Info_proc_sym(scan.pu)]), value) &&
        value->st == st && value->ty == ty && value->flags == 0;
}

/* Derive incoming formal ordinal from actual FUNC_ENTRY kids, independently
 * of declared role references. Non-formals need a real model-input definition. */
static BOOL
VHO_DSL_cache_formal(PU_Info *pu, ST_IDX st, UINT32 *ordinal)
{
    const WN *entry = PU_Info_tree_ptr(pu);
    for (INT32 i = 0; i < WN_kid_count(entry) - 3; ++i) {
        const WN *formal = WN_kid(entry, i);
        if (formal != NULL && WN_operator(formal) == OPR_IDNAME && WN_st_idx(formal) == st) {
            *ordinal = i; return TRUE;
        }
    }
    return FALSE;
}

/* Record native actors from actual definition/operand trees before checking
 * effect rows. Cache input initialization is proved later in executable order. */
static BOOL
VHO_DSL_cache_actors(VHO_DSL_CACHE_SCAN &scan, const WN *wn, UINT32 depth)
{
    if (wn == NULL) return TRUE;
    if (++scan.visited > scan.limit || depth > 256)
        return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "physical/depth budget exhausted");
    if (WN_operator(wn) == OPR_BLOCK) {
        for (const WN *stmt = WN_first(wn); stmt != NULL; stmt = WN_next(stmt))
            if (!VHO_DSL_cache_actors(scan, stmt, depth + 1)) return FALSE;
        return TRUE;
    }
    if (WN_operator(wn) == OPR_STID && WN_kid_count(wn) == 1 && DSL_WN_Is_Native(WN_kid0(wn))) {
        const WN *expression = WN_kid0(wn); DSL_LOGICAL_OPCODE logical;
        DSL_IR_VALUE_RECORD value;
        if (!DSL_WN_Get_Logical_Opcode(expression, &logical, NULL))
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_INVALID, "invalid logical actor");
        BOOL source = logical.dsl_operator == OPR_DSLMODELINPUT || logical.dsl_operator == OPR_DSLTENSORCONST;
        if (source ? !VHO_DSL_cache_value(scan, WN_st_idx(wn), WN_ty(wn), &value) :
                     !DSL_IR_Image_Find_Definition_Value(scan.pu, wn, &value))
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_INVALID, "actor lacks an owned physical/logical definition");
        DSL_IR_NODE_RECORD node;
        if (!DSL_IR_Image_Get_Node(value.producer_node_id, &node) || node.flags != 0 || value.flags != 0)
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "stale/retired actor needs phase correspondence");
        VHO_DSL_CACHE_ACTOR actor = {expression, node.id, logical.dsl_operator, logical.effective_version};
        scan.actors.push_back(actor);
        if (logical.dsl_operator == OPR_DSLATTENTION && logical.effective_version == 2) scan.legacy_v2 = TRUE;
    }
    for (INT32 kid = 0; kid < WN_kid_count(wn); ++kid)
        if (!VHO_DSL_cache_actors(scan, WN_kid(wn, kid), depth + 1)) return FALSE;
    return TRUE;
}

/* Find this PU's actual actor, never another PU's local scope or inferred user. */
static const VHO_DSL_CACHE_ACTOR *
VHO_DSL_cache_actor(const VHO_DSL_CACHE_SCAN &scan, DSL_IR_NODE_ID node)
{
    for (UINT32 i = 0; i < scan.actors.size(); ++i)
        if (scan.actors[i].node == node) return &scan.actors[i];
    return NULL;
}

/* Compare every applicable effect with independently declared grants. A
 * matching v2 MODIFY remains insufficient for a tensor/append/result proof. */
static BOOL
VHO_DSL_cache_effects(VHO_DSL_CACHE_SCAN &scan)
{
    for (UINT32 i = 1; i <= DSL_Effect_Image_State_Effect_Count(); ++i) {
        DSL_STATE_EFFECT_RECORD effect;
        if (!DSL_Effect_Image_Get_State_Effect(i, &effect))
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_INVALID, "unreadable state effect");
        const VHO_DSL_CACHE_ACTOR *actor = VHO_DSL_cache_actor(scan, effect.owner_node_id);
        VHO_DSL_CACHE_ACCESS_FACT *binding = NULL;
        for (UINT32 j = 0; j < scan.count; ++j)
            if (scan.facts[j].declaration.state_id == effect.state_object_id) binding = &scan.facts[j];
        if (binding == NULL && actor == NULL) continue;
        if (binding == NULL || actor == NULL)
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "foreign/unbound state effect or escaping actor");
        UINT32 modes = binding->declaration.grants;
        UINT32 any = DSL_cache_grant_bit(effect.effect_kind, DSL_CACHE_GRANTEE_ATTENTION) |
                     DSL_cache_grant_bit(effect.effect_kind, DSL_CACHE_GRANTEE_APPEND) |
                     DSL_cache_grant_bit(effect.effect_kind, DSL_CACHE_GRANTEE_RESULT);
        if ((modes & any) == 0)
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "observed state effect has no declared access grant");
        if (actor->operation != OPR_DSLATTENTION || actor->version != 2)
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "stateful actor has no approved append/grantee correspondence");
        if ((modes & DSL_cache_grant_bit(effect.effect_kind, DSL_CACHE_GRANTEE_ATTENTION)) == 0)
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "effect belongs to an ungranted operation role");
        ++binding->effect_count;
    }
    return TRUE;
}

/* Resolve one singleton Attention from actual key/value operand roles. Cross-
 * layer pairs and swapped values are mismatches, not source-name heuristics. */
static BOOL
VHO_DSL_cache_attention(VHO_DSL_CACHE_SCAN &scan, const WN *wn)
{
    if (WN_kid_count(wn) != 3) return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_INVALID, "Attention operand arity differs");
    INT32 key = -1, value = -1;
    for (UINT32 i = 0; i < scan.count; ++i) {
        const DSL_CACHE_BINDING &binding = scan.facts[i].declaration.binding;
        if (binding.role == DSL_ENTRY_ROLE_KEY_CACHE && WN_st_idx(WN_kid(wn, 1)) == binding.input) key = i;
        if (binding.role == DSL_ENTRY_ROLE_VALUE_CACHE && WN_st_idx(WN_kid(wn, 2)) == binding.input) value = i;
    }
    BOOL touches = FALSE;
    for (UINT32 i = 0; i < scan.count; ++i)
        touches |= WN_st_idx(WN_kid(wn, 1)) == scan.facts[i].declaration.binding.input ||
                   WN_st_idx(WN_kid(wn, 2)) == scan.facts[i].declaration.binding.input;
    if (!touches) return TRUE;
    if (key < 0 || value < 0 || scan.facts[key].declaration.binding.layer != scan.facts[value].declaration.binding.layer)
        return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "swapped K/V or cross-layer Attention cache operands");
    const VHO_DSL_CACHE_ACTOR *actor = NULL;
    for (UINT32 i = 0; i < scan.actors.size(); ++i)
        if (scan.actors[i].expression == wn) actor = &scan.actors[i];
    if (actor == NULL || actor->version != 1)
        return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "Attention grantee needs native v1 correspondence");
    if (scan.facts[key].grantee_node != 0 || scan.facts[value].grantee_node != 0)
        return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "operation role does not identify a unique grantee");
    scan.facts[key].grantee_node = scan.facts[value].grantee_node = actor->node;
    return TRUE;
}

/* Audit actual cache reads only. Declaration kids never enter this visitor.
 * Unknown memory/call/CFG contracts refuse even without an explicit cache kid,
 * because a distinct symbol is not proof against a hidden alias or writer. */
static BOOL
VHO_DSL_cache_uses(VHO_DSL_CACHE_SCAN &scan, const WN *wn, const WN *parent, INT32 kid, UINT32 depth)
{
    if (wn == NULL) return TRUE;
    if (++scan.visited > scan.limit || depth > 256)
        return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "access traversal budget exhausted");
    OPERATOR opr = WN_operator(wn);
    if (opr == OPR_COMMENT) return !DSL_WN_Has_Opcode(wn) ||
        VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "legacy semantic carrier needs native correspondence");
    if (opr == OPR_BLOCK) {
        for (const WN *stmt = WN_first(wn); stmt != NULL; stmt = WN_next(stmt))
            if (!VHO_DSL_cache_uses(scan, stmt, wn, -1, depth + 1)) return FALSE;
        return TRUE;
    }
    if (opr == OPR_STID) {
        if (WN_kid_count(wn) != 1 || WN_offset(wn) != 0 || WN_field_id(wn) != 0 ||
            ST_IDX_level(WN_st_idx(wn)) != CURRENT_SYMTAB || ST_sclass(St_Table[WN_st_idx(wn)]) == SCLASS_FORMAL_REF)
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "store needs native result/alias correspondence");
        for (UINT32 i = 0; i < scan.count; ++i) {
            const DSL_CACHE_BINDING &binding = scan.facts[i].declaration.binding;
            if (WN_st_idx(wn) == binding.state)
                return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "executable state-handle store is not a tensor access proof");
            if (WN_st_idx(wn) == binding.input) {
                DSL_LOGICAL_OPCODE logical;
                if (scan.initialized[i] || scan.formal[i] || !DSL_WN_Is_Native(WN_kid0(wn)) ||
                    !DSL_WN_Get_Logical_Opcode(WN_kid0(wn), &logical, NULL) || logical.dsl_operator != OPR_DSLMODELINPUT)
                    return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "cache value rebinding needs reaching-definition proof");
                DSL_IR_VALUE_RECORD definition;
                if (!VHO_DSL_cache_value(scan, binding.input, scan.facts[i].declaration.input_ty, &definition) ||
                    definition.value_kind != DSL_IR_VALUE_SYMBOL)
                    return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_INVALID, "cache source definition has no logical identity");
                scan.initialized[i] = TRUE;
            }
        }
    } else if (DSL_WN_Is_Native(wn)) {
        DSL_LOGICAL_OPCODE logical;
        if (!DSL_WN_Get_Logical_Opcode(wn, &logical, NULL))
            return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_INVALID, "invalid executable logical operation");
        if (logical.dsl_operator == OPR_DSLATTENTION && !VHO_DSL_cache_attention(scan, wn)) return FALSE;
    } else if (opr == OPR_LDID || opr == OPR_LDA) {
        for (UINT32 i = 0; i < scan.count; ++i) {
            VHO_DSL_CACHE_ACCESS_FACT &fact = scan.facts[i];
            const DSL_CACHE_BINDING &binding = fact.declaration.binding;
            if (WN_st_idx(wn) == binding.state)
                return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "state-handle load/address lacks explicit tensor access semantics");
            if (WN_st_idx(wn) != binding.input && WN_st_idx(wn) != binding.result) continue;
            if (opr == OPR_LDA) return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "cache address/alias escape needs proof");
            if (!scan.initialized[i]) return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "cache input used before its actual definition");
            UINT32 grantee = 0;
            if (parent != NULL && DSL_WN_Is_Native(parent) && (kid == 1 || kid == 2)) {
                DSL_LOGICAL_OPCODE logical;
                if (DSL_WN_Get_Logical_Opcode(parent, &logical, NULL) && logical.dsl_operator == OPR_DSLATTENTION &&
                    ((kid == 1 && binding.role == DSL_ENTRY_ROLE_KEY_CACHE) || (kid == 2 && binding.role == DSL_ENTRY_ROLE_VALUE_CACHE)))
                    grantee = DSL_CACHE_GRANTEE_ATTENTION;
            } else if (parent != NULL && WN_operator(parent) == OPR_RETURN_VAL && kid == 0 && WN_st_idx(wn) == binding.result) {
                grantee = DSL_CACHE_GRANTEE_RESULT;
            }
            if (grantee == 0 || (fact.declaration.grants & DSL_cache_grant_bit(DSL_STATE_EFFECT_READ, grantee)) == 0)
                return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "actual cache read is outside its declared operation grant");
            ++fact.read_count;
        }
    } else if (opr != OPR_RETURN && opr != OPR_RETURN_VAL && opr != OPR_INTCONST && opr != OPR_CONST && opr != OPR_IDNAME) {
        return VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "CFG/call/indirect-memory access needs established analysis proof");
    }
    for (INT32 i = 0; i < WN_kid_count(wn); ++i)
        if (!VHO_DSL_cache_uses(scan, WN_kid(wn, i), wn, i, depth + 1)) return FALSE;
    return TRUE;
}

/* Compose declaration/native identity preflight and independent access audit.
 * Publish only complete bounded facts; every refusal leaves caller output and
 * all WN/ST/TY/image state untouched. No legacy registry supplies a grant. */
DSL_INTERFACE_STATUS
VHO_DSL_cache_access_check(PU_Info *pu, MEM_POOL *pool, UINT32 node_limit,
                            VHO_DSL_CACHE_ACCESS_RESULT *result, FILE *diagnostic)
{
    PU_INFO_STORAGE scratch("DRR1-D cache proof scratch");
    if (pool == NULL || pool == Malloc_Mem_Pool || result == NULL || node_limit == 0 || node_limit > 1000000 || !scratch.Begin())
        return DSL_INTERFACE_INVALID;
    VHO_DSL_CACHE_SCAN scan(pu, scratch.Pool(), node_limit, diagnostic);
    VHO_DSL_ENTRY_GUARD owner;
    DSL_INTERFACE_STATUS captured = owner.Capture(pu, diagnostic);
    if (captured != DSL_INTERFACE_OK) return captured;
    UINT32 count = 0;
    if (!DSL_cache_declarations_read(pu, NULL, 0, &count, diagnostic)) return DSL_INTERFACE_INVALID;
    if (count == 0) {
        VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "cache state/value/grants are missing; effects cannot supply authority"); return scan.status;
    }
    DSL_CACHE_DECLARATION *declarations = TYPE_MEM_POOL_ALLOC_N(DSL_CACHE_DECLARATION, scratch.Pool(), count);
    if (!DSL_cache_declarations_read(pu, declarations, count, &count, diagnostic)) return DSL_INTERFACE_INVALID;
    scan.count = count;
    scan.facts = TYPE_MEM_POOL_ALLOC_N(VHO_DSL_CACHE_ACCESS_FACT, scratch.Pool(), count);
    scan.initialized = TYPE_MEM_POOL_ALLOC_N(BOOL, scratch.Pool(), count);
    scan.formal = TYPE_MEM_POOL_ALLOC_N(BOOL, scratch.Pool(), count);
    memset(scan.facts, 0, sizeof(VHO_DSL_CACHE_ACCESS_FACT) * count);
    for (UINT32 i = 0; i < count; ++i) {
        VHO_DSL_CACHE_ACCESS_FACT &fact = scan.facts[i]; fact.declaration = declarations[i];
        DSL_IR_VALUE_RECORD input, output;
        if (!VHO_DSL_cache_value(scan, declarations[i].binding.input, declarations[i].input_ty, &input) ||
            !VHO_DSL_cache_value(scan, declarations[i].binding.result, declarations[i].result_ty, &output)) {
            VHO_DSL_cache_refuse(scan, DSL_INTERFACE_INVALID, "cache input/result lacks an actual owned typed value"); return scan.status;
        }
        fact.input_value = input.id; fact.result_value = output.id;
        UINT32 ordinal = 0;
        scan.formal[i] = VHO_DSL_cache_formal(pu, declarations[i].binding.input, &ordinal);
        scan.initialized[i] = scan.formal[i];
        if (scan.formal[i] && ordinal != 2 + 2 * declarations[i].binding.layer + (declarations[i].binding.role == DSL_ENTRY_ROLE_VALUE_CACHE)) {
            VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "cache role differs from the actual formal ordinal"); return scan.status;
        }
    }
    const WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    if (!VHO_DSL_cache_actors(scan, body, 0) || !VHO_DSL_cache_effects(scan)) return scan.status;
    if (scan.legacy_v2) {
        VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "legacy Attention v2 lacks current-K/V, position, append and updated-result edges"); return scan.status;
    }
    for (UINT32 i = 0; i < count; ++i)
        if (scan.facts[i].input_value != scan.facts[i].result_value) {
            VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "new cache result needs a complete producer/state/append correspondence"); return scan.status;
        }
    /* Reuse the independent executable engine for ordered incoming identities;
     * declaration references never seed that engine's input/use census. */
    DSL_EXECUTABLE_INTERFACE executable;
    DSL_INTERFACE_STATUS derived = DSL_executable_interface_derive(pu, body, scratch.Pool(), node_limit, &executable, diagnostic);
    if (derived != DSL_INTERFACE_OK) return derived;
    for (UINT32 i = 0; i < count; ++i) {
        const DSL_CACHE_DECLARATION &declaration = declarations[i];
        const DSL_INTERFACE_FACT *incoming = NULL;
        for (UINT32 j = 0; j < executable.input_count; ++j)
            if (executable.inputs[j].st == declaration.binding.input) incoming = &executable.inputs[j];
        UINT32 ordinal = 2 + 2 * declaration.binding.layer + (declaration.binding.role == DSL_ENTRY_ROLE_VALUE_CACHE);
        if (incoming == NULL || incoming->ty != declaration.input_ty || incoming->source_ordinal != ordinal) {
            VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "cache declaration lacks its independently derived incoming binding"); return scan.status;
        }
    }
    scan.visited = 0;
    if (!VHO_DSL_cache_uses(scan, body, NULL, -1, 0)) return scan.status;
    if (count != 2) {
        VHO_DSL_cache_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "multi-layer grant identity needs independent decoder-stage proof"); return scan.status;
    }
    if (!DSL_Gatekeeper_Verify_PU(pu, diagnostic, NULL)) return DSL_INTERFACE_INVALID;
    VHO_DSL_CACHE_ACCESS_RESULT complete = {};
    complete.owner = PU_Info_proc_sym(pu); complete.binding_count = count;
    for (UINT32 i = 0; i < count; ++i) {
        if (!scan.initialized[i] || scan.facts[i].grantee_node == 0 || scan.facts[i].read_count == 0) {
            VHO_DSL_cache_refuse(scan, DSL_INTERFACE_MISMATCH, "cache binding has no initialized executable grantee/use"); return scan.status;
        }
        complete.read_count += scan.facts[i].read_count; complete.effect_count += scan.facts[i].effect_count;
    }
    complete.bindings = TYPE_MEM_POOL_ALLOC_N(VHO_DSL_CACHE_ACCESS_FACT, pool, count);
    memcpy(complete.bindings, scan.facts, sizeof(VHO_DSL_CACHE_ACCESS_FACT) * count);
    *result = complete;
    return DSL_INTERFACE_OK;
}
