/* Copyright (C) 2026 Open64 Project */

/* Independent executable first-use/result/escape derivation in one active PU.
 * Native WNs and existing logical/representation joins are authoritative;
 * declarations and legacy REGION stores are deliberately inaccessible here.
 * Scratch has one real pool; only completed facts escape to the caller pool.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR1-B.md. */
#include "dsl_executable_interface.h"
#include <limits.h>
#include <string.h>
#include <set>
#include <vector>
#include "cxx_memory.h"
#include "mempool_allocator.h"
#include "dsl_ir_rewrite.h"
#include "dsl_runtime_interface.h"
#include "dsl_pu_interface_verify.h"
#include "../../common/ir_image/dsl_image_service.h"
#include "pu_info.h"
#include "symtab.h"
#include "strtab.h"
#include "wn.h"
#include "wn_util.h"

typedef enum {
    DSL_IF_USE, DSL_IF_DEFINE, DSL_IF_EXPORT, DSL_IF_RETURN, DSL_IF_OBSERVE
} DSL_IF_EVENT_KIND;

typedef struct {
    DSL_IF_EVENT_KIND kind;
    ST_IDX st;
    ST_IDX channel;
    const WN *wn;
    UINT32 flags;
    BOOL inside;
} DSL_IF_EVENT;

typedef struct {
    ST_IDX logical;
    TY_IDX ty;
    UINT32 value_id;
    UINT32 definition_count;
    const WN *definition;
    BOOL definition_inside;
    BOOL formal;
    BOOL result_formal;
    BOOL seen;
    UINT32 source_ordinal;
    UINT32 input_index;
    UINT32 result_index;
    UINT32 escape_index;
} DSL_IF_SYMBOL;

typedef std::vector<DSL_IF_EVENT, mempool_allocator<DSL_IF_EVENT> > DSL_IF_EVENTS;
typedef std::vector<DSL_INTERFACE_FACT, mempool_allocator<DSL_INTERFACE_FACT> > DSL_IF_FACTS;
typedef std::set<const WN *, std::less<const WN *>,
                 mempool_allocator<const WN *> > DSL_IF_NODES;

struct DSL_IF_SCAN {
    PU_Info *pu;
    const WN *boundary;
    UINT32 limit;
    UINT32 boundary_count;
    UINT32 symbol_count;
    TY_IDX return_ty;
    DSL_IF_SYMBOL *symbols;
    DSL_IF_EVENTS events;
    DSL_IF_FACTS inputs;
    DSL_IF_FACTS results;
    DSL_IF_FACTS escapes;
    DSL_IF_NODES nodes;
    DSL_IF_NODES logical_roots;
    FILE *diagnostic;
    DSL_INTERFACE_STATUS status;

    /* Initialize borrowed context and pool-aware containers; allocation and
     * symbol-table setup remain explicit in the enclosing query. */
    DSL_IF_SCAN(PU_Info *owner, const WN *block, UINT32 budget,
                MEM_POOL *scratch, FILE *stream)
        : pu(owner), boundary(block), limit(budget), boundary_count(0),
          symbol_count(ST_Table_Size(CURRENT_SYMTAB)), return_ty(0), symbols(NULL),
          events(scratch), inputs(scratch), results(scratch), escapes(scratch),
          nodes(std::less<const WN *>(), scratch),
          logical_roots(std::less<const WN *>(), scratch), diagnostic(stream),
          status(DSL_INTERFACE_OK) {}
};

/* Diagnose the first refusal without changing the caller's fact set or IR. */
static BOOL
DSL_if_refuse(DSL_IF_SCAN &scan, DSL_INTERFACE_STATUS status, const char *reason)
{
    scan.status = status;
    if (scan.diagnostic != NULL)
        fprintf(scan.diagnostic, "DSL-INTERFACE: %s\n", reason);
    return FALSE;
}

/* Require the caller's exact selected resident PU; no implicit activation. */
static BOOL
DSL_if_owner(PU_Info *pu)
{
    if (pu == NULL || CURRENT_SYMTAB <= GLOBAL_SYMTAB ||
        PU_Info_state(pu, WT_TREE) != Subsect_InMem ||
        PU_Info_state(pu, WT_SYMTAB) != Subsect_InMem ||
        PU_Info_tree_ptr(pu) == NULL || WN_operator(PU_Info_tree_ptr(pu)) != OPR_FUNC_ENTRY ||
        WN_kid_count(PU_Info_tree_ptr(pu)) < 3 || PU_Info_maptab(pu) == NULL)
        return FALSE;
    ST_IDX owner = PU_Info_proc_sym(pu);
    if (ST_IDX_level(owner) != GLOBAL_SYMTAB || ST_IDX_index(owner) == 0 ||
        ST_IDX_index(owner) >= ST_Table_Size(GLOBAL_SYMTAB) ||
        ST_class(St_Table[owner]) != CLASS_FUNC || ST_pu(St_Table[owner]) == 0 ||
        ST_pu(St_Table[owner]) >= PU_Table_Size())
        return FALSE;
    return Current_PU_Info == pu && Current_pu == &PU_Info_pu(pu) &&
        Current_Map_Tab == PU_Info_maptab(pu) && WN_st_idx(PU_Info_tree_ptr(pu)) == owner &&
        PU_lexical_level(PU_Info_pu(pu)) == CURRENT_SYMTAB &&
        Scope_tab[CURRENT_SYMTAB].st != NULL && ST_st_idx(Scope_tab[CURRENT_SYMTAB].st) == owner;
}

/* Validate direct local typed identity before indexing scratch or shared TYs. */
static BOOL
DSL_if_local(ST_IDX st)
{
    if (ST_IDX_level(st) != CURRENT_SYMTAB || ST_IDX_index(st) == 0 ||
        ST_IDX_index(st) >= ST_Table_Size(CURRENT_SYMTAB) ||
        ST_class(St_Table[st]) != CLASS_VAR)
        return FALSE;
    TY_IDX ty = ST_type(St_Table[st]);
    return TY_IDX_index(ty) != 0 && TY_IDX_index(ty) < TY_Table_Size() &&
        TY_mtype(ty) > MTYPE_UNKNOWN && TY_mtype(ty) <= MTYPE_LAST &&
        TY_mtype(ty) != MTYPE_V;
}

/* Append an ordered event, retaining whether it belongs to the chosen block. */
static void
DSL_if_event(DSL_IF_SCAN &scan, DSL_IF_EVENT_KIND kind, ST_IDX st,
             ST_IDX channel, const WN *wn, UINT32 flags, BOOL inside)
{
    DSL_IF_EVENT event = {kind, st, channel, wn, flags, inside};
    scan.events.push_back(event);
}

/* Read the model input's existing numeric attribute, never a REGION ordinal.
 * Versions lacking an explicit ordinal remain an unsupported source proof. */
static BOOL
DSL_if_input_ordinal(DSL_IF_SCAN &scan, const DSL_IR_NODE_RECORD &node,
                     UINT32 *ordinal)
{
    BOOL found = FALSE;
    for (UINT32 i = 0; i < node.attribute_count; ++i) {
        DSL_IR_ATTRIBUTE_RECORD attribute;
        if (!DSL_IR_Image_Get_Attribute(node.first_attribute_id + i, &attribute) ||
            attribute.owner_node_id != node.id)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid model-input attribute join");
        if (strcmp(Index_To_Str(attribute.name), "attr.input_ordinal") != 0)
            continue;
        const char *text = Index_To_Str(attribute.value);
        UINT32 number = 0;
        if (found || text == NULL || *text == '\0')
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "ambiguous model-input ordinal");
        for (; *text != '\0'; ++text) {
            if (*text < '0' || *text > '9' || number > (UINT_MAX - (UINT32)(*text - '0')) / 10)
                return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid model-input ordinal");
            number = number * 10 + (*text - '0');
        }
        if (number == UINT_MAX)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "reserved model-input ordinal");
        *ordinal = number;
        found = TRUE;
    }
    return found || DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED,
                                  "model input lacks an explicit source ordinal");
}

/* Join a physical native definition with its existing logical operands. State
 * rows are observed only for actual nodes; no unbound handle grants authority. */
static BOOL
DSL_if_logical(DSL_IF_SCAN &scan, const WN *store, DSL_IF_SYMBOL &symbol)
{
    const WN *expression = WN_kid0(store);
    if (!DSL_WN_Is_Native(expression))
        return TRUE;
    DSL_IR_VALUE_RECORD value;
    DSL_IR_NODE_RECORD node;
    DSL_LOGICAL_OPCODE opcode;
    if (!DSL_WN_Get_Logical_Opcode(expression, &opcode, NULL))
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid native logical opcode");
    if (opcode.dsl_operator == OPR_DSLTENSORCONST || opcode.dsl_operator == OPR_DSLMODELINPUT) {
        // The established definition API admits OPERATOR_RESULT only. Constants
        // and model inputs retain their distinct kinds and native source join.
        UINT32 kind = opcode.dsl_operator == OPR_DSLTENSORCONST ? DSL_IR_VALUE_CONSTANT : DSL_IR_VALUE_SYMBOL;
        DSL_IR_OPCODE_DESCRIPTOR_RECORD descriptor;
        if (!DSL_IR_Image_Find_PU_Value(WN_st_idx(store), ST_name(St_Table[WN_st_idx(store)]),
                ST_name(St_Table[PU_Info_proc_sym(scan.pu)]), &value) ||
            value.value_kind != kind || value.ty != WN_ty(store) ||
            !DSL_IR_Image_Get_Node(value.producer_node_id, &node) ||
            node.result_value_id != value.id || node.operand_count != 0 || WN_kid_count(expression) != 0 ||
            !DSL_IR_Image_Get_Opcode_Descriptor(node.opcode_descriptor_id, &descriptor) ||
            descriptor.logical_operator != opcode.dsl_operator || descriptor.version != opcode.source_version ||
            strcmp(node.payload == 0 ? "" : Index_To_Str(node.payload), opcode.payload) != 0)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "physical/logical source or constant mismatch");
    } else if (!DSL_IR_Image_Find_Definition_Value(scan.pu, store, &value) ||
               !DSL_IR_Image_Get_Node(value.producer_node_id, &node))
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "physical/logical definition mismatch");
    if (value.flags != 0 || node.flags != 0)
        return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "retired/lowered logical definition needs phase-specific proof");
    DSL_IR_OPCODE_DESCRIPTOR_RECORD semantics;
    if (!DSL_IR_Image_Get_Opcode_Descriptor(node.opcode_descriptor_id, &semantics) ||
        (semantics.effect_model != DSL_EFFECT_MODEL_PURE &&
         semantics.effect_model != DSL_EFFECT_MODEL_DECLARATION_ONLY))
        return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "logical effect needs explicit state/access proof");
    scan.logical_roots.insert(expression);
    symbol.value_id = value.id;
    for (UINT32 i = 0; i < node.operand_count; ++i) {
        DSL_IR_VALUE_REFERENCE_RECORD reference;
        DSL_IR_VALUE_RECORD operand;
        const WN *kid = WN_kid(expression, i);
        DSL_IR_VALUE_RECORD resident;
        if (!DSL_IR_Image_Get_Value_Reference(node.first_operand_reference_id + i, &reference) ||
            reference.owner_node_id != node.id || reference.ordinal != i || reference.flags != 0 || reference.reserved != 0 ||
            !DSL_IR_Image_Get_Value(reference.value_id, &operand) ||
            kid == NULL || WN_operator(kid) != OPR_LDID ||
            !DSL_if_local(operand.st) || WN_st_idx(kid) != operand.st ||
            WN_ty(kid) != operand.ty || operand.flags != 0 ||
            !DSL_IR_Image_Find_PU_Value(operand.st, ST_name(St_Table[operand.st]),
                ST_name(St_Table[PU_Info_proc_sym(scan.pu)]), &resident) || resident.id != operand.id)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "physical/logical operand mismatch");
    }
    if (opcode.dsl_operator == OPR_DSLMODELINPUT &&
        !DSL_if_input_ordinal(scan, node, &symbol.source_ordinal))
        return FALSE;
    for (UINT32 i = 1; i <= DSL_Effect_Image_State_Effect_Count(); ++i) {
        DSL_STATE_EFFECT_RECORD effect;
        if (!DSL_Effect_Image_Get_State_Effect(i, &effect))
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid state-effect row");
        if (effect.owner_node_id == node.id)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED,
                "state effect needs explicit state-to-value/access proof (DRR1-D)");
    }
    return TRUE;
}

/* Traverse executable WHIRL only. Unsupported CFG/memory is not interpreted
 * as an empty interface; declaration/comment kids never become evidence. */
static BOOL
DSL_if_walk(DSL_IF_SCAN &scan, const WN *wn, BOOL inside, UINT32 use_flags)
{
    if (wn == NULL)
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "null executable kid");
    if (scan.nodes.size() >= scan.limit)
        return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "physical node budget exceeded");
    if (!scan.nodes.insert(wn).second)
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "shared or cyclic executable tree");
    if (wn == scan.boundary) { ++scan.boundary_count; inside = TRUE; }
    OPERATOR opr = WN_operator(wn);
    if (opr == OPR_COMMENT || opr == OPR_PRAGMA || opr == OPR_XPRAGMA) {
        if (DSL_WN_Is_Opcode_Marker(wn))
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "legacy semantic opcode carrier needs native lowering");
        return TRUE;
    }
    if (opr == OPR_BLOCK) {
        for (const WN *statement = WN_first(wn); statement != NULL; statement = WN_next(statement))
            if (!DSL_if_walk(scan, statement, inside, 0))
                return FALSE;
        return TRUE;
    }
    if (opr == OPR_REGION) {
        if (WN_region_body(wn) == NULL || WN_operator(WN_region_body(wn)) != OPR_BLOCK ||
            WN_region_exits(wn) == NULL || WN_operator(WN_region_exits(wn)) != OPR_BLOCK)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "malformed REGION body/exits");
        if (WN_region_kind(wn) != REGION_KIND_PRAGMA || WN_first(WN_region_exits(wn)) != NULL)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "nontransparent REGION/EH/MP proof");
        return DSL_if_walk(scan, WN_region_body(wn), inside, 0);
    }
    if (opr == OPR_STID) {
        ST_IDX st = WN_st_idx(wn);
        if (!DSL_if_local(st) || WN_ty(wn) != ST_type(St_Table[st]) ||
            WN_offset(wn) != 0 || WN_field_id(wn) != 0 || WN_kid_count(wn) != 1 ||
            WN_desc(wn) != TY_mtype(ST_type(St_Table[st])) || WN_kid0(wn) == NULL ||
            WN_rtype(WN_kid0(wn)) != Mtype_comparison(WN_desc(wn)))
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid direct definition/type/owner");
        if (TY_is_volatile(ST_type(St_Table[st])))
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "volatile definition needs effect proof");
        DSL_IF_SYMBOL &symbol = scan.symbols[ST_IDX_index(st)];
        if (symbol.formal)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "formal reassignment needs reaching-definition proof");
        if (++symbol.definition_count != 1)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "multiple definitions need reaching-definition proof");
        symbol.definition = wn;
        symbol.definition_inside = inside;
        if (!DSL_if_logical(scan, wn, symbol))
            return FALSE;
        if (!DSL_if_walk(scan, WN_kid0(wn), inside, DSL_INTERFACE_READ))
            return FALSE;
        DSL_if_event(scan, DSL_IF_DEFINE, st, 0, wn, 0, inside);
        if (symbol.result_formal) {
            const WN *value = WN_kid0(wn);
            if (WN_operator(value) != OPR_LDID)
                return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "hidden result requires a direct value binding");
            DSL_if_event(scan, DSL_IF_EXPORT, WN_st_idx(value), st, wn,
                          DSL_INTERFACE_FORMAL_RESULT, inside);
        }
        return TRUE;
    }
    if (opr == OPR_LDID || opr == OPR_LDA) {
        ST_IDX st = WN_st_idx(wn);
        if (!DSL_if_local(st) || WN_offset(wn) != 0 || WN_field_id(wn) != 0)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid or foreign direct reference");
        if (opr == OPR_LDID && (WN_ty(wn) != ST_type(St_Table[st]) ||
            WN_desc(wn) != TY_mtype(ST_type(St_Table[st])) ||
            WN_rtype(wn) != Mtype_comparison(WN_desc(wn))))
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "load type disagrees with resident symbol");
        if (TY_is_volatile(ST_type(St_Table[st])))
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "volatile reference needs effect proof");
        if (scan.symbols[ST_IDX_index(st)].result_formal)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "result-formal read needs alias proof");
        DSL_if_event(scan, DSL_IF_USE, st, 0, wn,
                      use_flags | (opr == OPR_LDA ? DSL_INTERFACE_ADDRESS : DSL_INTERFACE_READ), inside);
        return TRUE;
    }
    if (opr == OPR_RETURN || opr == OPR_RETURN_VAL) {
        if ((opr == OPR_RETURN && TY_mtype(scan.return_ty) != MTYPE_V) ||
            (opr == OPR_RETURN_VAL && (TY_mtype(scan.return_ty) == MTYPE_V ||
                WN_rtype(wn) != Mtype_comparison(TY_mtype(scan.return_ty)))))
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "RETURN disagrees with native return ABI");
        if (opr == OPR_RETURN_VAL) {
            if (WN_kid0(wn) == NULL || WN_operator(WN_kid0(wn)) != OPR_LDID)
                return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "return expression needs an explicit value binding");
            if (WN_ty(WN_kid0(wn)) != scan.return_ty)
                return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "RETURN_VAL type disagrees with native prototype");
            if (!DSL_if_walk(scan, WN_kid0(wn), inside, DSL_INTERFACE_RETURN))
                return FALSE;
            DSL_if_event(scan, DSL_IF_EXPORT, WN_st_idx(WN_kid0(wn)), 0, wn,
                          DSL_INTERFACE_RETURN, inside);
        }
        DSL_if_event(scan, DSL_IF_RETURN, 0, 0, wn, 0, inside);
        return TRUE;
    }
    if (opr == OPR_CALL) {
        ST_IDX callee = WN_st_idx(wn);
        if (ST_IDX_level(callee) != GLOBAL_SYMTAB || ST_IDX_index(callee) == 0 ||
            ST_IDX_index(callee) >= ST_Table_Size(GLOBAL_SYMTAB) || ST_class(St_Table[callee]) != CLASS_FUNC)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid native callee");
        if (ST_pu(St_Table[callee]) == 0 || ST_pu(St_Table[callee]) >= PU_Table_Size())
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid native callee PU");
        TY_IDX prototype = PU_prototype(Pu_Table[ST_pu(St_Table[callee])]);
        if (TY_IDX_index(prototype) == 0 || TY_IDX_index(prototype) >= TY_Table_Size() ||
            TY_kind(prototype) != KIND_FUNCTION || !TY_has_prototype(prototype) || TY_is_varargs(prototype))
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "call needs a fixed native prototype");
        TYLIST_IDX list = TY_tylist(prototype);
        UINT32 actual_count = WN_kid_count(wn);
        if (list == 0 || list >= TYLIST_Table_Size() ||
            actual_count + 1 >= TYLIST_Table_Size() - list ||
            TYLIST_type(Tylist_Table[list + actual_count + 1]) != 0)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "native call arity/prototype mismatch");
        for (INT32 i = 0; i < WN_kid_count(wn); ++i) {
            const WN *parm = WN_kid(wn, i);
            if (parm == NULL || WN_operator(parm) != OPR_PARM || WN_kid0(parm) == NULL)
                return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "malformed native actual");
            TY_IDX actual_ty = WN_ty(parm);
            if (TY_IDX_index(actual_ty) == 0 || TY_IDX_index(actual_ty) >= TY_Table_Size() ||
                actual_ty != TYLIST_type(Tylist_Table[list + i + 1]) ||
                WN_rtype(WN_kid0(parm)) != WN_rtype(parm))
                return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "native actual/prototype type mismatch");
            if (WN_Parm_By_Reference(parm) || WN_operator(WN_kid0(parm)) == OPR_LDA ||
                WN_rtype(parm) == MTYPE_M || TY_kind(WN_ty(parm)) == KIND_POINTER)
                return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "call memory/alias effects require an ABI proof");
            if (!DSL_if_walk(scan, parm, inside, DSL_INTERFACE_CALL))
                return FALSE;
        }
        DSL_if_event(scan, DSL_IF_OBSERVE, 0, 0, wn, 0, inside);
        return TRUE;
    }
    if (opr == OPR_INTCONST || opr == OPR_CONST)
        return TRUE;
    BOOL pure = FALSE;
    if (DSL_WN_Is_Native(wn)) {
        if (scan.logical_roots.count(wn) == 0)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "nested native operation needs a direct typed definition");
        pure = TRUE;
    } else {
        // Whitelist ordinary pure WHIRL expressions. Expression classification
        // alone also admits COMMA, allocation and other effectful constructs.
        switch (opr) {
        case OPR_ADD: case OPR_SUB: case OPR_MPY: case OPR_DIV: case OPR_NEG:
        case OPR_ABS: case OPR_SQRT: case OPR_RECIP: case OPR_RSQRT:
        case OPR_MIN: case OPR_MAX: case OPR_SELECT: case OPR_CVT: case OPR_CVTL:
        case OPR_TRUNC: case OPR_RND: case OPR_CEIL: case OPR_FLOOR:
        case OPR_EQ: case OPR_NE: case OPR_LT: case OPR_LE: case OPR_GT: case OPR_GE:
        case OPR_LAND: case OPR_LIOR: case OPR_LNOT: case OPR_BAND: case OPR_BIOR:
        case OPR_BXOR: case OPR_BNOT: case OPR_SHL: case OPR_ASHR: case OPR_LSHR:
        case OPR_PARM:
            pure = TRUE;
            break;
        default:
            break;
        }
    }
    if (!pure)
        return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "control flow, indirect memory or opaque effect needs owning-phase proof");
    for (INT32 i = 0; i < WN_kid_count(wn); ++i)
        if (!DSL_if_walk(scan, WN_kid(wn, i), inside, use_flags))
            return FALSE;
    return TRUE;
}

/* Add or enrich a single typed fact in deterministic first-observation order. */
static void
DSL_if_fact(DSL_IF_SCAN &scan, DSL_IF_FACTS &facts, UINT32 *index,
             const DSL_IF_EVENT &event, UINT32 flags)
{
    DSL_IF_SYMBOL &symbol = scan.symbols[ST_IDX_index(event.st)];
    if (*index == UINT_MAX) {
        DSL_INTERFACE_FACT fact = {symbol.logical, event.st, event.channel,
            symbol.ty, symbol.value_id, (UINT32)facts.size(), symbol.source_ordinal,
            flags, symbol.definition, event.wn};
        facts.push_back(fact);
        *index = facts.size() - 1;
    } else {
        facts[*index].flags |= flags;
        if (event.channel != 0)
            facts[*index].interface_st = event.channel;
    }
}

/* Validate ordering and discover only actual boundary crossings. A later
 * definition never retroactively makes an earlier read valid. */
static BOOL
DSL_if_flow(DSL_IF_SCAN &scan)
{
    BOOL returned = FALSE, published = FALSE, address_taken = FALSE, called = FALSE;
    for (UINT32 i = 0; i < scan.events.size(); ++i) {
        address_taken |= (scan.events[i].flags & DSL_INTERFACE_ADDRESS) != 0;
        called |= scan.events[i].kind == DSL_IF_OBSERVE;
    }
    if (address_taken && called)
        return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "address escape plus unknown call needs alias/effect proof");
    for (UINT32 i = 0; i < scan.events.size(); ++i) {
        const DSL_IF_EVENT &event = scan.events[i];
        if (returned)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "executable work after RETURN is not a straight-line proof");
        if (event.kind == DSL_IF_RETURN) {
            for (UINT32 j = 1; j < scan.symbol_count; ++j)
                if (scan.symbols[j].result_formal && !scan.symbols[j].seen)
                    return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "return lacks a result-formal store");
            returned = TRUE;
            continue;
        }
        if (published)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "work after result publication needs alias proof");
        if (event.kind == DSL_IF_OBSERVE)
            continue;
        DSL_IF_SYMBOL &symbol = scan.symbols[ST_IDX_index(event.st)];
        UINT32 projected = (symbol.logical != event.st ? DSL_INTERFACE_PROJECTED : 0) |
            (symbol.formal ? DSL_INTERFACE_FORMAL_INPUT : 0);
        if (event.kind == DSL_IF_DEFINE) {
            symbol.seen = TRUE;
            if (event.inside && symbol.source_ordinal != UINT_MAX)
                DSL_if_fact(scan, scan.inputs, &symbol.input_index, event,
                             DSL_INTERFACE_MODEL_INPUT | projected);
            continue;
        }
        if (event.kind == DSL_IF_USE && (event.flags & DSL_INTERFACE_ADDRESS) == 0 &&
            !symbol.seen && !symbol.formal)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "undefined or use-before-definition value");
        if (event.inside && event.kind == DSL_IF_USE &&
            (!symbol.definition_inside || symbol.source_ordinal != UINT_MAX))
            DSL_if_fact(scan, scan.inputs, &symbol.input_index, event, event.flags | projected);
        UINT32 escape = event.flags & (DSL_INTERFACE_ADDRESS | DSL_INTERFACE_CALL);
        if (!event.inside && symbol.definition_inside)
            escape |= DSL_INTERFACE_OUTSIDE_USE;
        if (event.kind == DSL_IF_EXPORT && (event.inside || symbol.definition_inside)) {
            DSL_if_fact(scan, scan.results, &symbol.result_index, event, event.flags | projected);
            escape |= event.flags;
            if (event.channel != 0) published = TRUE;
        }
        if (escape != 0 && (event.inside || symbol.definition_inside)) {
            DSL_if_fact(scan, scan.escapes, &symbol.escape_index, event, escape | projected);
            if (symbol.definition_inside)
                DSL_if_fact(scan, scan.results, &symbol.result_index, event, escape | projected);
        }
    }
    if (TY_mtype(scan.return_ty) != MTYPE_V && !returned)
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "nonvoid PU has no proved result return");
    for (UINT32 i = 1; i < scan.symbol_count; ++i)
        if (scan.symbols[i].result_formal && !returned)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "result publication has no RETURN");
    return TRUE;
}

/* Establish physical formals and explicit local handle/source representation
 * joins. Foreign rows are ignored; duplicate/live mixed representations refuse. */
static BOOL
DSL_if_symbols(DSL_IF_SCAN &scan)
{
    for (UINT32 i = 1; i < scan.symbol_count; ++i) {
        DSL_IF_SYMBOL &symbol = scan.symbols[i];
        ST_IDX st = make_ST_IDX(i, CURRENT_SYMTAB);
        symbol.logical = st;
        symbol.ty = ST_class(St_Table[st]) == CLASS_VAR ? ST_type(St_Table[st]) : 0;
        symbol.source_ordinal = symbol.input_index = symbol.result_index = symbol.escape_index = UINT_MAX;
    }
    UINT32 result_formals = 0;
    const WN *entry = PU_Info_tree_ptr(scan.pu);
    TY_IDX prototype = PU_prototype(PU_Info_pu(scan.pu));
    if (TY_IDX_index(prototype) == 0 || TY_IDX_index(prototype) >= TY_Table_Size() ||
        TY_kind(prototype) != KIND_FUNCTION)
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid selected-PU prototype");
    TYLIST_IDX list = TY_tylist(prototype);
    if (list == 0 || list >= TYLIST_Table_Size() ||
        (UINT32)WN_num_formals(entry) + 1 >= TYLIST_Table_Size() - list ||
        TYLIST_type(Tylist_Table[list + WN_num_formals(entry) + 1]) != 0)
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "selected-PU formal/prototype arity mismatch");
    scan.return_ty = TYLIST_type(Tylist_Table[list]);
    if (TY_IDX_index(scan.return_ty) == 0 || TY_IDX_index(scan.return_ty) >= TY_Table_Size())
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid selected-PU return type");
    for (INT32 i = 0; i < WN_num_formals(entry); ++i) {
        const WN *formal = WN_formal(entry, i);
        if (formal == NULL || WN_operator(formal) != OPR_IDNAME || !DSL_if_local(WN_st_idx(formal)))
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid physical formal");
        DSL_IF_SYMBOL &symbol = scan.symbols[ST_IDX_index(WN_st_idx(formal))];
        if (symbol.formal || symbol.result_formal)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "duplicate physical formal");
        if (ST_sclass(St_Table[WN_st_idx(formal)]) == SCLASS_FORMAL_REF) {
            DSL_PU_FORMAL_RECORD row;
            TY_IDX parameter = TYLIST_type(Tylist_Table[list + i + 1]);
            if (!TY_is_tensor_extension(symbol.ty) || !DSL_PU_Interface_Image_Find_Formal
                    (PU_Info_proc_sym(scan.pu), i, &row) || row.formal_st != WN_st_idx(formal) ||
                row.formal_ty != symbol.ty || TY_IDX_index(parameter) == 0 ||
                TY_IDX_index(parameter) >= TY_Table_Size() || TY_kind(parameter) != KIND_POINTER ||
                TY_pointed(parameter) != symbol.ty)
                return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "by-reference formal lacks established result ABI");
            symbol.result_formal = TRUE;
            if (++result_formals > 1)
                return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "multiple writable results require disjointness proof");
        }
        else if (ST_sclass(St_Table[WN_st_idx(formal)]) == SCLASS_FORMAL) {
            if (TYLIST_type(Tylist_Table[list + i + 1]) != symbol.ty)
                return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "physical formal/prototype type mismatch");
            symbol.formal = TRUE;
            symbol.source_ordinal = i;
        }
        else
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid formal storage class");
    }
    BOOL projected = FALSE;
    for (UINT32 i = 1; i <= DSL_Runtime_Interface_Image_Value_Count(); ++i) {
        DSL_RUNTIME_VALUE_PROJECTION_RECORD row;
        if (!DSL_Runtime_Interface_Image_Get_Value(i, &row))
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid runtime projection row");
        if (row.owner_pu_st != PU_Info_proc_sym(scan.pu) ||
            (row.flags & DSL_RUNTIME_VALUE_PROJECTION_FLAG_RETIRED_VIEW) != 0)
            continue;
        if (row.flags != 0 || !DSL_if_local(row.source_st) || !DSL_if_local(row.handle_st) ||
            row.source_st == row.handle_st || ST_type(St_Table[row.source_st]) != row.source_ty ||
            ST_type(St_Table[row.handle_st]) != row.handle_ty)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid runtime representation identity");
        DSL_IF_SYMBOL &handle = scan.symbols[ST_IDX_index(row.handle_st)];
        if (handle.logical != row.handle_st)
            return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "ambiguous runtime representation");
        for (UINT32 j = 1; j < scan.symbol_count; ++j)
            if (j != ST_IDX_index(row.source_st) && scan.symbols[j].logical == row.source_st)
                return DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "multiple handles need alias proof");
        DSL_IR_VALUE_RECORD value, resident;
        if (!DSL_IR_Image_Get_Value(row.source_value_id, &value) || value.st != row.source_st ||
            value.ty != row.source_ty || !DSL_IR_Image_Find_PU_Value(row.source_st,
                ST_name(St_Table[row.source_st]), ST_name(St_Table[row.owner_pu_st]), &resident) ||
            resident.id != value.id)
            return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "invalid runtime source-value owner");
        projected = TRUE;
        handle.logical = row.source_st;
        handle.ty = row.source_ty;
        handle.value_id = row.source_value_id;
    }
    if (projected && !DSL_Runtime_Interface_Validate_PU(scan.pu, scan.diagnostic))
        return DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "runtime representation disagrees with physical ABI");
    return TRUE;
}

/* Copy completed POD facts into the caller's real owner frame. */
static DSL_INTERFACE_FACT *
DSL_if_copy(const DSL_IF_FACTS &facts, MEM_POOL *pool)
{
    if (facts.empty())
        return NULL;
    DSL_INTERFACE_FACT *copy = TYPE_MEM_POOL_ALLOC_N(DSL_INTERFACE_FACT, pool, facts.size());
    memcpy(copy, &facts[0], facts.size() * sizeof(DSL_INTERFACE_FACT));
    return copy;
}

/* One explicit pool/frame owns all scratch. Containers die before pool pop;
 * output publication is the final successful operation, never a partial proof. */
DSL_INTERFACE_STATUS
DSL_executable_interface_derive(PU_Info *pu, const WN *boundary, MEM_POOL *pool,
    UINT32 node_limit, DSL_EXECUTABLE_INTERFACE *result, FILE *diagnostic)
{
    if (!DSL_if_owner(pu) || boundary == NULL || WN_operator(boundary) != OPR_BLOCK ||
        pool == NULL || pool == Malloc_Mem_Pool || result == NULL || node_limit == 0) {
        if (diagnostic != NULL) fputs("DSL-INTERFACE: invalid owner, boundary or pool request\n", diagnostic);
        return DSL_INTERFACE_INVALID;
    }
    MEM_POOL scratch;
    MEM_POOL_Initialize(&scratch, "executable interface scratch", TRUE);
    MEM_POOL_Push(&scratch);
    DSL_INTERFACE_STATUS status;
    {
        DSL_IF_SCAN scan(pu, boundary, node_limit, &scratch, diagnostic);
        scan.symbols = TYPE_MEM_POOL_ALLOC_N(DSL_IF_SYMBOL, &scratch, scan.symbol_count);
        memset(scan.symbols, 0, scan.symbol_count * sizeof(DSL_IF_SYMBOL));
        if (DSL_if_symbols(scan) && DSL_if_walk(scan, WN_func_body(PU_Info_tree_ptr(pu)), FALSE, 0)) {
            if (scan.boundary_count != 1)
                DSL_if_refuse(scan, DSL_INTERFACE_INVALID, "boundary is not uniquely attached to this executable PU");
            else {
                // A source representation must not coexist with its live handle.
                BOOL mixed = FALSE;
                for (UINT32 i = 1; i < scan.symbol_count; ++i)
                    if (scan.symbols[i].logical != make_ST_IDX(i, CURRENT_SYMTAB) &&
                        scan.symbols[ST_IDX_index(scan.symbols[i].logical)].definition_count != 0)
                        mixed = TRUE;
                if (mixed)
                    DSL_if_refuse(scan, DSL_INTERFACE_UNSUPPORTED, "mixed source/handle definitions need representation proof");
                else if (DSL_if_flow(scan)) {
                    DSL_EXECUTABLE_INTERFACE completed = {PU_Info_proc_sym(pu), boundary,
                        DSL_if_copy(scan.inputs, pool), (UINT32)scan.inputs.size(),
                        DSL_if_copy(scan.results, pool), (UINT32)scan.results.size(),
                        DSL_if_copy(scan.escapes, pool), (UINT32)scan.escapes.size()};
                    *result = completed;
                }
            }
        }
        status = scan.status;
    }
    MEM_POOL_Pop(&scratch);
    MEM_POOL_Delete(&scratch);
    return status;
}
