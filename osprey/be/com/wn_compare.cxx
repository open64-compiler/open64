/* Copyright (C) 2026 Open64 Project */

/* One backend implementation of MP01's legacy expression and checked tree
 * comparisons, reusing WN_Equiv rather than a new algebraic equality engine.
 * Scope: borrowed native trees only. No LNO/VHO/global state or IR mutation.
 * Design: doc/AI-COMPILER-LNO-VHO-MP01-IMPLEMENTATION-v0.1.md. */
#include <set>
#include <vector>
#include "wn_compare.h"

/* Work items retain kid-versus-BLOCK-list traversal without native annotations. */
struct BE_WN_COMPARE_FRAME {
    WN *left;
    WN *right;
    BOOL siblings;

    /* Borrow a pair for this invocation; list following is explicit, not
     * inferred from a node's physical next/prev fields. */
    inline BE_WN_COMPARE_FRAME(WN *lhs, WN *rhs, BOOL follow_siblings)
        : left(lhs), right(rhs), siblings(follow_siblings) {}
};

/* Return one owned disposition; caller-controlled diagnostics carry no
 * trace-schema or optimization-selection authority. */
static BE_WN_COMPARE_RESULT
BE_WN_compare_report(BE_WN_COMPARE_RESULT result, const char *reason,
    FILE *diagnostic)
{
    if (diagnostic != NULL)
        fprintf(diagnostic, "BE_WN_COMPARE %u %s\n", (unsigned)result, reason);
    return result;
}

/* Centralize node/kid comparison and bounded, nonrecursive traversal. BLOCK
 * lists are visible only in tree mode, preserving the legacy address helper's
 * kid-only contract. Repetition is a structural refusal, not equivalence. */
static BE_WN_COMPARE_RESULT
BE_WN_compare(WN *left, WN *right, BOOL statements, FILE *diagnostic,
    UINT64 node_limit)
{
    if (left == NULL || right == NULL)
        return BE_WN_compare_report(BE_WN_COMPARE_MALFORMED, "null_root", diagnostic);
    if (!statements &&
        (!OPCODE_is_expression(WN_opcode(left)) ||
         !OPCODE_is_expression(WN_opcode(right))))
        return BE_WN_compare_report(BE_WN_COMPARE_UNSUPPORTED, "expression_root", diagnostic);

    std::vector<BE_WN_COMPARE_FRAME> pending;
    std::set<WN *> seen_left;
    std::set<WN *> seen_right;
    UINT64 visited = 0;
    pending.push_back(BE_WN_COMPARE_FRAME(left, right, FALSE));
    while (!pending.empty()) {
        BE_WN_COMPARE_FRAME frame = pending.back();
        pending.pop_back();
        WN *lhs = frame.left;
        WN *rhs = frame.right;
        if (lhs == NULL || rhs == NULL) {
            if (lhs == rhs)
                continue;
            return BE_WN_compare_report(BE_WN_COMPARE_DIFFERENT, "missing_node", diagnostic);
        }
        if (!seen_left.insert(lhs).second || !seen_right.insert(rhs).second)
            return BE_WN_compare_report(BE_WN_COMPARE_MALFORMED, "repeated_node", diagnostic);
        if (node_limit != 0 && visited >= node_limit)
            return BE_WN_compare_report(BE_WN_COMPARE_LIMIT, "node_limit", diagnostic);
        ++visited;

        /* Physical node fields alone do not establish logical DSL equality. */
        if (DSL_WN_Has_Opcode(lhs) || DSL_WN_Has_Opcode(rhs))
            return BE_WN_compare_report(BE_WN_COMPARE_UNSUPPORTED, "logical_opcode", diagnostic);
        if (!WN_Equiv(lhs, rhs))
            return BE_WN_compare_report(BE_WN_COMPARE_DIFFERENT, "node_fields", diagnostic);

        /* Follow a statement list only when its parent BLOCK requested it.
         * Kid traversal then runs before the next sibling through stack order. */
        if (frame.siblings) {
            if (!OPCODE_has_next_prev(WN_opcode(lhs)) ||
                !OPCODE_has_next_prev(WN_opcode(rhs)))
                return BE_WN_compare_report(BE_WN_COMPARE_MALFORMED, "block_member", diagnostic);
            pending.push_back(BE_WN_COMPARE_FRAME(WN_next(lhs), WN_next(rhs), TRUE));
        }
        if (statements && WN_operator(lhs) == OPR_BLOCK) {
            pending.push_back(BE_WN_COMPARE_FRAME(WN_first(lhs), WN_first(rhs), TRUE));
        } else {
            for (INT kid = WN_kid_count(lhs) - 1; kid >= 0; --kid)
                pending.push_back(BE_WN_COMPARE_FRAME(WN_kid(lhs, kid), WN_kid(rhs, kid), FALSE));
        }
    }
    return BE_WN_compare_report(BE_WN_COMPARE_EQUAL, "equal", diagnostic);
}

/* Keep the expression entry point's legacy traversal policy independent of
 * the phase invoking it; all comparison mechanics stay in the shared core. */
extern "C" BE_WN_COMPARE_RESULT
BE_WN_compare_expressions(WN *left, WN *right, FILE *diagnostic, UINT64 node_limit)
{
    return BE_WN_compare(left, right, FALSE, diagnostic, node_limit);
}

/* Selected-body verification uses the same core with ordered BLOCK traversal;
 * it never synthesizes an expected body or repairs the caller's input. */
extern "C" BE_WN_COMPARE_RESULT
BE_WN_compare_trees(WN *left, WN *right, FILE *diagnostic, UINT64 node_limit)
{
    return BE_WN_compare(left, right, TRUE, diagnostic, node_limit);
}
