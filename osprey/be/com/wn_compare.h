/* Copyright (C) 2026 Open64 Project */

/* Read-only backend WN comparison shared by LNO address matching and VHO
 * selected-body verification. No phase maps, optimization policy or native
 * IR mutation. Design: doc/AI-COMPILER-LNO-VHO-MP01-IMPLEMENTATION-v0.1.md. */
#ifndef be_wn_compare_INCLUDED
#define be_wn_compare_INCLUDED

#include <stdio.h>
#include "defs.h"
#include "wn.h"

/* Transient dispositions, never persisted or used as numerical permission. */
enum BE_WN_COMPARE_RESULT {
    BE_WN_COMPARE_EQUAL,
    BE_WN_COMPARE_DIFFERENT,
    BE_WN_COMPARE_UNSUPPORTED,
    BE_WN_COMPARE_MALFORMED,
    BE_WN_COMPARE_LIMIT
};

/* Compare ordinary expression kids with the legacy recursive WN_Equiv
 * contract, including opaque BLOCK kids of statement-bearing expressions.
 * Root expressions and live symbol/type context are caller prerequisites.
 * Borrow inputs; change no tree/map/PU state. Reject repeated nodes and DSL
 * opcode payloads, whose semantic equality this API cannot establish.
 * A zero node limit preserves the caller's unbounded legacy policy; a positive
 * limit bounds visited node pairs. Diagnostics are emitted only to the supplied
 * stream. Only EQUAL grants structural equality, never alias equivalence. */
extern "C" BE_WN_COMPARE_RESULT BE_WN_compare_expressions
    (WN *left, WN *right, FILE *diagnostic = NULL, UINT64 node_limit = 0);

/* Compare complete native statement/expression trees, including ordered BLOCK
 * lists, matching child positions and complete termination. Preserve VHO's
 * repeated-actual-node rejection and also reject repeated expected nodes.
 * Null roots are malformed; paired optional null kids are allowed. Nodes must
 * be readable WNs, not dangling pointers. Local scratch is released on every
 * return; no result survives refusal and no input, map or compiler scope is
 * changed. Limit/diagnostic and semantic restrictions match expression mode. */
extern "C" BE_WN_COMPARE_RESULT BE_WN_compare_trees
    (WN *left, WN *right, FILE *diagnostic = NULL, UINT64 node_limit = 0);

#endif /* be_wn_compare_INCLUDED */
