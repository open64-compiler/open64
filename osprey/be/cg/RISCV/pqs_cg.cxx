// Provide the RV64 bridge for CG predicate queries in the absence of general predication.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "errors.h"
#include "pqs_cg.h"

BOOL PQS_disabled = TRUE;

// Shared CG may ask for a new predicate analysis at a region boundary.
// No manager or predicate lifetime is needed for RV64IM.
void PQSCG_init(BB *) {}
void PQSCG_reinit(BB *) {}
void PQSCG_term() {}
BOOL PQSCG_pqs_valid() { return FALSE; }

// Without predicate information, report only provable inclusion. Keep the
// identity and set membership answers that SimpLight uses without a manager.
BOOL PQSCG_is_subset_of(PQS_TN first, PQS_TN second)
{
  return first == second;
}

BOOL PQSCG_is_subset_of(PQS_TN first, PQS_TN_SET &second)
{
  return second.Is_Subset(first);
}

BOOL PQSCG_is_subset_of(PQS_TN_SET &first, PQS_TN_SET &second)
{
  return second.Is_Subset(first);
}

// RV64 register results use the ordinary OP definition contract.
BOOL PQSCG_sets_results_if_qual_true(PQS_OP op)
{
  return !OP_cond_def(op);
}
