// Guard the shared if-conversion hook boundaries on RV64. The baseline
// target has no general instruction predication.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "errors.h"
#include "cgexp.h"
#include "cgexp_internals.h"

void Exp_Pred_Set(TN *, TN *, INT, OPS *)
{
  FmtAssert(FALSE, ("RV64 cannot set general execution predicates"));
}

void Exp_True_False_Preds_For_Block(BB *, TN *&, TN *&)
{
  FmtAssert(FALSE, ("RV64 cannot predicate a basic block"));
}

void Exp_Generic_Pred_Calc(TN *, TN *, COMPARE_TYPE, TN *, OPS *)
{
  FmtAssert(FALSE, ("RV64 cannot combine general execution predicates"));
}

void HB_Reinit_Pred()
{
  // There is no target predicate state to reset between hyperblocks.
}
