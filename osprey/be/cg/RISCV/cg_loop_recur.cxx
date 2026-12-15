// RV64 relies on shared loop unrolling and has no recurrence rewrite
// for the baseline processor. See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "cg_loop.h"
#include "cg_loop_recur.h"

void Fix_Recurrences_Before_Unrolling(CG_LOOP &) {}
void Fix_Recurrences_After_Unrolling(CG_LOOP &) {}
