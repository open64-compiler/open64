// RV64 has no instruction bundles or stop bits. Keep the shared
// scheduler's operation sequence intact. See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "cg_swp.h"
#include "cg_swp_bundle.h"

void SWP_Bundle(SWP_OP_vector &, bool) {}
void SWP_Dont_Bundle(SWP_OP_vector &) {}
void SWP_Undo_Bundle(SWP_OP_vector &, BB *) {}
void Insert_Stop_Bits(BB *) {}
