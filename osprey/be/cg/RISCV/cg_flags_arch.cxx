// RV64 does not form predicated hyperblocks. The shared option table
// still exposes the target defaults. See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "cg_flags.h"

BOOL HB_loops_with_exits = FALSE;
BOOL HB_complex_non_loop = FALSE;
