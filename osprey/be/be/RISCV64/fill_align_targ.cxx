// Supply the RV64 backend's text alignment and padding hooks.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"

// Provide generic fill/align pragma defaults. The cache line values are
// policy defaults for this generic processor, not properties of RV64IM.
void Fill_Align_Initialize_Parameters(INT *l1_size, INT *l2_size, INT *page_size)
{
  *l1_size = 64;
  *l2_size = 64;
  *page_size = 4096;
}
