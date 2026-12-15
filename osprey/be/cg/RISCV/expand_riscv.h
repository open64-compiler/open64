// Share RV64 scalar operand normalization across expansion entry points.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#ifndef OPEN64_RISCV_EXPAND_INCLUDED
#define OPEN64_RISCV_EXPAND_INCLUDED

// Return an existing GPR TN or append its literal materialization to ops.
extern TN *RV64_Integral_Operand(TN *operand, TYPE_ID type, OPS *ops);

#endif
