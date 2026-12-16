// Keep the shared EBO transformations and the ordinary RV64 copy test.
// Architecture-specific peepholes are absent from the baseline processor.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.
#include "defs.h"
#include "cgir.h"
#include "cgtarget.h"
#include "ebo.h"
#include "ebo_info.h"
#include "ebo_special.h"

INT EBO_Copy_Operand(OP *op) { return CGTARG_Copy_Operand(op); }
BOOL EBO_Can_Merge_Into_Offset(OP *) { return FALSE; }
void EBO_Special_Finish() {}

BOOL delete_duplicate_op(OP *, EBO_TN_INFO **, EBO_OP_INFO *) { return FALSE; }
BOOL delete_subset_mem_op(OP *, EBO_TN_INFO **, EBO_OP_INFO *, INT64, INT64) { return FALSE; }
BOOL combine_adjacent_loads(OP *, EBO_TN_INFO **, EBO_OP_INFO *, INT64, INT64) { return FALSE; }
BOOL delete_reload_across_dependency(OP *, EBO_TN_INFO **, EBO_OP_INFO *, EBO_OP_INFO *) { return FALSE; }
BOOL Resolve_Conditional_Branch(OP *, TN **) { return FALSE; }
BOOL Fold_Constant_Expression(OP *, TN **, EBO_TN_INFO **) { return FALSE; }
BOOL Constant_Operand0(OP *, TN **, EBO_TN_INFO **) { return FALSE; }
BOOL Constant_Operand1(OP *, TN **, EBO_TN_INFO **) { return FALSE; }
BOOL Special_Sequence(OP *, TN **, EBO_TN_INFO **) { return FALSE; }

#ifdef KEY
// RV64 cache-prefetch hints do not distinguish L1 and L2, so leave the OP
// and the EBO tables untouched when the shared hook asks to combine them.
BOOL Combine_L1_L2_Prefetches(OP *, TN **, EBO_TN_INFO **) { return FALSE; }
#endif
