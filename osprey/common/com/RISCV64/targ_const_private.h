// Declare RV64 target constant conventions within common/com.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RISCV64_TARG_CONST_PRIVATE_INCLUDED
#define RISCV64_TARG_CONST_PRIVATE_INCLUDED

// Shared lowering and the RV64 scalar constant implementation must use
// the same field accessors for the existing TCON record.
#include "../ppc32/targ_const_private.h"

#endif
