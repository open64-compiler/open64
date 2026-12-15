// Expose the RV64 register-class hooks used by shared CG and allocation.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RISCV64_REGISTER_TARG_INCLUDED
#define RISCV64_REGISTER_TARG_INCLUDED

#include "targ_abi_properties.h"

// LP64 assigns ordinary GPRs. There is no stacked register window.
inline BOOL REGISTER_Has_Stacked_Registers(ISA_REGISTER_CLASS)
{
  return FALSE;
}

// RV64IM has no hardware register rotation.
inline BOOL REGISTER_Has_Rotating_Registers(ISA_REGISTER_CLASS)
{
  return FALSE;
}

// No physical register belongs to a rotating bank.
inline BOOL REGISTER_Is_Rotating(ISA_REGISTER_CLASS, REGISTER)
{
  return FALSE;
}

// There are no rotating registers to exclude from an allocation grant.
inline REGISTER_SET REGISTER_Get_Requested_Rotating_Registers(ISA_REGISTER_CLASS)
{
  return REGISTER_SET_EMPTY_SET;
}

// Integer comparisons and branches do not use a predicate register class.
inline BOOL Is_Predicate_REGISTER_CLASS(ISA_REGISTER_CLASS)
{
  return FALSE;
}

#endif
