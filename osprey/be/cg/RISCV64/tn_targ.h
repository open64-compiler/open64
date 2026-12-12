// Expose RV64 target-number queries over the shared TN representation.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RISCV64_TN_TARG_INCLUDED
#define RISCV64_TN_TARG_INCLUDED

// A materialized condition is an integer value in a GPR.
inline TN *Gen_Predicate_TN()
{
  return Gen_Register_TN(ISA_REGISTER_CLASS_integer, 4);
}

// RV64IM has no floating-point condition registers.
inline BOOL TN_is_fcc_register(const TN *)
{
  return FALSE;
}

// Multiply and divide results use GPRs, with no HI/LO register pair.
inline TN *Hilo_TN()
{
  return NULL;
}

#endif
