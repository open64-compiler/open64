// Expose RV64 OP traits within the shared machine-operation interface.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RISCV64_OP_TARG_INCLUDED
#define RISCV64_OP_TARG_INCLUDED

#define OP_COPY_OPND 0
#define OP_PREDICATE_OPND 0

// CORE-V read/write destinations stay tied when shared allocation spills.
inline BOOL OP_same_res(OP *op)
{
  return TOP_is_same_res(OP_code(op));
}

// There are no predicate registers to save.
inline BOOL OP_save_predicates(OP *)
{
  return FALSE;
}

// There are no predicate registers to restore.
inline BOOL OP_restore_predicates(OP *)
{
  return FALSE;
}

#endif
