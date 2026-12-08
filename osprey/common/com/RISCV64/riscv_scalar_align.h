// Share the RV64 scalar alignment policy between the driver and frontend.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RISCV_SCALAR_ALIGN_INCLUDED
#define RISCV_SCALAR_ALIGN_INCLUDED

/* Generic RV64 uses the slow scalar access policy of GCC's Rocket tune.
   Record explicit strictness separately from the effective ELF setting. */
typedef enum {
  RV64_SCALAR_ALIGN_DEFAULT,
  RV64_SCALAR_ALIGN_STRICT,
  RV64_SCALAR_ALIGN_RELAXED
} RV64_SCALAR_ALIGNMENT;

/* Return the frontend's predefine for the selected generic scalar policy. */
static inline const char *
RV64_Scalar_Alignment_Macro(RV64_SCALAR_ALIGNMENT alignment)
{
  return alignment == RV64_SCALAR_ALIGN_STRICT
      ? "__riscv_misaligned_avoid=1" : "__riscv_misaligned_slow=1";
}

/* The generic default avoids unaligned scalar machine accesses. */
static inline int
RV64_Allow_Unaligned_Scalar(RV64_SCALAR_ALIGNMENT alignment)
{
  return alignment == RV64_SCALAR_ALIGN_RELAXED;
}

#endif
