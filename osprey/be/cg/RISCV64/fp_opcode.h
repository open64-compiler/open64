// Map scalar F/D WHIRL arithmetic to the target opcodes used by RV64 CG.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef RV64_FP_OPCODE_INCLUDED
#define RV64_FP_OPCODE_INCLUDED

// Select the scalar F/D opcode shared by the two ABI boundary paths.
static inline TOP RV64_Floating_Binary_TOP(OPCODE opcode)
{
  const TYPE_ID type = OPCODE_rtype(opcode);
  if (type != MTYPE_F4 && type != MTYPE_F8) {
    return TOP_UNDEFINED;
  }
  const bool single = type == MTYPE_F4;
  switch (OPCODE_operator(opcode)) {
    case OPR_ADD: return single ? TOP_fadd_s : TOP_fadd_d;
    case OPR_SUB: return single ? TOP_fsub_s : TOP_fsub_d;
    case OPR_MPY: return single ? TOP_fmul_s : TOP_fmul_d;
    case OPR_DIV: return single ? TOP_fdiv_s : TOP_fdiv_d;
    default: return TOP_UNDEFINED;
  }
}

#endif
