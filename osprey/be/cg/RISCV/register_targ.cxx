// Map RV64 operand machine types and PREGs into target register classes.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "errors.h"
#include "mtypes.h"
#include "register.h"
#include "config.h"
#include "config_targ.h"

mISA_REGISTER_CLASS Mtype_RegClass_Map[MTYPE_LAST + 1];

// Called by REGISTER_Begin. Map real scalars to FPRs within the selected FLEN and leave
// unsupported machine types unallocatable.
void Init_Mtype_RegClass_Map()
{
  for (INT mtype = 0; mtype <= MTYPE_LAST; ++mtype) {
    Mtype_RegClass_Map[mtype] = ISA_REGISTER_CLASS_UNDEFINED;
  }
  const TYPE_ID integer_types[] = {
    MTYPE_I1, MTYPE_I2, MTYPE_I4, MTYPE_I8,
    MTYPE_U1, MTYPE_U2, MTYPE_U4, MTYPE_U8,
    MTYPE_A4, MTYPE_A8
  };
  for (UINT index = 0; index < sizeof(integer_types) / sizeof(integer_types[0]); ++index) {
    Mtype_RegClass_Map[integer_types[index]] = ISA_REGISTER_CLASS_integer;
  }
  if (RISCV_Has_Single(Target_ISA) || RV64_Has_FD(Target_ISA)) {
    Mtype_RegClass_Map[MTYPE_F4] = ISA_REGISTER_CLASS_float;
  }
  if (RV64_Has_FD(Target_ISA)) {
    Mtype_RegClass_Map[MTYPE_F8] = ISA_REGISTER_CLASS_float;
  }
}
