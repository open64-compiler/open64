#include "defs.h"
#include "config.h"
#include "errors.h"
#include "ti_init.h"

// Install the validated ABI and ISA independently in the generated tables
// before the backend creates machine operations or loads CG. RV64IMAFDC
// and RV64GZK share the scalar tables for implemented IMAFD operations.
// CG uses the architectural profile to control compressed output.
void Initialize_Targ_Info(void)
{
  FmtAssert(Target == TARGET_generic &&
            ((Target_ABI == ABI_lp64d && RV64_Has_FD(Target_ISA)) ||
             (Target_ABI == ABI_lp64 &&
              (Target_ISA == TARGET_ISA_rv64im || Target_ISA == TARGET_ISA_rv64ima ||
               (RV64_Has_FD(Target_ISA) && Target_ISA != TARGET_ISA_rv64gcv)))),
            ("invalid RV64 target configuration"));
  ISA_SUBSET subset = ISA_SUBSET_rv64im;
  switch (Target_ISA) {
    case TARGET_ISA_rv64ima: subset = ISA_SUBSET_rv64ima; break;
    case TARGET_ISA_rv64imafdc:
    case TARGET_ISA_rv64gzk:
    case TARGET_ISA_rv64gc: subset = ISA_SUBSET_rv64gc; break;
    case TARGET_ISA_rv64gcv: subset = ISA_SUBSET_rv64gcv; break;
    case TARGET_ISA_rv64gc_zicbom: subset = ISA_SUBSET_rv64gc_zicbom; break;
    case TARGET_ISA_rv64gc_zicbop: subset = ISA_SUBSET_rv64gc_zicbop; break;
    case TARGET_ISA_rv64gc_zicboz: subset = ISA_SUBSET_rv64gc_zicboz; break;
    case TARGET_ISA_rv64gc_zbb: subset = ISA_SUBSET_rv64gc_zbb; break;
    default: break;
  }
  const ABI_PROPERTIES_ABI abi = Target_ABI == ABI_lp64d
      ? ABI_PROPERTIES_ABI_lp64d : ABI_PROPERTIES_ABI_lp64;
  TI_Initialize(abi, subset, PROCESSOR_generic);
}
