#include "defs.h"
#include "config.h"
#include "errors.h"
#include "ti_init.h"

// Install the validated ABI and ISA independently in the generated tables
// before the backend creates machine operations or loads CG. RV64IMAFDC
// shares the scalar instruction tables because they have no Zifencei TOP.
void Initialize_Targ_Info(void)
{
  FmtAssert(Target == TARGET_generic &&
            ((Target_ABI == ABI_lp64d && RV64_Has_FD(Target_ISA)) ||
             (Target_ABI == ABI_lp64 &&
              (Target_ISA == TARGET_ISA_rv64im || Target_ISA == TARGET_ISA_rv64ima ||
               Target_ISA == TARGET_ISA_rv64imafdc || Target_ISA == TARGET_ISA_rv64gc))),
            ("invalid RV64 target configuration"));
  ISA_SUBSET subset = ISA_SUBSET_rv64im;
  switch (Target_ISA) {
    case TARGET_ISA_rv64ima: subset = ISA_SUBSET_rv64ima; break;
    case TARGET_ISA_rv64imafdc:
    case TARGET_ISA_rv64gc: subset = ISA_SUBSET_rv64gc; break;
    case TARGET_ISA_rv64gcv: subset = ISA_SUBSET_rv64gcv; break;
    default: break;
  }
  const ABI_PROPERTIES_ABI abi = Target_ABI == ABI_lp64d
      ? ABI_PROPERTIES_ABI_lp64d : ABI_PROPERTIES_ABI_lp64;
  TI_Initialize(abi, subset, PROCESSOR_generic);
}
