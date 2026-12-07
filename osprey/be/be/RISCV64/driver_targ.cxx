// Initialize backend target information from the resolved RV64 ISA and ABI.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "config.h"
#include "errors.h"
#include "ti_init.h"

// Install the tuple validated by Configure_Target into the shared tables
// before the backend creates machine operations or loads CG.
void Initialize_Targ_Info(void)
{
  FmtAssert(Target == TARGET_generic &&
            ((Target_ABI == ABI_lp64d &&
              (Target_ISA == TARGET_ISA_rv64gc || Target_ISA == TARGET_ISA_rv64gcv)) ||
             (Target_ABI == ABI_lp64 &&
              (Target_ISA == TARGET_ISA_rv64im || Target_ISA == TARGET_ISA_rv64ima))),
            ("invalid RV64 target configuration"));
  if (Target_ABI == ABI_lp64d) {
    const ISA_SUBSET subset = Target_ISA == TARGET_ISA_rv64gcv ? ISA_SUBSET_rv64gcv : ISA_SUBSET_rv64gc;
    TI_Initialize(ABI_PROPERTIES_ABI_lp64d, subset, PROCESSOR_generic);
    return;
  }
  const ISA_SUBSET subset = Target_ISA == TARGET_ISA_rv64ima
      ? ISA_SUBSET_rv64ima : ISA_SUBSET_rv64im;
  TI_Initialize(ABI_PROPERTIES_ABI_lp64, subset, PROCESSOR_generic);
}
