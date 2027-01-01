// Describe RV64 target options inside the shared option parser.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "config_targ_opt.h"

char *ABI_Name = NULL;
char *ISA_Name = NULL;
BOOL RISCV_Zihintpause = FALSE;
char *Processor_Name = NULL;
static char *Platform_Name = NULL;
INT32 Requested_FPRs = 0;  // Unspecified until an explicit -TARG:fp_regs.
INT16 Target_FPRs = 0;
BOOL Pure_ABI = TRUE;
BOOL Force_Memory_Dismiss = FALSE;
BOOL Force_Page_Zero = FALSE;
BOOL Force_SMM = FALSE;
BOOL Force_FP_Precise_Mode = FALSE;
BOOL Flush_To_Zero = FALSE;
BOOL Madd_Allowed = FALSE;
BOOL Force_Jalr = FALSE;
BOOL SYNC_Allowed = FALSE;

static OPTION_DESC Options_TARG[] = {
  { OVK_NAME, OV_VISIBLE, FALSE, "abi", "ab",
    0, 0, 0, &ABI_Name, NULL, "Select LP64 or LP64D" },
  { OVK_NAME, OV_VISIBLE, FALSE, "isa", "is",
    0, 0, 0, &ISA_Name, NULL, "Select RV64IM, RV64IMA, RV64IMAFDC, RV64GC, RV64GCV, RV64GZK, or RV64GC with Zicbom, Zicbop, or Zicboz" },
  { OVK_NAME, OV_VISIBLE, FALSE, "processor", "pr",
    0, 0, 0, &Processor_Name, NULL, "Select the generic processor" },
  { OVK_INT32, OV_INTERNAL, FALSE, "fp_regs", "fp_r",
    32, 16, 32, &Requested_FPRs, NULL, "Limit the FP register budget to 16 or 32" },
  { OVK_BOOL, OV_INTERNAL, FALSE, "zihintpause", "",
    0, 0, 0, &RISCV_Zihintpause, NULL, "Allow the PAUSE mnemonic for Zihintpause" },
  { OVK_COUNT }
};
