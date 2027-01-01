// Implement mapped-WHIRL ELF identity and ABI checks for RISC-V.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "rv64_whirl_elf.h"
#include "defs.h"
#include "config_targ.h"
#include "config_elf_targ.h"
#include "errors.h"

// Check the ELF64 ABI flags against the configured register convention.
// A configured phase owns the ISA. Standalone readers retain the legacy
// default ISA for the header's ABI because that header contains no ISA.
void Config_Target_From_ELF(Elf64_Word flags, BOOL *is_64bit, INT *isa)
{
  const TARGET_ABI abi = flags == RV64_WHIRL_SINGLE_FLAGS ? ABI_lp64f :
      flags == RV64_WHIRL_RVE_FLAGS ? ABI_lp64e :
      flags == RV64_WHIRL_FLAGS ? ABI_lp64 :
      flags == RV64_WHIRL_LP64D_FLAGS ? ABI_lp64d : ABI_UNDEF;
  *is_64bit = TRUE;
  if (abi == ABI_UNDEF || (Target_ABI != ABI_UNDEF && Target_ABI != abi)) {
    *isa = TARGET_ISA_UNDEF;
  } else {
    *isa = Target_ISA != TARGET_ISA_UNDEF ? Target_ISA :
        abi == ABI_lp64e ? TARGET_ISA_rv64em :
        abi == ABI_lp64f ? TARGET_ISA_rv64imf :
        abi == ABI_lp64d ? TARGET_ISA_rv64gc : TARGET_ISA_rv64im;
  }
}

// ELF32 uses the same float-ABI flags as ELF64. The configured phase
// supplies the selected subset; standalone tools use the ABI's base ISA.
void RISCV_Config_Target_From_ELF32(Elf64_Word flags, BOOL *is_64bit, INT *isa)
{
  *is_64bit = FALSE;
  const TARGET_ABI abi = flags == RV64_WHIRL_SINGLE_FLAGS ? ABI_ilp32f :
      flags == RV64_WHIRL_RVE_FLAGS ? ABI_ilp32e :
      flags == RV64_WHIRL_FLAGS ? ABI_ilp32 :
      flags == RV64_WHIRL_LP64D_FLAGS ? ABI_ilp32d : ABI_UNDEF;
  if (abi == ABI_UNDEF || (Target_ABI != ABI_UNDEF && Target_ABI != abi)) {
    *isa = TARGET_ISA_UNDEF;
  } else {
    *isa = RISCV_Is_RV32_ISA(Target_ISA) ? Target_ISA :
        abi == ABI_ilp32e ? TARGET_ISA_rv32e :
        abi == ABI_ilp32f ? TARGET_ISA_rv32if :
        abi == ABI_ilp32d ? TARGET_ISA_rv32gc : TARGET_ISA_rv32i;
  }
}

// The existing mapped-image writer owns EI_CLASS and the section layout.
// Encode the register convention independently of the available instructions.
Elf32_Word Config_ELF_From_Target(BOOL is_64bit, BOOL old_abi, INT isa)
{
  // XLEN is carried by EI_CLASS. Use psABI float and RVE bits without
  // changing the WHIRL payload layout or legacy soft/double encodings.
  FmtAssert(!old_abi && is_64bit == Is_Target_64bit() &&
            is_64bit != RISCV_Is_RV32_ISA(isa), ("RISC-V ELF profile width mismatch"));
  if (RISCV_Single_ABI()) return RV64_WHIRL_SINGLE_FLAGS;
  if (RISCV_Embedded_ABI()) return RV64_WHIRL_RVE_FLAGS;
  if (!is_64bit) {
    FmtAssert(!old_abi && RISCV_Is_RV32_ISA(isa) && Is_Target_32bit(),
              ("ELF32 RISC-V WHIRL requires an RV32 ILP32/ILP32D profile"));
    return Target_ABI == ABI_ilp32d ? RV64_WHIRL_LP64D_FLAGS : RV64_WHIRL_FLAGS;
  }
  FmtAssert(!old_abi && (isa == TARGET_ISA_rv64i || isa == TARGET_ISA_rv64ia ||
                                   isa == TARGET_ISA_rv64im || isa == TARGET_ISA_rv64ima ||
                                   isa == TARGET_ISA_rv64imac ||
                                   RV64_Has_FD(isa)) &&
            (Target_ABI == ABI_lp64 || Target_ABI == ABI_lp64d),
            ("RV64 WHIRL requires a supported LP64 ABI"));
  return Target_ABI == ABI_lp64d ? RV64_WHIRL_LP64D_FLAGS : RV64_WHIRL_FLAGS;
}

// Supply the RISC-V machine identity to the mapped-image writer.
Elf32_Half Get_Elf_Target_Machine(void)
{
  return RV64_WHIRL_MACHINE;
}
