#include "defs.h"
#include "config.h"
#include "errors.h"
#include "ti_init.h"
#include "targ_sim.h"

// Install the validated ABI and ISA independently in the generated tables
// before the backend creates machine operations or loads CG. RV64IMAFDC
// and RV64GZK share the scalar tables for implemented IMAFD operations.
// CG uses the architectural profile to control compressed output.
// The scalar CORE-V subsets each select their matching scheduling table.
// RV32 GC extensions reuse the native scalar scheduling model. Crypto
// spellings admit the frontend feature; implemented scalar TOPs use GC.
void Initialize_Targ_Info(void)
{
  FmtAssert(Target == TARGET_generic &&
            ((Is_Target_32bit() && RISCV_Is_RV32_ISA(Target_ISA)) ||
             (Target_ABI == ABI_lp64e && Target_ISA == TARGET_ISA_rv64em) ||
             (Target_ABI == ABI_lp64f && Target_ISA == TARGET_ISA_rv64imf) ||
             (Target_ABI == ABI_lp64d && RV64_Has_FD(Target_ISA)) ||
             (Target_ABI == ABI_lp64 &&
              (Target_ISA == TARGET_ISA_rv64i || Target_ISA == TARGET_ISA_rv64ia ||
               Target_ISA == TARGET_ISA_rv64im || Target_ISA == TARGET_ISA_rv64ima ||
               Target_ISA == TARGET_ISA_rv64imac ||
               (RV64_Has_FD(Target_ISA) && Target_ISA != TARGET_ISA_rv64gcv)))),
            ("invalid RISC-V target configuration"));
  ISA_SUBSET subset = ISA_SUBSET_rv64im;
  switch (Target_ISA) {
    case TARGET_ISA_rv32e: subset = ISA_SUBSET_rv32e; break;
    case TARGET_ISA_rv32em: subset = ISA_SUBSET_rv32em; break;
    case TARGET_ISA_rv64em: subset = ISA_SUBSET_rv64em; break;
    case TARGET_ISA_rv32if: subset = ISA_SUBSET_rv32if; break;
    case TARGET_ISA_rv32imaf: subset = ISA_SUBSET_rv32imaf; break;
    case TARGET_ISA_rv64imf: subset = ISA_SUBSET_rv64imf; break;
    case TARGET_ISA_rv32i: subset = ISA_SUBSET_rv32i; break;
    case TARGET_ISA_rv32i_xcvalu: subset = ISA_SUBSET_rv32i_xcvalu; break;
    case TARGET_ISA_rv32i_xcvmac: subset = ISA_SUBSET_rv32i_xcvmac; break;
    case TARGET_ISA_rv32i_xcvelw: subset = ISA_SUBSET_rv32i_xcvelw; break;
    case TARGET_ISA_rv32imac: subset = ISA_SUBSET_rv32imac; break;
    case TARGET_ISA_rv32gc:
    case TARGET_ISA_rv32gc_zknd:
    case TARGET_ISA_rv32gc_zkne:
    case TARGET_ISA_rv32gc_zksed: subset = ISA_SUBSET_rv32gc; break;
    case TARGET_ISA_rv32gc_zicbom: subset = ISA_SUBSET_rv32gc_zicbom; break;
    case TARGET_ISA_rv32gc_zicbop: subset = ISA_SUBSET_rv32gc_zicbop; break;
    case TARGET_ISA_rv32gc_zicboz: subset = ISA_SUBSET_rv32gc_zicboz; break;
    case TARGET_ISA_rv32gc_zbkb: subset = ISA_SUBSET_rv32gc_zbkb; break;
    case TARGET_ISA_rv64gc_zknd:
    case TARGET_ISA_rv64gc_zkne:
    case TARGET_ISA_rv64gc_zksed: subset = ISA_SUBSET_rv64gc; break;
    case TARGET_ISA_rv64i: subset = ISA_SUBSET_rv64i; break;
    case TARGET_ISA_rv64ia: subset = ISA_SUBSET_rv64ia; break;
    case TARGET_ISA_rv64ima: subset = ISA_SUBSET_rv64ima; break;
    // C has no separate TOPs. The assembler may compress base instructions.
    case TARGET_ISA_rv64imac: subset = ISA_SUBSET_rv64ima; break;
    case TARGET_ISA_rv64imafdc:
    case TARGET_ISA_rv64gzk:
    case TARGET_ISA_rv64gc: subset = ISA_SUBSET_rv64gc; break;
    case TARGET_ISA_rv64gcv: subset = ISA_SUBSET_rv64gcv; break;
    case TARGET_ISA_rv64gc_zicbom: subset = ISA_SUBSET_rv64gc_zicbom; break;
    case TARGET_ISA_rv64gc_zicbop: subset = ISA_SUBSET_rv64gc_zicbop; break;
    case TARGET_ISA_rv64gc_zicboz: subset = ISA_SUBSET_rv64gc_zicboz; break;
    case TARGET_ISA_rv64gc_zbb: subset = ISA_SUBSET_rv64gc_zbb; break;
    case TARGET_ISA_rv64gc_zbkb: subset = ISA_SUBSET_rv64gc_zbkb; break;
    // Existing A-extension sequences are valid on the stronger memory model.
    case TARGET_ISA_rv64gc_ztso: subset = ISA_SUBSET_rv64gc; break;
    default: break;
  }
  ABI_PROPERTIES_ABI abi = ABI_PROPERTIES_ABI_lp64;
  if (Target_ABI == ABI_ilp32e) abi = ABI_PROPERTIES_ABI_ilp32e;
  if (Target_ABI == ABI_lp64e) abi = ABI_PROPERTIES_ABI_lp64e;
  if (Target_ABI == ABI_ilp32f) abi = ABI_PROPERTIES_ABI_ilp32f;
  if (Target_ABI == ABI_lp64f) abi = ABI_PROPERTIES_ABI_lp64f;
  if (Target_ABI == ABI_ilp32) abi = ABI_PROPERTIES_ABI_ilp32;
  if (Target_ABI == ABI_ilp32d) abi = ABI_PROPERTIES_ABI_ilp32d;
  if (Target_ABI == ABI_lp64d) abi = ABI_PROPERTIES_ABI_lp64d;
  PROCESSOR processor = PROCESSOR_generic;
  if (subset == ISA_SUBSET_rv32i_xcvalu) processor = PROCESSOR_generic_xcvalu;
  if (subset == ISA_SUBSET_rv32i_xcvmac) processor = PROCESSOR_generic_xcvmac;
  if (subset == ISA_SUBSET_rv32i_xcvelw) processor = PROCESSOR_generic_xcvelw;
  if (subset == ISA_SUBSET_rv64gc_zbkb || subset == ISA_SUBSET_rv32gc_zbkb) processor = PROCESSOR_generic_zbkb;
  // Both widths share the same prefetch TOPs. Keep the requested ISA
  // for legality and use the Zicbop machine for resource reservations.
  if (subset == ISA_SUBSET_rv64gc_zicbop || subset == ISA_SUBSET_rv32gc_zicbop)
    processor = PROCESSOR_generic_zicbop;
  TI_Initialize(abi, subset, processor);
  Init_Targ_Sim();
}
