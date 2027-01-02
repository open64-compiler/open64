// Resolve the ISA and ABI for shared RISC-V compiler phases.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <string.h>

#include "defs.h"
#include "config.h"
#include "config_targ_opt.h"
#include "erglob.h"
#include "tracing.h"

TARGET_ABI Target_ABI = ABI_UNDEF;
TARGET_ISA Target_ISA = TARGET_ISA_UNDEF;
TARGET_PROCESSOR Target = TARGET_UNDEF;

CLASS_INDEX Spill_Int_Mtype = MTYPE_I8, Spill_Float_Mtype = MTYPE_UNKNOWN;
CLASS_INDEX Spill_Int32_Mtype = MTYPE_I4, Spill_Float32_Mtype = MTYPE_UNKNOWN;
CLASS_INDEX Max_Int_Mtype = MTYPE_I8, Max_Uint_Mtype = MTYPE_U8;
CLASS_INDEX Def_Int_Mtype = MTYPE_I4, Def_Uint_Mtype = MTYPE_U4;
BOOL Use_32_Bit_Pointers = FALSE;
INT Pointer_Size = 8;
CLASS_INDEX Pointer_Mtype = MTYPE_U8, Pointer_Mtype2 = MTYPE_U8;
TYPE_ID Pointer_type = MTYPE_U8, Pointer_type2 = MTYPE_U8;
TYPE_ID Boolean_type = MTYPE_I4, Boolean_type2 = MTYPE_I4, Integer_type = MTYPE_I4;
INT Comparison_Result_Size = 4;
CLASS_INDEX Comparison_Result_Mtype = MTYPE_I4;
BOOL Char_Type_Is_Signed = FALSE;
INT16 FP_Exception_Enable_Max = 0, FP_Exception_Enable_Min = 0;
INT16 Symbolic_Debug_Mode = SDM_NONE, Max_Symbolic_Debug_Mode = SDM_NONE;
INT32 Align_Instructions = 0;
BOOL Allow_Word_Aligned_Doubles = FALSE;
BOOL Generate_Position_Independent_Code = FALSE;
BOOL Split_64_Bit_Int_Ops = FALSE, Split_Quad_Ops = FALSE;
BOOL Simulate_32_Bit_Interface = FALSE, No_Quad_Aligned_Branch = FALSE;
BOOL Only_Unsigned_64_Bit_Ops = FALSE, Has_GP_Groups = FALSE;
BOOL Use_Load_Store_Offset = TRUE;
BOOL Eager_Bottom_Load = FALSE, Eager_Ptr_Deref = FALSE, Eager_Null_Ptr_Deref = FALSE;
BOOL ARCH_mask_shift_counts = TRUE, ARCH_generate_nor = FALSE;

BOOL Force_IEEE_Comparisons = TRUE;
BOOL WHIRL_Return_Val_On = TRUE;
BOOL WHIRL_Mldid_Mstid_On = TRUE;
BOOL WHIRL_Return_Info_On = TRUE;

// Describe initialized and deferred target selections in diagnostics.
const char *Abi_Name(TARGET_ABI abi)
{
  switch (abi) {
    case ABI_ilp32e: return "ilp32e";
    case ABI_lp64e: return "lp64e";
    case ABI_ilp32f: return "ilp32f";
    case ABI_lp64f: return "lp64f";
    case ABI_ilp32: return "ilp32";
    case ABI_ilp32d: return "ilp32d";
    case ABI_lp64: return "lp64";
    case ABI_lp64d: return "lp64d";
    default: return "undefined";
  }
}

// Return the configured architectural profile spelling, including for assembly.
const char *Isa_Name(TARGET_ISA isa)
{
  switch (isa) {
    case TARGET_ISA_rv32e: return "rv32e";
    case TARGET_ISA_rv32em: return "rv32em";
    case TARGET_ISA_rv64em: return "rv64em";
    case TARGET_ISA_rv32if: return "rv32if";
    case TARGET_ISA_rv32imaf: return "rv32imaf";
    case TARGET_ISA_rv64imf: return "rv64imf";
    case TARGET_ISA_rv32i: return "rv32i";
    case TARGET_ISA_rv32i_xcvalu: return "rv32i_xcvalu";
    case TARGET_ISA_rv32i_xcvmac: return "rv32i_xcvmac";
    case TARGET_ISA_rv32i_xcvelw: return "rv32i_xcvelw";
    case TARGET_ISA_rv64i: return "rv64i";
    case TARGET_ISA_rv64ia: return "rv64ia";
    case TARGET_ISA_rv64im: return "rv64im";
    case TARGET_ISA_rv64ima: return "rv64ima";
    case TARGET_ISA_rv64imac: return "rv64imac";
    case TARGET_ISA_rv64imafdc: return "rv64imafdc";
    case TARGET_ISA_rv64gc: return "rv64gc";
    case TARGET_ISA_rv64gcv: return "rv64gcv";
    case TARGET_ISA_rv64gzk: return "rv64gzk";
    case TARGET_ISA_rv64gc_zicbom: return "rv64gc_zicbom";
    case TARGET_ISA_rv64gc_zicbop: return "rv64gc_zicbop";
    case TARGET_ISA_rv64gc_zicboz: return "rv64gc_zicboz";
    case TARGET_ISA_rv64gc_zbb: return "rv64gc_zbb";
    case TARGET_ISA_rv64gc_zbkb: return "rv64gc_zbkb";
    case TARGET_ISA_rv64gc_ztso: return "rv64gc_ztso";
    case TARGET_ISA_rv32imac: return "rv32imac";
    case TARGET_ISA_rv32gc: return "rv32gc";
    case TARGET_ISA_rv32gc_zicbom: return "rv32gc_zicbom";
    case TARGET_ISA_rv32gc_zicbop: return "rv32gc_zicbop";
    case TARGET_ISA_rv32gc_zicboz: return "rv32gc_zicboz";
    case TARGET_ISA_rv32gc_zbkb: return "rv32gc_zbkb";
    case TARGET_ISA_rv32gc_zknd: return "rv32gc_zknd";
    case TARGET_ISA_rv32gc_zkne: return "rv32gc_zkne";
    case TARGET_ISA_rv32gc_zksed: return "rv32gc_zksed";
    case TARGET_ISA_rv64gc_zknd: return "rv64gc_zknd";
    case TARGET_ISA_rv64gc_zkne: return "rv64gc_zkne";
    case TARGET_ISA_rv64gc_zksed: return "rv64gc_zksed";
    default: return "undefined";
  }
}

const char *Targ_Name(TARGET_PROCESSOR processor)
{
  return processor == TARGET_generic ? "generic" : "undefined";
}

// Establish byte order while leaving selection deferred for IR consumers.
void Preconfigure_Target(void)
{
  Target_Byte_Sex = LITTLE_ENDIAN;
  Same_Byte_Sex = Target_Byte_Sex == Host_Byte_Sex;
}

// Determine the default ABI for callers that select only an ISA.
static TARGET_ABI Default_ABI(INT isa)
{
  if (isa == TARGET_ISA_rv32e || isa == TARGET_ISA_rv32em) return ABI_ilp32e;
  if (isa == TARGET_ISA_rv64em) return ABI_lp64e;
  if (RISCV_Has_Single(isa)) return RISCV_Is_RV32_ISA(isa) ? ABI_ilp32f : ABI_lp64f;
  if (RISCV_Is_RV32_ISA(isa)) return RV64_Has_FD(isa) ? ABI_ilp32d : ABI_ilp32;
  return RV64_Has_FD(isa) ? ABI_lp64d : ABI_lp64;
}

// Match the MIPS and SL budget choices, subject to the selected ISA.
static BOOL Valid_FPR_Budget(BOOL has_fd)
{
  return Requested_FPRs == 0 ||
         (has_fd && (Requested_FPRs == 16 || Requested_FPRs == 32));
}

// Validate the complete profile before publishing it to shared compiler phases.
// The ISA determines FP capacity and spill widths even under a soft-float ABI.
static BOOL Select_Target_Profile(BOOL is_64bit, INT isa, TARGET_ABI abi)
{
  const bool has_fd = RV64_Has_FD(isa);
  const bool rv32 = RISCV_Is_RV32_ISA(isa);
  // Scalar F instructions may coexist with the integer calling convention.
  const bool supported = abi == Default_ABI(isa) ||
      (isa == TARGET_ISA_rv32imaf && abi == ABI_ilp32) ||
      (has_fd && isa != TARGET_ISA_rv64gcv && abi == (rv32 ? ABI_ilp32 : ABI_lp64));
  if (is_64bit == rv32 || !supported ||
      (!rv32 && isa != TARGET_ISA_rv64i && isa != TARGET_ISA_rv64ia &&
       isa != TARGET_ISA_rv64im && isa != TARGET_ISA_rv64ima &&
       isa != TARGET_ISA_rv64imac && isa != TARGET_ISA_rv64em &&
       !RISCV_Has_Single(isa) && !has_fd) ||
      (Target_ABI != ABI_UNDEF && Target_ABI != abi) ||
      (Target_ISA != TARGET_ISA_UNDEF && Target_ISA != isa)) {
    return FALSE;
  }
  // A zero request means automatic. Zero effective FPRs is valid without F/D.
  const bool has_f = has_fd || RISCV_Has_Single(isa);
  if (!Valid_FPR_Budget(has_f)) return FALSE;
  Target_FPRs = Requested_FPRs != 0 ? Requested_FPRs : (has_f ? 32 : 0);
  Target_ABI = abi;
  Target_ISA = static_cast<TARGET_ISA>(isa);
  Target = TARGET_generic;
  Preconfigure_Target();
  Use_32_Bit_Pointers = rv32;
  Pointer_Size = rv32 ? 4 : 8;
  Pointer_Mtype = Pointer_type = rv32
      ? (WHIRL_Mtype_A_On ? MTYPE_A4 : MTYPE_U4)
      : (WHIRL_Mtype_A_On ? MTYPE_A8 : MTYPE_U8);
  Pointer_Mtype2 = Pointer_type2 = Pointer_Mtype;
  Spill_Int_Mtype = rv32 ? MTYPE_I4 : MTYPE_I8;
  Spill_Float_Mtype = has_fd ? MTYPE_F8 : (has_f ? MTYPE_F4 : MTYPE_UNKNOWN);
  Spill_Float32_Mtype = has_f ? MTYPE_F4 : MTYPE_UNKNOWN;
  return TRUE;
}

// Preserve the configured ABI when a reader confirms a compatible image.
BOOL Set_Target_ABI(BOOL is_64bit, INT isa)
{
  return Select_Target_Profile(is_64bit, isa,
      Target_ABI == ABI_UNDEF ? Default_ABI(isa) : Target_ABI);
}

// Resolve the phase-owned ISA and explicit ABI before mapping symbol tables.
void Configure_Target(void)
{
  TARGET_ISA isa = TARGET_ISA_rv64im;
  if (ISA_Name != NULL && strcmp(ISA_Name, "rv32e") == 0) {
    isa = TARGET_ISA_rv32e;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32em") == 0) {
    isa = TARGET_ISA_rv32em;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64em") == 0) {
    isa = TARGET_ISA_rv64em;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32if") == 0) {
    isa = TARGET_ISA_rv32if;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32imaf") == 0) {
    isa = TARGET_ISA_rv32imaf;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64imf") == 0) {
    isa = TARGET_ISA_rv64imf;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32i") == 0) {
    isa = TARGET_ISA_rv32i;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32i_xcvalu") == 0) {
    isa = TARGET_ISA_rv32i_xcvalu;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32i_xcvmac") == 0) {
    isa = TARGET_ISA_rv32i_xcvmac;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32i_xcvelw") == 0) {
    isa = TARGET_ISA_rv32i_xcvelw;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32imac") == 0) {
    isa = TARGET_ISA_rv32imac;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32gc") == 0) {
    isa = TARGET_ISA_rv32gc;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32gc_zicbom") == 0) {
    isa = TARGET_ISA_rv32gc_zicbom;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32gc_zicbop") == 0) {
    isa = TARGET_ISA_rv32gc_zicbop;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32gc_zicboz") == 0) {
    isa = TARGET_ISA_rv32gc_zicboz;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32gc_zbkb") == 0) {
    isa = TARGET_ISA_rv32gc_zbkb;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32gc_zknd") == 0) {
    isa = TARGET_ISA_rv32gc_zknd;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32gc_zkne") == 0) {
    isa = TARGET_ISA_rv32gc_zkne;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv32gc_zksed") == 0) {
    isa = TARGET_ISA_rv32gc_zksed;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_zknd") == 0) {
    isa = TARGET_ISA_rv64gc_zknd;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_zkne") == 0) {
    isa = TARGET_ISA_rv64gc_zkne;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_zksed") == 0) {
    isa = TARGET_ISA_rv64gc_zksed;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64i") == 0) {
    isa = TARGET_ISA_rv64i;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64ia") == 0) {
    isa = TARGET_ISA_rv64ia;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64ima") == 0) {
    isa = TARGET_ISA_rv64ima;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64imac") == 0) {
    isa = TARGET_ISA_rv64imac;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64imafdc") == 0) {
    isa = TARGET_ISA_rv64imafdc;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc") == 0) {
    isa = TARGET_ISA_rv64gc;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_zicbom") == 0) {
    isa = TARGET_ISA_rv64gc_zicbom;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_zicbop") == 0) {
    isa = TARGET_ISA_rv64gc_zicbop;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_zicboz") == 0) {
    isa = TARGET_ISA_rv64gc_zicboz;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_zbb") == 0) {
    isa = TARGET_ISA_rv64gc_zbb;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_zbkb") == 0) {
    isa = TARGET_ISA_rv64gc_zbkb;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc_ztso") == 0) {
    isa = TARGET_ISA_rv64gc_ztso;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gcv") == 0) {
    isa = TARGET_ISA_rv64gcv;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gzk") == 0) {
    isa = TARGET_ISA_rv64gzk;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64im") != 0) {
    ErrMsg(EC_Inv_TARG, "isa", ISA_Name);
  }
  TARGET_ABI abi = Default_ABI(isa);
  if (ABI_Name != NULL) {
    if (strcmp(ABI_Name, "ilp32e") == 0) {
      abi = ABI_ilp32e;
    } else if (strcmp(ABI_Name, "lp64e") == 0) {
      abi = ABI_lp64e;
    } else if (strcmp(ABI_Name, "ilp32f") == 0) {
      abi = ABI_ilp32f;
    } else if (strcmp(ABI_Name, "lp64f") == 0) {
      abi = ABI_lp64f;
    } else if (strcmp(ABI_Name, "ilp32") == 0) {
      abi = ABI_ilp32;
    } else if (strcmp(ABI_Name, "ilp32d") == 0) {
      abi = ABI_ilp32d;
    } else if (strcmp(ABI_Name, "lp64") == 0) {
      abi = ABI_lp64;
    } else if (strcmp(ABI_Name, "lp64d") == 0) {
      abi = ABI_lp64d;
    } else {
      ErrMsg(EC_Inv_TARG, "abi", ABI_Name);
      return;
    }
  }
  if (Processor_Name != NULL && strcmp(Processor_Name, "generic") != 0)
    ErrMsg(EC_Inv_TARG, "processor", Processor_Name);
  if (!Select_Target_Profile(!RISCV_Is_RV32_ISA(isa), isa, abi)) {
    // A phase error alone would let the driver run without a selected target.
    if (!Valid_FPR_Budget(RV64_Has_FD(isa) || RISCV_Has_Single(isa))) {
      ErrMsg(EC_Misc_User_Abort,
             "Invalid -TARG:fp_regs: expected 16 or 32 on an F/D target");
      return;
    }
    ErrMsg(EC_Inv_TARG, "abi", Abi_Name(abi));
  }
}

// Keep the same target configuration for whole-program processing.
void IPA_Configure_Target(void)
{
  Configure_Target();
}

// Source files inherit the target selected for the compiler process.
void Configure_Source_Target(char *)
{
}
