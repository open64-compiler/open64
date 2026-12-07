// Resolve the RV64 ISA, processor, and scalar ABI for shared compiler phases.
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
    case ABI_lp64: return "lp64";
    case ABI_lp64d: return "lp64d";
    default: return "undefined";
  }
}

const char *Isa_Name(TARGET_ISA isa)
{
  switch (isa) {
    case TARGET_ISA_rv64im: return "rv64im";
    case TARGET_ISA_rv64ima: return "rv64ima";
    case TARGET_ISA_rv64gc: return "rv64gc";
    case TARGET_ISA_rv64gcv: return "rv64gcv";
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

// Resolve the ABI from the supported ISA. An incompatible mapped image
// or phase selection leaves the existing tuple intact.
BOOL Set_Target_ABI(BOOL is_64bit, INT isa)
{
  const bool hard_float = isa == TARGET_ISA_rv64gc || isa == TARGET_ISA_rv64gcv;
  const TARGET_ABI abi = hard_float ? ABI_lp64d : ABI_lp64;
  if (!is_64bit || (isa != TARGET_ISA_rv64im && isa != TARGET_ISA_rv64ima &&
                   !hard_float) ||
      (Target_ABI != ABI_UNDEF && Target_ABI != abi) ||
      (Target_ISA != TARGET_ISA_UNDEF && Target_ISA != isa)) {
    return FALSE;
  }
  Target_ABI = abi;
  Target_ISA = static_cast<TARGET_ISA>(isa);
  Target = TARGET_generic;
  Preconfigure_Target();
  Pointer_Mtype = Pointer_type = WHIRL_Mtype_A_On ? MTYPE_A8 : MTYPE_U8;
  Spill_Float_Mtype = abi == ABI_lp64d ? MTYPE_F8 : MTYPE_UNKNOWN;
  Spill_Float32_Mtype = abi == ABI_lp64d ? MTYPE_F4 : MTYPE_UNKNOWN;
  return TRUE;
}

// Validate the phase-owned ISA and ABI tuple before consumers construct
// or map symbol tables.
void Configure_Target(void)
{
  TARGET_ISA isa = TARGET_ISA_rv64im;
  if (ISA_Name != NULL && strcmp(ISA_Name, "rv64ima") == 0) {
    isa = TARGET_ISA_rv64ima;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gc") == 0) {
    isa = TARGET_ISA_rv64gc;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64gcv") == 0) {
    isa = TARGET_ISA_rv64gcv;
  } else if (ISA_Name != NULL && strcmp(ISA_Name, "rv64im") != 0) {
    ErrMsg(EC_Inv_TARG, "isa", ISA_Name);
  }
  const TARGET_ABI abi = isa == TARGET_ISA_rv64gc || isa == TARGET_ISA_rv64gcv ? ABI_lp64d : ABI_lp64;
  if (ABI_Name != NULL && strcmp(ABI_Name, Abi_Name(abi)) != 0)
    ErrMsg(EC_Inv_TARG, "abi", ABI_Name);
  if (Processor_Name != NULL && strcmp(Processor_Name, "generic") != 0)
    ErrMsg(EC_Inv_TARG, "processor", Processor_Name);
  if (!Set_Target_ABI(TRUE, isa)) {
    ErrMsg(EC_Inv_TARG, "isa", Isa_Name(isa));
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
