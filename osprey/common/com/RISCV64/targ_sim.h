// Expose RV64 ABI classification and existing PREG conventions.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef targ_sim_INCLUDED
#define targ_sim_INCLUDED

#include "config_targ.h"

// The mapped ABI selects the dedicated PREG window. Keep the integer LP64
// virtual PREG base at 32 for existing mapped images.
// PREG 0 remains the shared ABI simulator's stack/no-register sentinel.
#define Int_Preg_Min_Offset 1
#define Int_Preg_Max_Offset 32
#define RV64_FIRST_FPR_PREG 33
#define RV64_LAST_FPR_PREG 64
#define RV64_FIRST_FP_PARAM_PREG (RV64_FIRST_FPR_PREG + 10)
#define RV64_LAST_FP_PARAM_PREG (RV64_FIRST_FPR_PREG + 17)
#define Float_Preg_Min_Offset (Target_ABI == ABI_lp64d ? RV64_FIRST_FPR_PREG : 1)
#define Float_Preg_Max_Offset (Target_ABI == ABI_lp64d ? RV64_LAST_FPR_PREG : 0)
#define Branch_Preg_Min_Offset 1
#define Branch_Preg_Max_Offset 0
#define Fcc_Preg_Min_Offset 1
#define Fcc_Preg_Max_Offset 0
#define Last_Dedicated_Preg_Offset (Target_ABI == ABI_lp64d ? RV64_LAST_FPR_PREG : Int_Preg_Max_Offset)

#define First_Int_Preg_Return_Offset 11
#define Last_Int_Preg_Return_Offset 12
#define First_Int_Preg_Param_Offset 11
#define Last_Int_Preg_Param_Offset 18
#define First_Float_Preg_Return_Offset (Target_ABI == ABI_lp64d ? RV64_FIRST_FP_PARAM_PREG : 1)
#define Last_Float_Preg_Return_Offset (Target_ABI == ABI_lp64d ? RV64_FIRST_FP_PARAM_PREG + 1 : 0)
#define First_Float_Preg_Param_Offset (Target_ABI == ABI_lp64d ? RV64_FIRST_FP_PARAM_PREG : 1)
#define Last_Float_Preg_Param_Offset (Target_ABI == ABI_lp64d ? RV64_LAST_FP_PARAM_PREG : 0)
#define Stack_Pointer_Preg_Offset 3
#define Frame_Pointer_Preg_Offset 9
// The ABI reserves x4 for the current thread's TLS pointer.
#define Thread_Pointer_Preg_Offset (Int_Preg_Min_Offset + 4)
#define Static_Link_Preg_Offset 0

#define MAX_NUMBER_OF_REGISTERS_FOR_RETURN 2
#define MAX_NUMBER_OF_REGISTER_PARAMETERS 16
#define MAX_NUMBER_OF_INT_REGISTER_PARAMETERS 8
#define MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS 8

#include "stab.h"
#include "targ_sim_core.h"

// F/D arithmetic depends on the ISA, independently of the calling convention.
static inline BOOL RV64_Real_Registers_Enabled(TYPE_ID mtype)
{
    return RV64_Has_FD(Target_ISA) && (mtype == MTYPE_F4 || mtype == MTYPE_F8);
}

// The implemented hard-float scalar widths fit the LP64D ABI_FLEN.
static inline BOOL RV64_LP64D_Real(TYPE_ID mtype)
{
    return Target_ABI == ABI_lp64d && (mtype == MTYPE_F4 || mtype == MTYPE_F8);
}

// A named single-precision complex formal uses two consecutive FP argument
// registers under LP64D. The admission check verifies that both are available.
static inline BOOL RV64_LP64D_Complex_Formal(TYPE_ID mtype)
{
    return Target_ABI == ABI_lp64d && RV64_Real_Registers_Enabled(MTYPE_F4) && mtype == MTYPE_C4;
}

// Return the number of contiguous XLEN integer fields supported by the
// current aggregate ABI, or zero for an unsupported layout.
static inline INT RV64_LP64_Integer_Struct_Words(TY_IDX type)
{
    if (TY_kind(type) != KIND_STRUCT || TY_mtype(type) != MTYPE_M ||
        TY_is_union(type) || TY_is_volatile(type) || TY_align(type) != 8 ||
        TY_size(type) == 0 || TY_size(type) > 24 || TY_size(type) % 8 != 0) {
        return 0;
    }
    INT words = 0;
    for (FLD_HANDLE field = TY_fld(type); !field.Is_Null(); field = FLD_next(field)) {
        const TY_IDX field_type = FLD_type(field);
        const TYPE_ID mtype = TY_mtype(field_type);
        if (FLD_is_bit_field(field) || FLD_ofst(field) != UINT64(words) * 8 ||
            TY_kind(field_type) != KIND_SCALAR || TY_is_volatile(field_type) ||
            TY_size(field_type) != 8 || (mtype != MTYPE_I8 && mtype != MTYPE_U8)) {
            return 0;
        }
        ++words;
    }
    return UINT64(words) * 8 == TY_size(type) ? words : 0;
}

#endif
