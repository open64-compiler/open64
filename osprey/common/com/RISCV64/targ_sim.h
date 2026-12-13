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
#include <string.h>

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

// Complex binary32 and binary64 use hardware scalar lanes on F/D ISAs.
static inline BOOL RV64_Complex_Enabled(TYPE_ID mtype)
{
    return RV64_Has_FD(Target_ISA) && (mtype == MTYPE_C4 || mtype == MTYPE_C8);
}

// The F8 scalar carrier identifies binary16 values whose integer ABI
// fallback contains a 16-bit payload and unspecified upper bits.
#define RV64_SCALAR_HALF_VALUE_NAME ".rv64.binary16_value"

static inline BOOL RV64_Scalar_Half_Value(TY_IDX type)
{
    return type != 0 && TY_kind(type) == KIND_SCALAR && TY_mtype(type) == MTYPE_F8 &&
           TY_size(type) == 8 && strcmp(TY_name(type), RV64_SCALAR_HALF_VALUE_NAME) == 0;
}

// The mapper uses this named U4 carrier for by-value complex binary16.
// Storage uses the existing separate structure with two U2 fields.
#define RV64_COMPLEX_HALF_VALUE_NAME ".rv64.complex_binary16_value"
#define RV64_COMPLEX_HALF_OBJECT_NAME ".rv64.complex_binary16"

// Recognize the mapped ABI carrier without changing the type table format.
static inline BOOL RV64_Complex_Half_Value(TY_IDX type)
{
    return type != 0 && TY_kind(type) == KIND_SCALAR && TY_mtype(type) == MTYPE_U4 &&
           TY_size(type) == 4 && strcmp(TY_name(type), RV64_COMPLEX_HALF_VALUE_NAME) == 0;
}

// Identify the separately mapped two-halfword object representation.
static inline BOOL RV64_Complex_Half_Object(TY_IDX type)
{
    return type != 0 && TY_kind(type) == KIND_STRUCT && TY_size(type) == 4 &&
           !TY_is_union(type) && strcmp(TY_name(type), RV64_COMPLEX_HALF_OBJECT_NAME) == 0;
}

// Determine the component transport type selected for a complex parameter.
static inline TYPE_ID RV64_Complex_Parm_Type(TYPE_ID type, PLOC location)
{
    return Is_Fp_Output_Preg(PLOC_reg(location)) ? Mtype_complex_to_real(type) : MTYPE_U8;
}

// Enumerate physical pieces in memory order without changing the parameter walk.
static inline PLOC RV64_Complex_Parm_Piece(PLOC location, TYPE_ID type, INT index)
{
    const TYPE_ID piece_type = RV64_Complex_Parm_Type(type, location);
    const INT width = MTYPE_byte_size(piece_type);
    PLOC piece = location;
    PLOC_offset(piece) += index * width;
    PLOC_size(piece) = index * width < PLOC_size(location) ? width : 0;
    if (PLOC_reg(location) != 0) {
        const PREG_NUM reg = PLOC_reg(location) + index;
        PLOC_reg(piece) = Is_Fp_Output_Preg(PLOC_reg(location)) || Is_Int_Output_Preg(reg) ? reg : 0;
    }
    return piece;
}

// Report the completed integer sequence's logical extent, including its
// register slots. Later FP arguments must not reduce the outgoing stack size.
extern INT RV64_Integer_Parameter_Area(void);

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
