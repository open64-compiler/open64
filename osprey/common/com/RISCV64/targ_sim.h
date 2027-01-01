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
#define Float_Preg_Min_Offset (RISCV_Hard_Float_ABI() ? RV64_FIRST_FPR_PREG : 1)
#define Float_Preg_Max_Offset (RISCV_Hard_Float_ABI() ? RV64_LAST_FPR_PREG : 0)
#define Branch_Preg_Min_Offset 1
#define Branch_Preg_Max_Offset 0
#define Fcc_Preg_Min_Offset 1
#define Fcc_Preg_Max_Offset 0
#define Last_Dedicated_Preg_Offset (RISCV_Hard_Float_ABI() ? RV64_LAST_FPR_PREG : Int_Preg_Max_Offset)

#define First_Int_Preg_Return_Offset 11
#define Last_Int_Preg_Return_Offset 12

// Dedicated input PREGs installed by the unwinder at a landing pad.
// Shared entry lowering saves both values before the first clobber.
#define EH_Exception_Preg First_Int_Preg_Param_Offset
#define EH_Selector_Preg (First_Int_Preg_Param_Offset + 1)
#define First_Int_Preg_Param_Offset 11
#define Last_Int_Preg_Param_Offset (RISCV_Embedded_ABI() ? 16 : 18)
#define First_Float_Preg_Return_Offset (RISCV_Hard_Float_ABI() ? RV64_FIRST_FP_PARAM_PREG : 1)
#define Last_Float_Preg_Return_Offset (RISCV_Hard_Float_ABI() ? RV64_FIRST_FP_PARAM_PREG + 1 : 0)
#define First_Float_Preg_Param_Offset (RISCV_Hard_Float_ABI() ? RV64_FIRST_FP_PARAM_PREG : 1)
#define Last_Float_Preg_Param_Offset (RISCV_Hard_Float_ABI() ? RV64_LAST_FP_PARAM_PREG : 0)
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
#define ABI_INDIRECT_AGGREGATE_ACTUAL(ty) RV64_Indirect_Aggregate(ty)
#include "targ_sim_core.h"

// F/D arithmetic depends on the ISA, independently of the calling convention.
static inline BOOL RV64_Real_Registers_Enabled(TYPE_ID mtype)
{
    return (RISCV_Has_Single(Target_ISA) && mtype == MTYPE_F4) ||
           (RV64_Has_FD(Target_ISA) && (mtype == MTYPE_F4 || mtype == MTYPE_F8));
}

// Use the floating register bank only for named reals no wider than ABI_FLEN.
static inline BOOL RV64_LP64D_Real(TYPE_ID mtype)
{
    return RISCV_Hard_Float_ABI() && (mtype == MTYPE_F4 ||
           (!RISCV_Single_ABI() && mtype == MTYPE_F8));
}

// A named single-precision complex formal uses two consecutive FP argument
// registers under LP64D. The admission check verifies that both are available.
static inline BOOL RV64_LP64D_Complex_Formal(TYPE_ID mtype)
{
    return Target_ABI == ABI_lp64d && RV64_Real_Registers_Enabled(MTYPE_F4) && mtype == MTYPE_C4;
}

// Identify the floating slot of a naturally split LP64D return. Shared
// return lowering consumes one eight-byte memory slot for each of these
// registers, including padding above a narrower integer member.
static inline INT RV64_LP64D_Mixed_Return_FP_Slot(TY_IDX type)
{
    if (Target_ABI != ABI_lp64d || TY_kind(type) != KIND_STRUCT ||
        TY_is_union(type) || TY_is_volatile(type) || TY_size(type) != 16 ||
        TY_align(type) != 8) {
        return -1;
    }
    INT slot = 0;
    INT fp_slot = -1;
    for (FLD_HANDLE field = TY_fld(type); !field.Is_Null(); field = FLD_next(field)) {
        if (slot == 2 || FLD_is_bit_field(field) || FLD_ofst(field) != UINT64(slot) * 8) {
            return -1;
        }
        const TY_IDX member = FLD_type(field);
        const TYPE_ID mtype = TY_mtype(member);
        if (mtype == MTYPE_F8) {
            if (fp_slot >= 0) return -1;
            fp_slot = slot;
        } else if (TY_kind(member) != KIND_POINTER &&
                   (TY_kind(member) != KIND_SCALAR || !MTYPE_is_integral(mtype) ||
                    TY_size(member) == 0 || TY_size(member) > 8)) {
            return -1;
        }
        ++slot;
    }
    return slot == 2 ? fp_slot : -1;
}

// Find the sole real field, descending through nested records and keeping
// its actual byte offset. An empty record field contributes no register.
static inline BOOL RV64_Find_Single_Real_Field(TY_IDX type, UINT64 base,
                                               TYPE_ID &real, UINT64 &offset)
{
    if (TY_is_volatile(type)) return FALSE;
    if (TY_kind(type) != KIND_STRUCT) {
        const TYPE_ID mtype = TY_mtype(type);
        if (real != MTYPE_UNKNOWN || TY_kind(type) != KIND_SCALAR ||
            !RV64_LP64D_Real(mtype)) return FALSE;
        real = mtype;
        offset = base;
        return TRUE;
    }
    if (TY_is_union(type) || TY_is_incomplete(type)) return FALSE;
    for (FLD_HANDLE field = TY_fld(type); !field.Is_Null(); field = FLD_next(field)) {
        if (FLD_is_bit_field(field) ||
            !RV64_Find_Single_Real_Field(FLD_type(field), base + FLD_ofst(field),
                                        real, offset)) return FALSE;
    }
    return TRUE;
}

// Classify a fixed-argument single-real record from its field layout,
// irrespective of stronger alignment on a compiler-created local home.
static inline TYPE_ID RV64_LP64D_Real_Record_Argument(TY_IDX type, UINT64 &offset)
{
    const UINT64 size = TY_size(type);
    TYPE_ID real = MTYPE_UNKNOWN;
    if (Target_ABI == ABI_lp64d && TY_kind(type) == KIND_STRUCT &&
        (size == 4 || size == 8 || size == 16) &&
        RV64_Find_Single_Real_Field(type, 0, real, offset) && real != MTYPE_UNKNOWN &&
        offset <= size && MTYPE_byte_size(real) <= size - offset) return real;
    return MTYPE_UNKNOWN;
}

// Classify complete, naturally aligned records wider than two XLENs. A
// caller owns a private argument copy or provides the result buffer.
static inline BOOL RV64_Indirect_Aggregate(TY_IDX type)
{
    return !Is_Target_32bit() && TY_kind(type) == KIND_STRUCT &&
           !TY_is_incomplete(type) && !TY_is_volatile(type) &&
           TY_size(type) > 16 && TY_size(type) <= INT32_MAX && TY_align(type) <= 8;
}

// Two adjacent four-byte fields consume two FP registers or one register
// in each bank. Ignore zero-width fields and any extra alignment on a
// local copy. Return the FP count and the class of the first piece.
static inline INT RV64_Record_Pair(TY_IDX type, BOOL &first_fp)
{
    first_fp = FALSE;
    if (Is_Target_32bit() || TY_kind(type) != KIND_STRUCT || TY_is_union(type) ||
        TY_is_volatile(type) || TY_is_incomplete(type) || TY_size(type) != 8 ||
        TY_align(type) < 4) return 0;
    INT count = 0;
    INT reals = 0;
    for (FLD_HANDLE field = TY_fld(type); !field.Is_Null(); field = FLD_next(field)) {
        if (FLD_is_bit_field(field) && FLD_bsize(field) == 0) continue;
        const TY_IDX member = FLD_type(field);
        if (count == 2 || FLD_is_bit_field(field) || TY_kind(member) != KIND_SCALAR ||
            TY_size(member) != 4 || TY_is_volatile(member) ||
            FLD_ofst(field) != UINT64(count) * 4) return 0;
        if (TY_mtype(member) == MTYPE_F4) {
            if (count == 0) first_fp = TRUE;
            ++reals;
        } else if (!MTYPE_is_integral(TY_mtype(member))) {
            return 0;
        }
        ++count;
    }
    return count == 2 ? reals : 0;
}

// Integer-only fields use the ordinary integer aggregate convention even
// under LP64D. Inspect nested fields so floating-register candidates still
// require their own classification.
static inline BOOL RV64_Integer_Aggregate_Fields(TY_IDX type)
{
    if (TY_is_volatile(type)) return FALSE;
    switch (TY_kind(type)) {
        case KIND_POINTER: return TRUE;
        case KIND_SCALAR: return MTYPE_is_integral(TY_mtype(type));
        case KIND_ARRAY: return RV64_Integer_Aggregate_Fields(TY_etype(type));
        case KIND_STRUCT:
            if (TY_is_incomplete(type)) return FALSE;
            for (FLD_HANDLE field = TY_fld(type); !field.Is_Null(); field = FLD_next(field)) {
                if (!RV64_Integer_Aggregate_Fields(FLD_type(field))) return FALSE;
            }
            return TRUE;
        default: return FALSE;
    }
}

// Return the number of XLEN storage slots supported by the integer ABI.
// Full-word union results use integer transport. Wider objects use the
// separate indirect convention. Odd tails are admitted for arguments only.
static inline INT RV64_LP64_Integer_Struct_Words(TY_IDX type)
{
    const UINT64 size = TY_size(type);
    if (TY_kind(type) != KIND_STRUCT || TY_mtype(type) != MTYPE_M ||
        TY_is_incomplete(type) || TY_is_volatile(type) || TY_align(type) > 8 ||
        size == 0 || size > 16) {
        return 0;
    }
    const UINT64 tail = size % 8;
    if (tail != 0 && tail != 1 && tail != 2 && tail != 4) return 0;
    if (TY_is_union(type)) return tail == 0 ? size / 8 : 0;
    return RV64_Integer_Aggregate_Fields(type) ? (size + 7) / 8 : 0;
}

// Count integer transport slots, including fallback for flattened records
// and partial final slots for arguments. No classification mutates a TY.
static inline INT RV64_Aggregate_Argument_Words(TY_IDX type)
{
    if (Is_Target_32bit() || TY_kind(type) != KIND_STRUCT) return 0;
    BOOL first_fp;
    UINT64 offset;
    if (RV64_Record_Pair(type, first_fp) ||
        RV64_LP64D_Real_Record_Argument(type, offset) != MTYPE_UNKNOWN ||
        (!TY_is_incomplete(type) && TY_size(type) && TY_size(type) <= 16 &&
         !TY_is_volatile(type) && (TY_is_union(type) || RV64_Integer_Aggregate_Fields(type))))
        return (TY_size(type) + 7) / 8;
    return 0;
}

#endif
