// Classify RISC-V arguments, returns, and PREGs.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include <limits.h>
#include "defs.h"
#include "config.h"
#include "errors.h"
#include "stab.h"
#include "targ_sim.h"
#include "targ_sim_body.h"

SIM SIM_Info[] = {
    {},
    {
        SIM_LINEAR_VARARGS,
        {First_Int_Preg_Param_Offset, 18, 1}, {1, 0, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1}, {1, 0, 1}, {1, 0, 1},
        MTYPE_I8, MTYPE_V, MTYPE_V,
        0, 64, 0,
        0, 0, 0, 0
    },
    {
        SIM_LINEAR_VARARGS | SIM_AGGREGATE_FIELD_OFFSETS | SIM_SEPARATE_REGISTER_HOMES,
        {First_Int_Preg_Param_Offset, 18, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_LAST_FP_PARAM_PREG, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_FIRST_FP_PARAM_PREG + 1, 1}, {1, 0, 1},
        MTYPE_I8, MTYPE_F8, MTYPE_V,
        0, 64, 0,
        0, 0, 0, 0
    },
    {
        SIM_LINEAR_VARARGS,
        {First_Int_Preg_Param_Offset, 18, 1}, {1, 0, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1}, {1, 0, 1}, {1, 0, 1},
        MTYPE_I4, MTYPE_V, MTYPE_V,
        0, 32, 0,
        0, 0, 0, 0
    },
    {
        SIM_LINEAR_VARARGS | SIM_SEPARATE_REGISTER_HOMES,
        {First_Int_Preg_Param_Offset, 18, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_LAST_FP_PARAM_PREG, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_FIRST_FP_PARAM_PREG + 1, 1}, {1, 0, 1},
        MTYPE_I4, MTYPE_F8, MTYPE_V,
        0, 32, 0,
        0, 0, 0, 0
    },
    {
        SIM_LINEAR_VARARGS,
        {First_Int_Preg_Param_Offset, First_Int_Preg_Param_Offset + 5, 1}, {1, 0, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1}, {1, 0, 1}, {1, 0, 1},
        MTYPE_I4, MTYPE_V, MTYPE_V,
        0, 32, 0,
        0, 0, 0, 0
    },
    {
        SIM_LINEAR_VARARGS,
        {First_Int_Preg_Param_Offset, First_Int_Preg_Param_Offset + 5, 1}, {1, 0, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1}, {1, 0, 1}, {1, 0, 1},
        MTYPE_I8, MTYPE_V, MTYPE_V,
        0, 64, 0,
        0, 0, 0, 0
    },
    {
        SIM_LINEAR_VARARGS | SIM_SEPARATE_REGISTER_HOMES,
        {First_Int_Preg_Param_Offset, 18, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_LAST_FP_PARAM_PREG, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_FIRST_FP_PARAM_PREG + 1, 1}, {1, 0, 1},
        MTYPE_I4, MTYPE_F4, MTYPE_V,
        0, 32, 0,
        0, 0, 0, 0
    },
    {
        SIM_LINEAR_VARARGS | SIM_SEPARATE_REGISTER_HOMES,
        {First_Int_Preg_Param_Offset, 18, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_LAST_FP_PARAM_PREG, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_FIRST_FP_PARAM_PREG + 1, 1}, {1, 0, 1},
        MTYPE_I8, MTYPE_F4, MTYPE_V,
        0, 64, 0,
        0, 0, 0, 0
    }
};

// Shared lowering uses a logical offset for each of the available register
// slots before stack arguments. Subtracting this area yields the ABI stack
// displacement, with the first stack argument at 0(sp).
INT Formal_Save_Area_Size = 64;
INT Stack_Offset_Adjustment = 0;
BOOL Is_Caller_Save_GP = FALSE;
static INT next_float_param;
static INT next_argument;

// Recognize the dedicated a0/a1 return pseudos.
BOOL Is_Int_Return_Preg(PREG_NUM preg)
{
    return preg >= First_Int_Preg_Return_Offset && preg <= Last_Int_Preg_Return_Offset;
}

// Recognize result registers in the active ABI.
BOOL Is_Return_Preg(PREG_NUM preg)
{
    return Is_Int_Return_Preg(preg) ||
           (preg >= First_Float_Preg_Return_Offset && preg <= Last_Float_Preg_Return_Offset);
}

// Recognize the argument pseudos in either register bank and call direction.
BOOL Is_Formal_Preg(PREG_NUM preg)
{
    return Is_Int_Output_Preg(preg) || Is_Fp_Output_Preg(preg);
}

// Recognize the a0-a7 argument pseudos.
BOOL Is_Int_Output_Preg(PREG_NUM preg)
{
    return preg >= First_Int_Preg_Param_Offset && preg <= Last_Int_Preg_Param_Offset;
}

// Recognize the fa0-fa7 argument pseudos only when a double-float ABI is active.
BOOL Is_Fp_Output_Preg(PREG_NUM preg)
{
    return preg >= First_Float_Preg_Param_Offset && preg <= Last_Float_Preg_Param_Offset;
}

// Admit scalars that fit one active GPR, including LP64 F/D bit values.
static BOOL Is_RISCV_Scalar(TY_IDX type)
{
    return (TY_kind(type) == KIND_SCALAR || TY_kind(type) == KIND_POINTER) &&
           (MTYPE_is_integral(Fix_TY_mtype(type)) || RV64_Real_Registers_Enabled(TY_mtype(type))) &&
           (TY_size(type) <= Pointer_Size || RV64_LP64D_Real(TY_mtype(type)));
}

// Return a named real scalar in fa0 under a double-float ABI.
// Large records use the shared hidden-result convention. Small integer
// aggregates use a0/a1. A naturally split LP64D result uses a0 and fa0
// in memory-slot order.
RETURN_INFO Get_Return_Info(TY_IDX type, Mtype_Return_Level)
{
    RETURN_INFO info = RETURN_INFO();
    for (int reg = 0; reg < MAX_NUMBER_OF_REGISTERS_FOR_RETURN; ++reg) {
        info.mtype[reg] = MTYPE_V;
    }
    const INT fp_slot = RV64_LP64D_Mixed_Return_FP_Slot(type);
    if (fp_slot >= 0) {
        const INT int_slot = 1 - fp_slot;
        info.count = 2;
        info.mtype[fp_slot] = MTYPE_F8;
        info.preg[fp_slot] = First_Float_Preg_Return_Offset;
        info.mtype[int_slot] = MTYPE_U8;
        info.preg[int_slot] = First_Int_Preg_Return_Offset;
    } else if (RV64_Indirect_Aggregate(type)) {
        info.return_via_first_arg = TRUE;
    } else if (TY_mtype(type) == MTYPE_M) {
        const INT words = RV64_LP64_Integer_Struct_Words(type);
        FmtAssert(words != 0, ("RV64 LP64 requires a supported integer aggregate return"));
        info.count = words;
        for (INT word = 0; word < words; ++word) {
            info.mtype[word] = MTYPE_U8;
            info.preg[word] = First_Int_Preg_Return_Offset + word;
        }
    } else if (RV64_LP64D_Real(TY_mtype(type))) {
        info.count = 1;
        info.mtype[0] = TY_mtype(type);
        info.preg[0] = First_Float_Preg_Return_Offset;
    } else if (TY_mtype(type) != MTYPE_V) {
        FmtAssert(Is_RISCV_Scalar(type), ("RISC-V requires a supported scalar return"));
        info.count = 1;
        info.mtype[0] = RV64_Real_Registers_Enabled(TY_mtype(type))
            ? TY_mtype(type) : Fix_TY_mtype(type);
        info.preg[0] = First_Int_Preg_Return_Offset;
    }
    return info;
}

void Get_Return_Mtypes(TY_IDX type, Mtype_Return_Level level, TYPE_ID *first, TYPE_ID *second)
{
    RETURN_INFO info = Get_Return_Info(type, level);
    *first = RETURN_INFO_mtype(info, 0);
    *second = RETURN_INFO_mtype(info, 1);
}

// Map scalar returns and integer result words to their ABI pseudos.
void Get_Return_Pregs(TYPE_ID first_type, TYPE_ID second_type, PREG_NUM *first, PREG_NUM *second)
{
    *first = RV64_LP64D_Real(first_type) ? First_Float_Preg_Return_Offset :
             first_type == MTYPE_V ? 0 : First_Int_Preg_Return_Offset;
    *second = second_type == MTYPE_V ? 0 : First_Int_Preg_Return_Offset + 1;
}

// Reset both register banks and find the last named argument in the prototype.
static PLOC Setup_Parameter_Locations(TY_IDX type)
{
    Current_Param_Num = -1;
    Last_Param_Offset = 0;
    next_float_param = 0;
    next_argument = 0;
    Last_Fixed_Param = INT_MAX;
    if (TY_kind(type) == KIND_FUNCTION && TY_is_varargs(type)) {
        Last_Fixed_Param = -1;
        for (TYLIST_IDX parm = TY_parms(type); Tylist_Table[parm]; ++parm)
            ++Last_Fixed_Param;
    }
    return PLOC();
}

// Named double-float ABI reals use fa0-fa7 independently of integer slots.
// Complex formals use a pair in the same bank. Shared complex lowering
// splits the incoming pseudo into its real and imaginary components.
// Reserve both pieces of a flattened pair together. If either bank lacks
// space, use ordinary integer transport for the entire record. Before
// lowering, an indirect outgoing record already counts as one address.
static PLOC Get_Parameter_Location(TY_IDX type, BOOL output)
{
    PLOC location = {};
    const bool named = next_argument++ <= Last_Fixed_Param;
    const bool complex_formal = RV64_LP64D_Complex_Formal(TY_mtype(type));
    UINT64 offset = 0;
    const TYPE_ID real = RV64_LP64D_Real_Record_Argument(type, offset);
    const bool fp_record = real != MTYPE_UNKNOWN;
    BOOL first_fp;
    const INT reals = named && Target_ABI == ABI_lp64d ? RV64_Record_Pair(type, first_fp) : 0;
    if (reals && next_float_param + reals <= MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS &&
        (reals == 2 || Current_Param_Num + 1 < MAX_NUMBER_OF_INT_REGISTER_PARAMETERS)) {
        PLOC_reg(location) = first_fp ? First_Float_Preg_Param_Offset + next_float_param
                                      : First_Int_Preg_Param_Offset + Current_Param_Num + 1;
        PLOC_offset(location) = Last_Param_Offset;
        PLOC_size(location) = TY_size(type);
        PLOC_separate_home(location) = TRUE;
        next_float_param += reals;
        if (reals == 1) {
            ++Current_Param_Num;
            Last_Param_Offset += 8;
        }
        return location;
    }
    if (named && (RV64_LP64D_Real(TY_mtype(type)) || complex_formal ||
                  (fp_record && next_float_param < MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS))) {
        const INT slots = complex_formal ? 2 : 1;
        FmtAssert(next_float_param + slots <= MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS,
                  ("RV64 LP64D requires floating-point argument registers"));
        PLOC_reg(location) = First_Float_Preg_Param_Offset + next_float_param;
        PLOC_offset(location) = (RISCV_Single_ABI() ? 4 : 8) * next_float_param;
        PLOC_size(location) = TY_size(type);
        PLOC_separate_home(location) = TRUE;
        next_float_param += slots;
        return location;
    }
    const BOOL indirect = output && RV64_Indirect_Aggregate(type);
    const INT words = indirect ? 1 : RV64_Aggregate_Argument_Words(type);
    FmtAssert(Is_RISCV_Scalar(type) || words == 1 || words == 2,
              ("RISC-V requires a supported integer argument"));
    ++Current_Param_Num;
    PLOC_reg(location) = Get_Current_Preg_Num(SIM_INFO.int_args);
    PLOC_offset(location) = Last_Param_Offset;
    PLOC_size(location) = indirect ? Pointer_Size : TY_size(type);
    const INT slots = words == 0 ? 1 : words;
    Last_Param_Offset += Pointer_Size * slots;
    Current_Param_Num += slots - 1;
    return location;
}

static INT aggregate_bytes_remaining;
static BOOL first_aggregate_word;
static TYPE_ID aggregate_real;
static UINT64 aggregate_real_offset;
static PREG_NUM aggregate_second_reg;

// The shared walker starts immediately after reserving this argument.
// Snapshot its last register in the second field's bank. The first piece
// below checks the separate-home flag before using a flattened pair.
static void Setup_Struct_Parameter_Locations(TY_IDX type)
{
    aggregate_real_offset = 0;
    aggregate_real = RV64_LP64D_Real_Record_Argument(type, aggregate_real_offset);
    const INT words = RV64_Aggregate_Argument_Words(type);
    BOOL first_fp;
    const INT reals = RV64_Record_Pair(type, first_fp);
    aggregate_second_reg = 0;
    if (reals && Target_ABI == ABI_lp64d)
        aggregate_second_reg = first_fp && reals == 1
            ? First_Int_Preg_Param_Offset + Current_Param_Num
            : First_Float_Preg_Param_Offset + next_float_param - 1;
    FmtAssert(words > 0 && words <= 2,
              ("RV64 invalid aggregate argument type %d, kind %d, size %llu, alignment %d",
               TY_IDX_index(type), TY_kind(type), (unsigned long long)TY_size(type), TY_align(type)));
    aggregate_bytes_remaining = TY_size(type);
    first_aggregate_word = TRUE;
}

// Walk exact floating fields or integer slots, including a short final
// piece. Integer slots continue on the stack after the bank is exhausted.
static PLOC Get_Struct_Parameter_Location(PLOC previous)
{
    PLOC location = {};
    if (aggregate_bytes_remaining == 0) {
        return location;
    }
    if (first_aggregate_word) {
        location = previous;
        first_aggregate_word = FALSE;
        if (aggregate_second_reg && PLOC_separate_home(previous)) {
            PLOC_size(location) = 4;
            aggregate_bytes_remaining = 4;
            return location;
        }
        aggregate_second_reg = 0;
        if (aggregate_real != MTYPE_UNKNOWN && Is_Fp_Output_Preg(PLOC_reg(previous))) {
            PLOC_size(location) = MTYPE_byte_size(aggregate_real);
            PLOC_aggregate_skip(location) = aggregate_real_offset;
            aggregate_bytes_remaining = 0;
            return location;
        }
    } else if (aggregate_second_reg) {
        PLOC_reg(location) = aggregate_second_reg;
        PLOC_offset(location) = PLOC_offset(previous) + 4;
        PLOC_size(location) = 4;
        aggregate_bytes_remaining = 0;
        return location;
    } else {
        PLOC_offset(location) = PLOC_offset(previous) + 8;
        if (PLOC_reg(previous) != 0 && PLOC_reg(previous) < Last_Int_Preg_Param_Offset) {
            PLOC_reg(location) = PLOC_reg(previous) + 1;
        }
    }
    PLOC_size(location) = MIN(aggregate_bytes_remaining, 8);
    aggregate_bytes_remaining -= PLOC_size(location);
    return location;
}

// Iterate the unconsumed integer argument registers for the variadic save area.
// The first stack location terminates shared entry lowering's register loop.
static PLOC Get_Vararg_Parameter_Location(PLOC)
{
    PLOC location = {};
    ++Current_Param_Num;
    PLOC_reg(location) = Get_Current_Preg_Num(SIM_INFO.int_args);
    PLOC_offset(location) = Last_Param_Offset;
    if (!PLOC_on_stack(location)) {
        PLOC_size(location) = Pointer_Size;
        Last_Param_Offset += Pointer_Size;
    }
    return location;
}

// Set the shared logical parameter save area before frame layout.
void Init_Targ_Sim(void)
{
    Formal_Save_Area_Size = (RISCV_Embedded_ABI() ? 6 : MAX_NUMBER_OF_INT_REGISTER_PARAMETERS) * Pointer_Size;
    Is_Caller_Save_GP = FALSE;
}
