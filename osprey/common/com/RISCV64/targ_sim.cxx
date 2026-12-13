// Classify RV64 LP64 and LP64D arguments, returns, and PREGs.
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
        0,
        {First_Int_Preg_Param_Offset, Last_Int_Preg_Param_Offset, 1}, {1, 0, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1}, {1, 0, 1}, {1, 0, 1},
        MTYPE_I8, MTYPE_V, MTYPE_V,
        0, 64, 0,
        0, 0, 0, 0
    },
    {
        0,
        {First_Int_Preg_Param_Offset, Last_Int_Preg_Param_Offset, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_LAST_FP_PARAM_PREG, 1}, {1, 0, 1},
        {First_Int_Preg_Return_Offset, Last_Int_Preg_Return_Offset, 1},
        {RV64_FIRST_FP_PARAM_PREG, RV64_FIRST_FP_PARAM_PREG + 1, 1}, {1, 0, 1},
        MTYPE_I8, MTYPE_F8, MTYPE_V,
        0, 64, 0,
        0, 0, 0, 0
    }
};

// Shared lowering uses a logical offset for each of the eight register
// slots before stack arguments. Subtracting this area yields the ABI stack
// displacement, with the first stack argument at 0(sp).
INT Formal_Save_Area_Size = 64;
INT Stack_Offset_Adjustment = 0;
BOOL Is_Caller_Save_GP = FALSE;
static INT next_float_param;
static INT named_params_remaining;
static bool variadic_parameters;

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

// Recognize the fa0-fa7 argument pseudos only when LP64D is active.
BOOL Is_Fp_Output_Preg(PREG_NUM preg)
{
    return preg >= First_Float_Preg_Param_Offset && preg <= Last_Float_Preg_Param_Offset;
}

// Admit scalars that can occupy one GPR word, including LP64 F/D bit values.
static BOOL Is_RV64_Scalar(TY_IDX type)
{
    return (TY_kind(type) == KIND_SCALAR || TY_kind(type) == KIND_POINTER) &&
           (MTYPE_is_integral(Fix_TY_mtype(type)) || RV64_Real_Registers_Enabled(TY_mtype(type))) &&
           TY_size(type) <= 8;
}

// Complex results use fa0/fa1 on LP64D and memory-order words on LP64.
// Shared lowering can request one simulated complex value in either ABI.
// Scalar and integer aggregate returns retain their existing locations.
RETURN_INFO Get_Return_Info(TY_IDX type, Mtype_Return_Level level)
{
    RETURN_INFO info = RETURN_INFO();
    for (int reg = 0; reg < MAX_NUMBER_OF_REGISTERS_FOR_RETURN; ++reg) {
        info.mtype[reg] = MTYPE_V;
    }
    if (TY_mtype(type) == MTYPE_M) {
        const INT words = RV64_LP64_Integer_Struct_Words(type);
        FmtAssert(words != 0, ("RV64 LP64 requires a supported integer aggregate return"));
        info.return_via_first_arg = words > 2;
        if (!info.return_via_first_arg) {
            info.count = words;
            for (INT word = 0; word < words; ++word) {
                info.mtype[word] = MTYPE_U8;
                info.preg[word] = First_Int_Preg_Return_Offset + word;
            }
        }
    } else if (RV64_Complex_Half_Value(type)) {
        const bool floating = Target_ABI == ABI_lp64d;
        info.count = floating && level != Use_Simulated ? 2 : 1;
        info.preg[0] = floating ? First_Float_Preg_Return_Offset : First_Int_Preg_Return_Offset;
        info.mtype[0] = info.count == 2 ? MTYPE_F8 : MTYPE_U4;
        if (info.count == 2) {
            info.mtype[1] = MTYPE_F8;
            info.preg[1] = info.preg[0] + 1;
        }
    } else if (RV64_Complex_Enabled(TY_mtype(type))) {
        const TYPE_ID complex = TY_mtype(type);
        const bool floating = Target_ABI == ABI_lp64d;
        info.preg[0] = floating ? First_Float_Preg_Return_Offset : First_Int_Preg_Return_Offset;
        if (level == Use_Simulated) {
            info.count = 1;
            info.mtype[0] = complex;
        } else {
            const TYPE_ID component = floating ? Mtype_complex_to_real(complex) : MTYPE_U8;
            info.count = floating || complex == MTYPE_C8 ? 2 : 1;
            info.mtype[0] = component;
            if (info.count == 2) {
                info.mtype[1] = component;
                info.preg[1] = info.preg[0] + 1;
            }
        }
    } else if (RV64_LP64D_Real(TY_mtype(type))) {
        info.count = 1;
        info.mtype[0] = TY_mtype(type);
        info.preg[0] = First_Float_Preg_Return_Offset;
    } else if (TY_mtype(type) != MTYPE_V) {
        FmtAssert(Is_RV64_Scalar(type), ("RV64 LP64 requires an integer scalar return"));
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

// Map real pair returns and integer result words to their ABI pseudos.
void Get_Return_Pregs(TYPE_ID first_type, TYPE_ID second_type, PREG_NUM *first, PREG_NUM *second)
{
    *first = RV64_LP64D_Real(first_type) ? First_Float_Preg_Return_Offset :
             first_type == MTYPE_V ? 0 : First_Int_Preg_Return_Offset;
    *second = RV64_LP64D_Real(second_type) ? First_Float_Preg_Return_Offset + 1 :
              second_type == MTYPE_V ? 0 : First_Int_Preg_Return_Offset + 1;
}

// Reset both register banks and count the fixed prototype arguments
// separately from their register slots.
static PLOC Setup_Parameter_Locations(TY_IDX type)
{
    Current_Param_Num = -1;
    Last_Param_Offset = 0;
    next_float_param = 0;
    named_params_remaining = 0;
    variadic_parameters = TY_kind(type) == KIND_FUNCTION && TY_is_varargs(type);
    if (variadic_parameters) {
        for (TYLIST_IDX parm = TY_parms(type); Tylist_Table[parm] != 0; ++parm) {
            ++named_params_remaining;
        }
    }
    return PLOC();
}

// Select the FP bank only if the entire named argument fits. Unnamed
// arguments use integer slots. Complex fixed arguments that fall back to
// integer slots may straddle a7 and stack.
static PLOC Get_Parameter_Location(TY_IDX type, BOOL)
{
    const bool named = named_params_remaining > 0;
    if (named) {
        --named_params_remaining;
    }
    PLOC location = {};
    const TYPE_ID mtype = TY_mtype(type);
    const bool complex = RV64_Complex_Enabled(mtype);
    const bool pair = complex || RV64_Complex_Half_Value(type);
    const INT fp_slots = pair ? 2 : 1;
    if ((!variadic_parameters || named) &&
        (RV64_LP64D_Real(mtype) || (pair && Target_ABI == ABI_lp64d)) &&
        next_float_param + fp_slots <= MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS) {
        PLOC_reg(location) = First_Float_Preg_Param_Offset + next_float_param;
        PLOC_offset(location) = 8 * next_float_param;
        PLOC_size(location) = TY_size(type);
        next_float_param += fp_slots;
        return location;
    }
    const INT words = complex ? (TY_size(type) + 7) / 8 : RV64_LP64_Integer_Struct_Words(type);
    FmtAssert(Is_RV64_Scalar(type) || words == 1 || words == 2,
              ("RV64 LP64 requires a supported integer argument"));
    ++Current_Param_Num;
    PLOC_reg(location) = Get_Current_Preg_Num(SIM_INFO.int_args);
    PLOC_offset(location) = Last_Param_Offset;
    PLOC_size(location) = TY_size(type);
    const INT slots = words == 0 ? 1 : words;
    Last_Param_Offset += 8 * slots;
    Current_Param_Num += slots - 1;
    return location;
}

// Return the logical extent of the current input or output integer sequence.
INT RV64_Integer_Parameter_Area(void)
{
    return Last_Param_Offset;
}

static INT aggregate_words_remaining;
static BOOL first_aggregate_word;

// Begin an independent chunk walk over the structure's allocated slots.
static void Setup_Struct_Parameter_Locations(TY_IDX type)
{
    aggregate_words_remaining = RV64_LP64_Integer_Struct_Words(type);
    FmtAssert(aggregate_words_remaining > 0 && aggregate_words_remaining <= 2,
              ("RV64 LP64 requires a supported integer aggregate argument"));
    first_aggregate_word = TRUE;
}

// Walk one eight-byte chunk, using the stack once the register slots end.
static PLOC Get_Struct_Parameter_Location(PLOC previous)
{
    PLOC location = {};
    if (aggregate_words_remaining == 0) {
        return location;
    }
    if (first_aggregate_word) {
        location = previous;
        first_aggregate_word = FALSE;
    } else {
        PLOC_offset(location) = PLOC_offset(previous) + 8;
        if (PLOC_reg(previous) != 0 && PLOC_reg(previous) < Last_Int_Preg_Param_Offset) {
            PLOC_reg(location) = PLOC_reg(previous) + 1;
        }
    }
    PLOC_size(location) = 8;
    --aggregate_words_remaining;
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
        PLOC_size(location) = 8;
        Last_Param_Offset += 8;
    }
    return location;
}

// The fixed global pointer is preserved across calls.
void Init_Targ_Sim(void)
{
    Is_Caller_Save_GP = FALSE;
}
