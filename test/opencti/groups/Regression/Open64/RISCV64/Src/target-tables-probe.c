#include <assert.h>
#include <stdio.h>
#include <string.h>

#include "topcode.h"
#include "targ_abi_properties.h"
#include "targ_isa_bundle.h"
#include "targ_isa_decode.h"
#include "targ_isa_operands.h"
#include "targ_isa_pack.h"
#include "targ_isa_print.h"
#include "targ_isa_properties.h"
#include "targ_proc.h"
#include "targ_proc_properties.h"
#include "ti_asm.h"
#include "ti_init.h"
#include "ti_si.h"

/* Initialize one ISA and ABI per process and verify their independent contracts. */
int main(int argc, char **argv)
{
    assert(argc == 2 || (argc == 3 && strcmp(argv[2], "lp64") == 0));
    const int vector_enabled = strcmp(argv[1], "rv64gcv") == 0;
    const int float_enabled = vector_enabled || strcmp(argv[1], "rv64gc") == 0;
    const int hard_float = float_enabled && argc == 2;
    const int atomic_enabled = float_enabled || strcmp(argv[1], "rv64ima") == 0;
    assert(atomic_enabled || strcmp(argv[1], "rv64im") == 0);
    const ISA_SUBSET subset = vector_enabled ? ISA_SUBSET_rv64gcv : float_enabled ? ISA_SUBSET_rv64gc :
        atomic_enabled ? ISA_SUBSET_rv64ima : ISA_SUBSET_rv64im;
    const ABI_PROPERTIES_ABI abi = hard_float ? ABI_PROPERTIES_ABI_lp64d : ABI_PROPERTIES_ABI_lp64;
    const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
    TI_Initialize(abi, subset, PROCESSOR_generic);
    assert(strcmp(ISA_SUBSET_Name(ISA_SUBSET_Value), argv[1]) == 0);
    assert(strcmp(ABI_PROPERTIES_ABI_Name(ABI_PROPERTIES_ABI_Value), hard_float ? "lp64d" : "lp64") == 0);
    assert(strcmp(PROCESSOR_Name(PROCESSOR_Value), "generic") == 0);
    assert(strcmp(si_machines[si_current_machine].name, "generic") == 0);
    assert(!PROC_has_branch_delay_slot());

    const ISA_REGISTER_CLASS_INFO *registers = ISA_REGISTER_CLASS_Info(gpr);
    assert(ISA_REGISTER_CLASS_INFO_Last_Reg(registers) == 31);
    assert(ISA_REGISTER_CLASS_INFO_Bit_Size(registers) == 64);
    for (int reg = 0; reg < 32; ++reg) {
        int saved = reg == 8 || reg == 9 || (reg >= 18 && reg <= 27);
        assert(ABI_PROPERTY_Is_allocatable(gpr, reg) == (reg >= 5 && reg < 31));
        assert(ABI_PROPERTY_Is_callee(gpr, reg) == saved);
        assert(ABI_PROPERTY_Is_caller(gpr, reg) == (reg == 1 || (reg >= 5 && !saved)));
        assert(ABI_PROPERTY_Is_func_arg(gpr, reg) == (reg >= 10 && reg <= 17));
        assert(ABI_PROPERTY_Is_func_val(gpr, reg) == (reg == 10 || reg == 11));
    }
    assert(ABI_PROPERTY_Is_zero(gpr, 0));
    assert(ABI_PROPERTY_Is_ret_addr(gpr, 1));
    assert(ABI_PROPERTY_Is_stack_ptr(gpr, 2));
    assert(ABI_PROPERTY_Is_global_ptr(gpr, 3));
    assert(ABI_PROPERTY_Is_thread_ptr(gpr, 4));
    assert(ABI_PROPERTY_Is_frame_ptr(gpr, 8));
    assert(strcmp(ABI_PROPERTY_Reg_Name(gpr, 10), "a0") == 0);
    assert(strcmp(ABI_PROPERTY_Reg_Name(gpr, 31), "t6") == 0);
    const ISA_REGISTER_CLASS fpr = ISA_REGISTER_CLASS_float;
    const ISA_REGISTER_CLASS_INFO *float_registers = ISA_REGISTER_CLASS_Info(fpr);
    assert(ISA_REGISTER_CLASS_INFO_Last_Reg(float_registers) == (float_enabled ? 31 : 0));
    assert(ISA_REGISTER_CLASS_INFO_Bit_Size(float_registers) == 64);
    for (int reg = 0; reg < 32; ++reg) {
        const int saved = reg == 8 || reg == 9 || (reg >= 18 && reg <= 27);
        assert(ABI_PROPERTY_Is_allocatable(fpr, reg));
        assert(ABI_PROPERTY_Is_callee(fpr, reg) == (hard_float && saved));
        assert(ABI_PROPERTY_Is_caller(fpr, reg) == (!hard_float || !saved));
        assert(ABI_PROPERTY_Is_func_arg(fpr, reg) == (hard_float && reg >= 10 && reg <= 17));
    }
    if (hard_float) {
        assert(strcmp(ABI_PROPERTY_Reg_Name(fpr, 10), "fa0") == 0);
        assert(strcmp(ABI_PROPERTY_Reg_Name(fpr, 8), "fs0") == 0);
    }
    const ISA_REGISTER_CLASS vr = ISA_REGISTER_CLASS_vector;
    const ISA_REGISTER_CLASS_INFO *vectors = ISA_REGISTER_CLASS_Info(vr);
    assert(ISA_REGISTER_CLASS_INFO_Last_Reg(vectors) == (vector_enabled ? 31 : 0));
    assert(!ABI_PROPERTY_Is_allocatable(vr, 0));
    if (vector_enabled) {
        assert(strcmp(ISA_REGISTER_CLASS_INFO_Reg_Name(vectors, 1), "v1") == 0);
        for (int reg = 1; reg < 32; ++reg) {
            assert(ABI_PROPERTY_Is_allocatable(vr, reg) && ABI_PROPERTY_Is_caller(vr, reg));
            assert(!ABI_PROPERTY_Is_callee(vr, reg) && !ABI_PROPERTY_Is_func_arg(vr, reg));
        }
    }

    /* Membership follows the ISA, independently of TOP enumeration order. */
    const struct {
        TOP top;
        int available;
    } members[] = {
        {TOP_add, 1}, {TOP_addi, 1}, {TOP_ld, 1}, {TOP_sd, 1},
        {TOP_auipc_pcrel, 1}, {TOP_auipc_got, 1}, {TOP_addi_pcrel, 1}, {TOP_ld_pcrel, 1},
        {TOP_mul, 1}, {TOP_div, 1}, {TOP_jal, 1}, {TOP_jalr, 1},
        {TOP_jal_call, 1}, {TOP_jalr_call, 1}, {TOP_ret, 1},
        {TOP_spadjust, 1},
        {TOP_amoadd_d_aqrl, atomic_enabled}, {TOP_lr_w, atomic_enabled},
        {TOP_sc_w_rl, atomic_enabled}, {TOP_fence_rw_rw, atomic_enabled},
        {TOP_fadd_d, float_enabled}, {TOP_fld, float_enabled},
        {TOP_fcvt_d_s, float_enabled}, {TOP_fsgnjn_s, float_enabled},
        {TOP_fcvt_w_s_rmm, float_enabled}, {TOP_fcvt_w_d_rmm, float_enabled},
        {TOP_fcvt_l_s_rmm, float_enabled}, {TOP_fcvt_l_d_rmm, float_enabled},
        {TOP_fmv_w_x, float_enabled}, {TOP_fmv_d_x, float_enabled},
        {TOP_fmv_x_w, float_enabled}, {TOP_fmv_x_d, float_enabled},
        {TOP_vsetvli_e32m1, vector_enabled}, {TOP_vadd_vv, vector_enabled},
        {TOP_vle64_v_masked, vector_enabled}, {TOP_vse64_v_masked, vector_enabled},
    };
    for (size_t index = 0; index < sizeof(members) / sizeof(members[0]); ++index) {
        assert(ISA_SUBSET_Member(subset, members[index].top) == members[index].available);
    }
    for (int index = 0; index < TOP_count; ++index) {
        TOP top = (TOP)index;
        /* Optional extensions can own TOPs outside the RV64GCV subset. */
        int available = 0;
        for (int extension = ISA_SUBSET_MIN; extension <= ISA_SUBSET_MAX; ++extension)
            available |= ISA_SUBSET_Member((ISA_SUBSET)extension, top);
        assert(available);
        assert(TSI_Id(top) != 0);
        if (!TOP_is_dummy(top) && !TOP_is_simulated(top)) {
            assert(ISA_PRINT_Info(top) != NULL);
            assert(ISA_PACK_Inst_Words(top) == 1);
            assert(TSI_Resource_Requirement(top) != NULL);
        }
    }
    assert(TOP_is_load(TOP_ld));
    assert(TOP_is_store(TOP_sd));
    assert(TOP_is_load(TOP_ld_pcrel));
    assert(TOP_Relocatable_Operand(TOP_auipc_pcrel, NULL) == 0);
    assert(TOP_Relocatable_Operand(TOP_ld_pcrel, NULL) == 1);
    assert(TOP_is_cond(TOP_beq) && TOP_is_xfer(TOP_beq));
    assert(TOP_is_imul(TOP_mulw) && TOP_is_idiv(TOP_remuw));
    assert(TOP_is_fadd(TOP_fadd_d) && TOP_is_fsub(TOP_fsub_d));
    assert(TOP_is_fmul(TOP_fmul_d) && TOP_is_fdiv(TOP_fdiv_d));
    assert(!TOP_is_mem_fill_type(TOP_ld));
    assert(!TOP_is_f_group(TOP_add) && !TOP_is_l_group(TOP_add));
    assert(TOP_is_xfer(TOP_jal_call) && TOP_is_call(TOP_jal_call));
    assert(TOP_is_xfer(TOP_jalr_call) && TOP_is_call(TOP_jalr_call));
    assert(!TOP_is_call(TOP_jal) && !TOP_is_call(TOP_jalr));
    assert(TOP_is_xfer(TOP_ret) && TOP_is_ijump(TOP_ret) && !TOP_is_call(TOP_ret));
    const ISA_OPERAND_INFO *addition = ISA_OPERAND_Info(TOP_add);
    assert(ISA_OPERAND_INFO_Results(addition) == 1);
    assert(ISA_OPERAND_INFO_Operands(addition) == 2);
    assert(ISA_OPERAND_INFO_Use(addition, 0) == OU_opnd1);
    assert(ISA_OPERAND_INFO_Use(addition, 1) == OU_opnd2);
    assert(ISA_OPERAND_VALTYP_Register_Class(ISA_OPERAND_INFO_Result(addition, 0)) == gpr);
    assert(ISA_OPERAND_VALTYP_Register_Class(ISA_OPERAND_INFO_Operand(addition, 0)) == gpr);
    assert(ISA_OPERAND_VALTYP_Register_Class(ISA_OPERAND_INFO_Operand(addition, 1)) == gpr);
    const ISA_OPERAND_INFO *ret = ISA_OPERAND_Info(TOP_ret);
    assert(ISA_OPERAND_INFO_Results(ret) == 0);
    assert(ISA_OPERAND_INFO_Operands(ret) == 1);
    assert(ISA_OPERAND_INFO_Use(ret, 0) == OU_target);
    assert(ISA_OPERAND_VALTYP_Register_Class(ISA_OPERAND_INFO_Operand(ret, 0)) == gpr);
    const TOP amo = TOP_amoadd_d_aqrl;
    const ISA_OPERAND_INFO *atomic_operands = ISA_OPERAND_Info(amo);
    assert(TOP_is_load(amo) && TOP_is_store(amo) && TOP_is_side_effects(amo) && TOP_is_memtrap(amo));
    assert(ISA_OPERAND_INFO_Results(atomic_operands) == 1);
    assert(ISA_OPERAND_INFO_Operands(atomic_operands) == 2);
    assert(ISA_OPERAND_INFO_Use(atomic_operands, 0) == OU_storeval);
    assert(ISA_OPERAND_INFO_Use(atomic_operands, 1) == OU_base);
    assert(ISA_OPERAND_INFO_Operands(ISA_OPERAND_Info(TOP_sd)) == 3);
    assert(ISA_OPERAND_INFO_Use(ISA_OPERAND_Info(TOP_sd), 0) == OU_storeval);
    assert(TOP_Relocatable_Operand(TOP_sd, NULL) == 2);
    assert(ISA_LC_Value_In_Class(-2048, LC_simm12));
    assert(ISA_LC_Value_In_Class(2047, LC_simm12));
    assert(!ISA_LC_Value_In_Class(-2049, LC_simm12));
    assert(!ISA_LC_Value_In_Class(2048, LC_simm12));
    assert(ISA_LC_Value_In_Class(63, LC_uimm6));
    assert(!ISA_LC_Value_In_Class(32, LC_uimm5));

    ISA_PACK_INST word[1];
    INT64 results[ISA_OPERAND_max_results] = {10};
    INT64 operands[ISA_OPERAND_max_operands] = {2, -2048};
    assert(TI_ASM_Pack_Inst(TOP_ld, results, operands, word) == 1);
    assert(word[0] == 0x80013503);
    operands[0] = 10;
    operands[1] = 2;
    operands[2] = 2047;
    assert(TI_ASM_Pack_Inst(TOP_sd, results, operands, word) == 1);
    assert(word[0] == 0x7ea13fa3);
    operands[0] = 1;
    operands[1] = 2;
    operands[2] = -4;
    assert(TI_ASM_Pack_Inst(TOP_beq, results, operands, word) == 1);
    assert(word[0] == 0xfe208ee3);
    assert(TI_ASM_Unpack_Inst(word, (ISA_EXEC_UNIT)0, results, operands, FALSE) == TOP_UNDEFINED);

    operands[0] = 11;
    operands[1] = 10;
    assert(TI_ASM_Pack_Inst(amo, results, operands, word) == 1);
    assert(word[0] == 0x06b5352f);
    assert(TI_ASM_Pack_Inst(TOP_amoxor_d_aqrl, results, operands, word) == 1);
    assert(word[0] == 0x26b5352f);
    assert(TI_ASM_Pack_Inst(TOP_fence_rw_rw, results, operands, word) == 1);
    assert(word[0] == 0x0330000f);
    operands[0] = 10;
    operands[1] = 11;
    assert(TI_ASM_Pack_Inst(TOP_fadd_d, results, operands, word) == 1);
    assert(word[0] == 0x02b57553);
    assert(TOP_is_flop(TOP_fadd_d) && TOP_is_defs_fcr(TOP_fadd_d) && TOP_is_refs_fcr(TOP_fadd_d));
    assert(TI_ASM_Pack_Inst(TOP_fmv_d_x, results, operands, word) == 1);
    assert(word[0] == 0xf2050553);
    assert(TI_ASM_Pack_Inst(TOP_fmv_x_d, results, operands, word) == 1);
    assert(word[0] == 0xe2050553);
    assert(!TOP_is_defs_fcr(TOP_fmv_d_x) && !TOP_is_refs_fcr(TOP_fmv_d_x));
    assert(!TOP_is_defs_fcr(TOP_fmv_x_d) && !TOP_is_refs_fcr(TOP_fmv_x_d));
    /* RMM fixes rm=100, writes accrued FP flags and does not read frm. */
    assert(TOP_is_defs_fcr(TOP_fcvt_w_s_rmm) && !TOP_is_refs_fcr(TOP_fcvt_w_s_rmm));
    assert(TOP_is_defs_fcr(TOP_fcvt_w_d_rmm) && !TOP_is_refs_fcr(TOP_fcvt_w_d_rmm));
    results[0] = 10;
    operands[0] = 10;
    assert(TI_ASM_Pack_Inst(TOP_fcvt_w_s_rmm, results, operands, word) == 1);
    assert(word[0] == 0xc0054553);
    assert(TI_ASM_Pack_Inst(TOP_fcvt_w_d_rmm, results, operands, word) == 1);
    assert(word[0] == 0xc2054553);
    results[0] = 10;
    operands[0] = 10;
    operands[1] = 11;
    assert(TI_ASM_Pack_Inst(TOP_add, results, operands, word) == 1);
    assert(word[0] == 0x00b50533);
    results[0] = 1;
    operands[0] = 0;
    assert(TI_ASM_Pack_Inst(TOP_jal_call, results, operands, word) == 1);
    assert(word[0] == 0x000000ef);
    operands[0] = 11;
    operands[1] = 0;
    assert(TI_ASM_Pack_Inst(TOP_jalr_call, results, operands, word) == 1);
    assert(word[0] == 0x000580e7);
    operands[0] = 1;
    assert(TI_ASM_Pack_Inst(TOP_ret, results, operands, word) == 1);
    assert(word[0] == 0x00008067);

    const char *print_operands[ISA_OPERAND_max_operands] = {"x10", "x2", "2047"};
    const char *print_results[ISA_OPERAND_max_results] = {NULL};
    char output[64];
    FILE *stream = tmpfile();
    assert(stream != NULL);
    assert(TI_ASM_Print_Inst(TOP_sd, print_results, print_operands, stream) > 0);
    rewind(stream);
    assert(fgets(output, sizeof(output), stream) != NULL);
    assert(strcmp(output, "sd x10,2047(x2)") == 0);
    fclose(stream);
    print_operands[0] = "a1";
    print_operands[1] = "a0";
    print_results[0] = "a0";
    stream = tmpfile();
    assert(stream != NULL);
    assert(TI_ASM_Print_Inst(amo, print_results, print_operands, stream) > 0);
    rewind(stream);
    assert(fgets(output, sizeof(output), stream) != NULL);
    assert(strcmp(output, "amoadd.d.aqrl a0,a1,(a0)") == 0);
    fclose(stream);
    print_operands[0] = "ra";
    stream = tmpfile();
    assert(stream != NULL);
    assert(TI_ASM_Print_Inst(TOP_ret, print_results, print_operands, stream) > 0);
    rewind(stream);
    assert(fgets(output, sizeof(output), stream) != NULL);
    assert(strcmp(output, "jalr zero,0(ra)") == 0);
    fclose(stream);
    print_operands[0] = "fa0";
    print_results[0] = "a0";
    stream = tmpfile();
    assert(stream != NULL);
    assert(TI_ASM_Print_Inst(TOP_fcvt_w_d_rmm, print_results, print_operands, stream) > 0);
    rewind(stream);
    assert(fgets(output, sizeof(output), stream) != NULL);
    assert(strcmp(output, "fcvt.w.d a0,fa0,rmm") == 0);
    fclose(stream);
    assert(TOP_is_side_effects(TOP_vsetvli_e32m1));
    assert(TOP_is_load(TOP_vle32_v) && TOP_is_store(TOP_vse32_v));
    assert(ISA_OPERAND_INFO_Use(ISA_OPERAND_Info(TOP_vle32_v), 0) == OU_base);
    assert(ISA_OPERAND_INFO_Use(ISA_OPERAND_Info(TOP_vse32_v), 0) == OU_storeval);
    results[0] = 5;
    operands[0] = 13;
    assert(TI_ASM_Pack_Inst(TOP_vsetvli_e32m1, results, operands, word) == 1);
    assert(word[0] == 0x0d06f2d7);
    results[0] = 1;
    operands[0] = 11;
    assert(TI_ASM_Pack_Inst(TOP_vle32_v, results, operands, word) == 1);
    assert(word[0] == 0x0205e087);
    const ISA_OPERAND_INFO *compare = ISA_OPERAND_Info(TOP_vmsne_vi_zero);
    assert(ISA_OPERAND_VALTYP_Register_Subclass(ISA_OPERAND_INFO_Result(compare, 0)) ==
           ISA_REGISTER_SUBCLASS_v0);
    const ISA_OPERAND_INFO *load = ISA_OPERAND_Info(TOP_vle32_v_masked);
    const ISA_OPERAND_INFO *add = ISA_OPERAND_Info(TOP_vadd_vv_masked);
    const ISA_OPERAND_INFO *store = ISA_OPERAND_Info(TOP_vse32_v_masked);
    assert(TOP_is_load(TOP_vle32_v_masked) && TOP_is_store(TOP_vse32_v_masked));
    assert(ISA_OPERAND_INFO_Use(load, 1) == OU_predicate);
    assert(ISA_OPERAND_INFO_Use(add, 2) == OU_predicate);
    assert(ISA_OPERAND_INFO_Use(store, 2) == OU_predicate);
    assert(ISA_OPERAND_VALTYP_Register_Subclass(ISA_OPERAND_INFO_Operand(load, 1)) ==
           ISA_REGISTER_SUBCLASS_v0);
    assert(ISA_OPERAND_VALTYP_Register_Subclass(ISA_OPERAND_INFO_Operand(add, 2)) ==
           ISA_REGISTER_SUBCLASS_v0);
    assert(ISA_OPERAND_VALTYP_Register_Subclass(ISA_OPERAND_INFO_Operand(store, 2)) ==
           ISA_REGISTER_SUBCLASS_v0);
    results[0] = 0;
    operands[0] = 1;
    assert(TI_ASM_Pack_Inst(TOP_vmsne_vi_zero, results, operands, word) == 1);
    assert(word[0] == 0x66103057);
    results[0] = 1;
    operands[0] = 11;
    operands[1] = 0;
    assert(TI_ASM_Pack_Inst(TOP_vle32_v_masked, results, operands, word) == 1);
    assert(word[0] == 0x0005e087);
    operands[0] = 1;
    operands[1] = 2;
    operands[2] = 0;
    assert(TI_ASM_Pack_Inst(TOP_vadd_vv_masked, results, operands, word) == 1);
    assert(word[0] == 0x001100d7);
    operands[1] = 10;
    assert(TI_ASM_Pack_Inst(TOP_vse32_v_masked, results, operands, word) == 1);
    assert(word[0] == 0x000560a7);
    assert(TOP_is_side_effects(TOP_vsetvli_e64m1));
    assert(TOP_is_load(TOP_vle64_v) && TOP_is_load(TOP_vle64_v_masked));
    assert(TOP_is_store(TOP_vse64_v) && TOP_is_store(TOP_vse64_v_masked));
    assert(ISA_OPERAND_INFO_Use(ISA_OPERAND_Info(TOP_vle64_v_masked), 1) == OU_predicate);
    assert(ISA_OPERAND_INFO_Use(ISA_OPERAND_Info(TOP_vse64_v_masked), 2) == OU_predicate);
    results[0] = 5;
    operands[0] = 13;
    assert(TI_ASM_Pack_Inst(TOP_vsetvli_e64m1, results, operands, word) == 1);
    assert(word[0] == 0x0d86f2d7);
    results[0] = 1;
    operands[0] = 11;
    operands[1] = 0;
    assert(TI_ASM_Pack_Inst(TOP_vle64_v, results, operands, word) == 1);
    assert(word[0] == 0x0205f087);
    assert(TI_ASM_Pack_Inst(TOP_vle64_v_masked, results, operands, word) == 1);
    assert(word[0] == 0x0005f087);
    operands[0] = 1;
    operands[1] = 10;
    operands[2] = 0;
    assert(TI_ASM_Pack_Inst(TOP_vse64_v, results, operands, word) == 1);
    assert(word[0] == 0x020570a7);
    assert(TI_ASM_Pack_Inst(TOP_vse64_v_masked, results, operands, word) == 1);
    assert(word[0] == 0x000570a7);
    printf("%s/%s/generic tables initialized and checked\n", argv[1], ABI_PROPERTIES_ABI_Name(abi));
    return 0;
}
