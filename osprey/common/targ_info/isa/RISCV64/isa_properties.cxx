// Classify RV64 operation effects and properties for shared consumers.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "isa_properties_gen.h"
#include "rv64_ops.h"
#include "corev_ops.h"

// Generate the RV64 register, memory, and floating-environment properties.
int main()
{
  ISA_Properties_Begin("RISCV64");
  Instruction_Group(ISA_Property_Create("load"), XCVELW_OPS(CORE_V_TOP) RV64_LOAD(RV64_TOP) RV64_FP_LOAD(RV64_TOP) TOP_ld_pcrel, TOP_lw_pcrel,
                    RV64_ATOMIC(RV64_TOP) RV64_LR(RV64_TOP)
                    RV64_VLOAD(RV64_TOP) RV64_VLOAD_MASKED(RV64_TOP)
                    RV64_VLOAD64(RV64_TOP) RV64_VLOAD64_MASKED(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("store"), RV64_STORE(RV64_TOP) RV64_FP_STORE(RV64_TOP)
                    RV64_ATOMIC(RV64_TOP) RV64_SC(RV64_TOP)
                    RV64_VSTORE(RV64_TOP) RV64_VSTORE_MASKED(RV64_TOP)
                    RV64_VSTORE64(RV64_TOP) RV64_VSTORE64_MASKED(RV64_TOP) TOP_UNDEFINED);
  // Trap returns terminate the block just like ordinary returns. Shared
  // scheduling must keep context and stack restoration before the transfer.
  Instruction_Group(ISA_Property_Create("xfer"), RV64_BRANCH(RV64_TOP)
                    RV64_TRAP_RETURNS(RV64_TOP)
                    RV64_J(RV64_TOP) RV64_JR(RV64_TOP)
                    RV64_LINK_TRANSFERS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("cond"), RV64_BRANCH(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("jump"), TOP_jal, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("ijump"), TOP_jalr, TOP_ret,
                    RV64_TRAP_RETURNS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("iadd"), TOP_add, TOP_addw, TOP_addi, TOP_addiw, TOP_addi_pcrel, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("same_res"), XCVALU_NORMALIZE_REGISTER(CORE_V_TOP)
                    XCVMAC_REGISTER(CORE_V_TOP) XCVMAC_ACCUMULATE_IMMEDIATE(CORE_V_TOP)
                    TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("isub"), TOP_sub, TOP_subw, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("imul"), TOP_mul, TOP_mulh, TOP_mulhsu, TOP_mulhu, TOP_mulw, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("idiv"), TOP_div, TOP_divu, TOP_divw, TOP_divuw,
                    TOP_rem, TOP_remu, TOP_remw, TOP_remuw, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("icmp"), TOP_slt, TOP_sltu, TOP_slti, TOP_sltiu, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("iand"), TOP_and, TOP_andi, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("ior"), TOP_or, TOP_ori, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("ixor"), TOP_xor, TOP_xori, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("commutative"), TOP_add, TOP_addw, TOP_and, TOP_or, TOP_xor,
                    TOP_mul, TOP_mulh, TOP_mulhu, TOP_mulw, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("noop"), TOP_nop, TOP_noop, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("dummy"), RV64_DUMMY_OPS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("simulated"), RV64_SIMULATED_OPS(RV64_TOP)
                    RV64_ATOMIC_PSEUDOS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("select"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("prefetch"), RV64_ZICBOP(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("cache_block"), RV64_CACHE_BLOCK(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("likely"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("uniq_res"), TOP_frame_addr,
                    RV64_ATOMIC_PSEUDOS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("predicated"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("defs_fpu_int"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("unalign_ld"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("unalign_store"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("defs_fcc"), TOP_UNDEFINED);
  // Comparisons and extrema can accrue invalid without reading the rounding mode.
  Instruction_Group(ISA_Property_Create("defs_fcr"), RV64_FP_ARITH(RV64_TOP)
                    RV64_FP_MINMAX(RV64_TOP)
                    RV64_FP_COMPARE(RV64_TOP) RV64_FP_CONVERSIONS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("refs_fcr"), RV64_FP_ARITH(RV64_TOP)
                    RV64_FP_FROM_INT(RV64_TOP) RV64_FP_DYNAMIC_INT(RV64_TOP)
                    TOP_fcvt_s_d, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("flop"), RV64_FP_ARITH(RV64_TOP)
                    RV64_FP_MINMAX(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("fadd"), TOP_fadd_s, TOP_fadd_d, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("fsub"), TOP_fsub_s, TOP_fsub_d, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("fmul"), TOP_fmul_s, TOP_fmul_d, TOP_UNDEFINED);
  // Ordinary loads restore spills. The ISA has no fixed issue groups.
  Instruction_Group(ISA_Property_Create("mem_fill_type"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("f_group"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("l_group"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("branch_predict"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("access_reg_bank"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("var_opnds"), TOP_asm, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("call"), RV64_CALL_DIRECT(RV64_TOP)
                    RV64_CALL_INDIRECT(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("atomic_rmw"), RV64_ATOMIC(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("atomic_reservation"),
                    RV64_ATOMIC_PSEUDOS(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("atomic_word"), RV64_ATOMIC_WORD(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("side_effects"), RV64_PAUSE(RV64_TOP)
                    XCVELW_OPS(CORE_V_TOP) RV64_ATOMIC(RV64_TOP) RV64_ATOMIC_PSEUDOS(RV64_TOP)
                    RV64_LR(RV64_TOP)
                    RV64_SC(RV64_TOP) RV64_FENCE(RV64_TOP) RV64_CACHE_BLOCK(RV64_TOP)
                    RV64_VSET(RV64_TOP) RV64_VSET64(RV64_TOP) TOP_ecall, TOP_ebreak, TOP_UNDEFINED);
  // IEEE arithmetic accrues flags without taking a trap, and integer
  // division defines its result even for a zero divisor.
  Instruction_Group(ISA_Property_Create("ftrap"), TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("fdiv"), TOP_fdiv_s, TOP_fdiv_d, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("itrap"), TOP_ecall, TOP_ebreak, TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("memtrap"), XCVELW_OPS(CORE_V_TOP) RV64_LOAD(RV64_TOP) RV64_STORE(RV64_TOP) TOP_ld_pcrel, TOP_lw_pcrel,
                    RV64_FP_MEMORY(RV64_TOP) RV64_CACHE_BLOCK(RV64_TOP)
                    RV64_ATOMIC(RV64_TOP) RV64_LR(RV64_TOP) RV64_SC(RV64_TOP)
                    RV64_VLOAD(RV64_TOP) RV64_VSTORE(RV64_TOP)
                    RV64_VLOAD_MASKED(RV64_TOP) RV64_VSTORE_MASKED(RV64_TOP)
                    RV64_VLOAD64(RV64_TOP) RV64_VSTORE64(RV64_TOP)
                    RV64_VLOAD64_MASKED(RV64_TOP) RV64_VSTORE64_MASKED(RV64_TOP) TOP_UNDEFINED);
  Instruction_Group(ISA_Property_Create("unsafe"), XCVELW_OPS(CORE_V_TOP) RV64_STORE(RV64_TOP) RV64_FP_STORE(RV64_TOP)
                    RV64_BRANCH(RV64_TOP)
                    RV64_ATOMIC(RV64_TOP) RV64_LR(RV64_TOP) RV64_SC(RV64_TOP)
                    RV64_FENCE(RV64_TOP) RV64_VECTOR(RV64_TOP) RV64_CACHE_BLOCK(RV64_TOP)
                    RV64_J(RV64_TOP) RV64_JR(RV64_TOP)
                    TOP_ecall, TOP_ebreak, TOP_UNDEFINED);
  ISA_Properties_End();
  return 0;
}
