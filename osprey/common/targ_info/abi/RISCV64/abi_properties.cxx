// Generate the scalar RISC-V ABIs' register signatures, names, and roles.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "targ_isa_registers.h"
#include "abi_properties_gen.h"

int main()
{
  ABI_Properties_Begin("RISCV64");
  ABI_PROPERTY allocatable = Create_Reg_Property("allocatable");
  ABI_PROPERTY callee = Create_Reg_Property("callee");
  ABI_PROPERTY caller = Create_Reg_Property("caller");
  ABI_PROPERTY func_arg = Create_Reg_Property("func_arg");
  ABI_PROPERTY func_val = Create_Reg_Property("func_val");
  ABI_PROPERTY zero = Create_Reg_Property("zero");
  ABI_PROPERTY ret_addr = Create_Reg_Property("ret_addr");
  ABI_PROPERTY stack_ptr = Create_Reg_Property("stack_ptr");
  ABI_PROPERTY frame_ptr = Create_Reg_Property("frame_ptr");
  ABI_PROPERTY global_ptr = Create_Reg_Property("global_ptr");
  ABI_PROPERTY thread_ptr = Create_Reg_Property("thread_ptr");

  // Share GPR roles across the scalar ABIs. The selected ISA supplies XLEN.
  // The D ABIs also use independent floating arguments and preserves fs0-fs11.
  const char *abis[] = {"lp64", "lp64d", "ilp32", "ilp32d",
                        "ilp32e", "lp64e", "ilp32f", "lp64f"};
  for (unsigned abi = 0; abi < sizeof(abis) / sizeof(abis[0]); ++abi) {
    // Select by calling convention. E has six argument registers, no a6/a7
    // and no s2-s11. F uses the ordinary register bank with ABI_FLEN 32.
    const bool embedded = abi == 4 || abi == 5;
    const bool hard_float = abi == 1 || abi == 3 || abi == 6 || abi == 7;
    const bool vector_abi = abi == 1;
    Begin_ABI(abis[abi]);
    const ISA_REGISTER_CLASS gpr = ISA_REGISTER_CLASS_integer;
    // x0 through x4 have dedicated roles. Late assembly branch expansion
    // uses x31 (t6) across a taken edge. x8 is available without a frame pointer.
    if (embedded) {
      Reg_Property_Range(allocatable, gpr, 5, 15);
      Reg_Property(callee, gpr, 8, 9, -1);
      Reg_Property(caller, gpr, 1, 5, 6, 7, 10, 11, 12, 13, 14, 15, -1);
      Reg_Property_Range(func_arg, gpr, 10, 15);
    } else {
      Reg_Property_Range(allocatable, gpr, 5, 30);
      Reg_Property(callee, gpr, 8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, -1);
      Reg_Property(caller, gpr, 1, 5, 6, 7, 10, 11, 12, 13, 14, 15, 16, 17,
                   28, 29, 30, 31, -1);
      Reg_Property_Range(func_arg, gpr, 10, 17);
    }
    Reg_Property_Range(func_val, gpr, 10, 11);
    Reg_Property(zero, gpr, 0, -1);
    Reg_Property(ret_addr, gpr, 1, -1);
    Reg_Property(stack_ptr, gpr, 2, -1);
    Reg_Property(global_ptr, gpr, 3, -1);
    Reg_Property(thread_ptr, gpr, 4, -1);
    Reg_Property(frame_ptr, gpr, 8, -1);
    const char *abi_names[] = {
      "zero", "ra", "sp", "gp", "tp", "t0", "t1", "t2",
      "s0", "s1", "a0", "a1", "a2", "a3", "a4", "a5",
      "a6", "a7", "s2", "s3", "s4", "s5", "s6", "s7",
      "s8", "s9", "s10", "s11", "t3", "t4", "t5", "t6"
    };
    Reg_Names(gpr, 0, 31, abi_names);
    // F/D instructions can use scratch FPRs with the integer ABI on
    // an F/D ISA. ISA/subset admission still controls instruction availability.
    const ISA_REGISTER_CLASS fpr = ISA_REGISTER_CLASS_float;
    Reg_Property_Range(allocatable, fpr, 0, 31);
    if (hard_float) {
      Reg_Property(callee, fpr, 8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, -1);
      Reg_Property(caller, fpr, 0, 1, 2, 3, 4, 5, 6, 7, 10, 11, 12, 13, 14, 15, 16, 17,
                   28, 29, 30, 31, -1);
      Reg_Property_Range(func_arg, fpr, 10, 17);
      Reg_Property_Range(func_val, fpr, 10, 11);
      // The standard scalar ABI treats RVV registers as caller-saved. Leave
      // v0 unavailable to allocation so mask uses have a separate register.
      const ISA_REGISTER_CLASS vr = ISA_REGISTER_CLASS_vector;
      if (vector_abi) {
        Reg_Property_Range(allocatable, vr, 1, 31);
        Reg_Property_Range(caller, vr, 0, 31);
      }
    } else {
      Reg_Property_Range(caller, fpr, 0, 31);
    }
    const char *float_names[] = {
      "ft0", "ft1", "ft2", "ft3", "ft4", "ft5", "ft6", "ft7",
      "fs0", "fs1", "fa0", "fa1", "fa2", "fa3", "fa4", "fa5",
      "fa6", "fa7", "fs2", "fs3", "fs4", "fs5", "fs6", "fs7",
      "fs8", "fs9", "fs10", "fs11", "ft8", "ft9", "ft10", "ft11"
    };
    Reg_Names(fpr, 0, 31, float_names);
  }
  ABI_Properties_End();
  return 0;
}
