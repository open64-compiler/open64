// Describe the RV64 literal classes used in instruction legality checks.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "isa_lits_gen.h"

int main()
{
  ISA_Lits_Begin();
  ISA_Create_Lit_Class("simm12", SIGNED, SignedBitRange(12), LIT_RANGE_END);
  ISA_Create_Lit_Class("uimm5", UNSIGNED, UnsignedBitRange(5), LIT_RANGE_END);
  ISA_Create_Lit_Class("uimm6", UNSIGNED, UnsignedBitRange(6), LIT_RANGE_END);
  ISA_Create_Lit_Class("uimm20", UNSIGNED, UnsignedBitRange(20), LIT_RANGE_END);
  // These PC-relative literals are byte displacements. CG must also check
  // target alignment before choosing a fixed-width RV64 control transfer.
  ISA_Create_Lit_Class("pcrel13", SIGNED, SignedBitRange(13), LIT_RANGE_END);
  ISA_Create_Lit_Class("pcrel21", SIGNED, SignedBitRange(21), LIT_RANGE_END);
  ISA_Lits_End();
  return 0;
}
