// Provide the RV64 decoder table interface for this assembly-output port.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "topcode.h"
#include "isa_decode_gen.h"
#include "targ_isa_bundle.h"

int main()
{
  // This port's assembly boundary leaves binary decoding to external tools.
  // An empty dispatch state resolves all encodings to TOP_UNDEFINED.
  ISA_Decode_Begin("RISCV64");
  Initial_State(Create_Unit_State("unsupported", 0, 1));
  ISA_Decode_End();
  return 0;
}
