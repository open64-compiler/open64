// Supply conservative cache parameters to shared RV64 compiler phases.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#include "defs.h"
#include "config_cache.h"

// The generic processor has no fixed cache hierarchy. Leave the default
// levels unspecified so the shared option merger can apply explicit values.
void MHD::Initialize()
{
}
