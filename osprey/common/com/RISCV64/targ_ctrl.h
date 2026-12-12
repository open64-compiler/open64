// Define RV64 defaults for the shared compiler control table.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef targ_ctrl_INCLUDED
#define targ_ctrl_INCLUDED

// Frontend controls include this after declaring STR_LIST and use the
// compiler target name as the sole accepted local control value.
static STR_LIST Targ_1 = {"RISCV64", NULL};

#define Possible_Targets Targ_1
#define TARG_FIRST_DEF 0
#define TARG_SECOND_DEF 0

#endif
