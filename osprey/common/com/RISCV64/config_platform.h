// Expose RV64 platform discovery used by compiler configuration.
// Scope and validation are defined in doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

#ifndef config_platform_INCLUDED
#define config_platform_INCLUDED

#ifdef __cplusplus
extern "C" {
#endif

typedef enum { IP0 } PLATFORM;
typedef struct {
  PLATFORM id;
  char *pname;
} PLATFORM_OPTIONS;

extern PLATFORM Platform;
#define POPTS_id(options) ((options)->id)
#define POPTS_pname(options) ((options)->pname)

extern PLATFORM_OPTIONS *Get_Platform_Options(char *name);

#ifdef __cplusplus
}
#endif
#endif
