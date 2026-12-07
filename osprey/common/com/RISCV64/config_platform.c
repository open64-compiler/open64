#include "config_platform.h"

PLATFORM Platform = IP0;
static char generic_processor[] = "generic";
static PLATFORM_OPTIONS generic_platform = { IP0, generic_processor };

/* The freestanding target has one generic platform policy. */
PLATFORM_OPTIONS *Get_Platform_Options(char *name)
{
  (void)name;
  return &generic_platform;
}
