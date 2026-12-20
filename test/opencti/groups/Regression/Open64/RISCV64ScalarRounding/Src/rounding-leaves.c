/* Explicit scalar compatibility builtin calls through normal WHIRL lowering. */
#define DEFINE_ROUND(name, input, output, builtin) \
  output name(input value) { return builtin(value); }

DEFINE_ROUND(iceil_d, double, int, __builtin_iceil)
DEFINE_ROUND(iceil_s, float, int, __builtin_iceilf)
DEFINE_ROUND(ifloor_d, double, int, __builtin_ifloor)
DEFINE_ROUND(ifloor_s, float, int, __builtin_ifloorf)
DEFINE_ROUND(irint_d, double, int, __builtin_irint)
DEFINE_ROUND(irint_s, float, int, __builtin_irintf)
DEFINE_ROUND(llceil_d, double, long long, __builtin_llceil)
DEFINE_ROUND(llceil_s, float, long long, __builtin_llceilf)
DEFINE_ROUND(llfloor_d, double, long long, __builtin_llfloor)
DEFINE_ROUND(llfloor_s, float, long long, __builtin_llfloorf)
