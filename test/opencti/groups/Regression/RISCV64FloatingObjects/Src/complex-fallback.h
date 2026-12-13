/* Shared declarations for both sides of the GCC/Open64 ABI checks. */
typedef _Complex float abi_cf;
typedef _Complex double abi_cd;

#define ABI_GPR7 unsigned long g0, unsigned long g1, unsigned long g2, \
                 unsigned long g3, unsigned long g4, unsigned long g5, unsigned long g6
#define ABI_GPR_VALUES g0, g1, g2, g3, g4, g5, g6
#define ABI_TEST_INTS 10, 11, 12, 13, 14, 15, 16
#ifdef TEST_PRESSURE
#define ABI_FPR7 double f0, double f1, double f2, double f3, double f4, double f5, double f6,
#define ABI_FPR_VALUES f0, f1, f2, f3, f4, f5, f6,
#define ABI_TEST_FLOATS 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0,
#else
#define ABI_FPR7
#define ABI_FPR_VALUES
#define ABI_TEST_FLOATS
#endif

abi_cf complex_fallback_swap(ABI_FPR7 abi_cf pair, double tail);
abi_cd complex_fallback_split(ABI_GPR7, ABI_FPR7 abi_cd pair, double tail);
abi_cd complex_fallback_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_cd pair, double tail);
abi_cd complex_fallback_call(ABI_GPR7, ABI_FPR7 abi_cd pair, double tail);
abi_cd complex_fallback_call_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_cd pair, double tail);
abi_cd oracle_fallback_split(ABI_GPR7, ABI_FPR7 abi_cd pair, double tail);
abi_cd oracle_fallback_stack(ABI_GPR7, unsigned long g7, ABI_FPR7 abi_cd pair, double tail);
abi_cd complex_indirect(abi_cd (*callee)(abi_cd), abi_cd pair);
