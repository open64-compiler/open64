// Exercise GCC-compatible pointer conversions through Clang Sema and shared CG.
// See doc/OPEN64-RISCV-XCVELW-DESIGN.md.
using uint32 = __UINT32_TYPE__;

extern "C" uint32 from_void(void *loc)
{
    return __builtin_riscv_cv_elw_elw(loc);
}

extern "C" uint32 from_signed(int *loc)
{
    return __builtin_riscv_cv_elw_elw(loc);
}

extern "C" uint32 from_wider(unsigned long long *loc)
{
    return __builtin_riscv_cv_elw_elw(loc);
}
