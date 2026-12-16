/* One event load for the missing-extension and wrong-ABI diagnostics. */
unsigned int read_event(void *loc)
{
    return __builtin_riscv_cv_elw_elw(loc);
}
