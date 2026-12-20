// C++ requires an explicit cast to discard the pointee's const qualifier.
unsigned int read_event(const unsigned int *loc)
{
    return __builtin_riscv_cv_elw_elw(loc);
}
