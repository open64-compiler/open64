/* GCC's RV64GC objects call these functions. Build only this test helper
   with Clang, leaving the Open64 executable independent of either symbol. */

/* Return the smaller number under Clang's binary16 builtin semantics. */
_Float16 fminf16(_Float16 x, _Float16 y)
{
    return __builtin_fminf16(x, y);
}

/* Return the larger number under the same ABI as the GCC test object. */
_Float16 fmaxf16(_Float16 x, _Float16 y)
{
    return __builtin_fmaxf16(x, y);
}
