_Bool query_dynamic(unsigned long width)
{
    return __c11_atomic_is_lock_free(width);
}
