/* A real conversion is required here. Do not erase it as a half spelling cast. */
void convert(_Float16 *dest)
{
    *dest = __builtin_ceilf16(2049);
}
