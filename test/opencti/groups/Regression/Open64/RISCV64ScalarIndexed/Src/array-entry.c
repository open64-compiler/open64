/* Both compilers build the complete upstream main. Keep the entry point
   and assertion sink independent of the object under test. */
extern int main(void);

#ifdef HALF_TO_DOUBLE
/* GCC calls this helper in the conversion fixtures. Widen exactly via
   compiler-rt's existing half-to-single helper and the D instruction. */
extern float __extendhfsf2(_Float16);
double __extendhfdf2(_Float16 value)
{
    return __extendhfsf2(value);
}
#endif

/* Return the assertion line or the program result without target libc. */
static void finish(int result)
{
    register long status __asm__("a0") = result;
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}

/* Ensure that an assertion failure always gives a nonzero exit code. */
void scalar_assert_fail(int line)
{
    finish(line % 255 + 1);
}

/* Route __builtin_abort failures from the original arithmetic loops to QEMU. */
void abort(void)
{
    finish(1);
}

/* Provide the byte fill emitted for automatic arrays in freestanding builds. */
void *memset(void *dst, int value, __SIZE_TYPE__ count)
{
    unsigned char *bytes = dst;
    for (__SIZE_TYPE__ i = 0; i < count; ++i)
        bytes[i] = (unsigned char)value;
    return dst;
}

/* Enter the original main with the kernel-supplied stack. */
void _start(void)
{
    finish(main());
}
