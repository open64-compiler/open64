/* Both compilers build the complete upstream main. Keep the entry point
   and assertion sink independent of the object under test. */
extern int main(void);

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

/* Enter the original main with the kernel-supplied stack. */
void _start(void)
{
    finish(main());
}
