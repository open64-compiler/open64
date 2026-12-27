/* An independent LP64D callee returns a negative integer and an exact double.
   The freestanding entry checks the real destination after the call or ctor. */
struct S { int a; double b; };
extern struct S result __asm__(RESULT_NAME);

#ifdef __cplusplus
extern "C" void (*const init[])(void);
#else
extern void foo(void);
#endif

/* A second invocation must be distinguishable from a correct single call. */
static volatile int calls;
struct S GetNumbers(void)
{
    ++calls;
    struct S value = {-1234567, 5.25};
    return value;
}

/* The static executable has no CRT, so explicitly invoke the enrolled entry. */
#ifdef __cplusplus
extern "C"
#endif
void _start(void)
{
#ifdef __cplusplus
    init[0]();
#else
    foo();
#endif
    register long status __asm__("a0") = calls != 1 ? 1 :
        result.a != -1234567 ? 2 : result.b != 5.25 ? 3 : 0;
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
