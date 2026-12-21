/* GCC supplies the process entry point. The tested compiler owns both
   sides of the record call and the static aggregate within its program. */
extern "C" int verify_record();

extern "C" void _start()
{
    register long status __asm__("a0") = verify_record();
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
