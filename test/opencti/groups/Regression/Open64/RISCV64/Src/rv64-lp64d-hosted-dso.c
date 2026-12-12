#define _GNU_SOURCE
#include <dlfcn.h>
#include <execinfo.h>
#include <stdio.h>
#include <string.h>

unsigned long lp64d_got_word = 1;
__thread unsigned long lp64d_tls_word = 31;

/* Verify the mixed register order and walk past the Open64 frame. */
double lp64d_external(unsigned long tag, double value, unsigned long scale)
{
    void *stack[8];
    Dl_info caller = { 0 };
    const int frames = backtrace(stack, 8);
    if (frames > 1) {
        dladdr(stack[1], &caller);
    }
    if (tag != 0x1122334455667788UL || scale != 17 ||
        frames < 3 ||
        !caller.dli_sname || strcmp(caller.dli_sname, "lp64d_forward") != 0) {
        fprintf(stderr, "mixed call or unwind failed (tag=%lx scale=%lu frames=%d caller=%s)\n",
                tag, scale, frames, caller.dli_sname ? caller.dli_sname : "<unknown>");
        return -1.0;
    }
    return value + scale;
}

/* Set the library's TLS slot for the calling thread. */
void lp64d_set_tls(unsigned long value)
{
    lp64d_tls_word = value;
}
