/* Word and doubleword access mappings at -O0. */

unsigned load_relaxed(const unsigned *p)
{
    return __atomic_load_n(p, __ATOMIC_RELAXED);
}

unsigned load_consume(const unsigned *p)
{
    return __atomic_load_n(p, __ATOMIC_CONSUME);
}

unsigned load_acquire(const unsigned *p)
{
    return __atomic_load_n(p, __ATOMIC_ACQUIRE);
}

unsigned long load_seq(_Atomic unsigned long *p)
{
    return __c11_atomic_load(p, __ATOMIC_SEQ_CST);
}

void load_discard(const volatile unsigned *p)
{
    (void)__atomic_load_n(p, __ATOMIC_ACQUIRE);
}

void store_release(_Atomic unsigned *p, unsigned value)
{
    __c11_atomic_store(p, value, __ATOMIC_RELEASE);
}

void store_seq(unsigned long *p, unsigned long value)
{
    __atomic_store_n(p, value, __ATOMIC_SEQ_CST);
}

unsigned store_then_load(unsigned *p, unsigned value)
{
    __atomic_store_n(p, value, __ATOMIC_RELEASE);
    return __atomic_load_n(p, __ATOMIC_ACQUIRE);
}

void load_to_word(unsigned *p, unsigned *out)
{
    __atomic_load(p, out, __ATOMIC_SEQ_CST);
}

void store_from_xlen(unsigned long *p, unsigned long *value)
{
    __atomic_store(p, value, __ATOMIC_RELEASE);
}

void thread_fence_acq(void) { __c11_atomic_thread_fence(__ATOMIC_ACQUIRE); }
void thread_fence_rel(void) { __atomic_thread_fence(__ATOMIC_RELEASE); }
void thread_fence_both(void) { __atomic_thread_fence(__ATOMIC_ACQ_REL); }
void thread_fence_seq(void) { __atomic_thread_fence(__ATOMIC_SEQ_CST); }
void thread_fence_relaxed(void) { __atomic_thread_fence(__ATOMIC_RELAXED); }
void signal_fence_seq(void) { __c11_atomic_signal_fence(__ATOMIC_SEQ_CST); }
