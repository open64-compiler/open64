/* A freestanding reference caller checks exact-width access and return values. */
unsigned load_relaxed(const unsigned *);
unsigned load_consume(const unsigned *);
unsigned load_acquire(const unsigned *);
unsigned long load_seq(_Atomic unsigned long *);
void load_discard(const volatile unsigned *);
void store_release(_Atomic unsigned *, unsigned);
void store_seq(unsigned long *, unsigned long);
unsigned store_then_load(unsigned *, unsigned);
void load_to_word(unsigned *, unsigned *);
void store_from_xlen(unsigned long *, unsigned long *);
void thread_fence_acq(void);
void thread_fence_rel(void);
void thread_fence_both(void);
void thread_fence_seq(void);
void thread_fence_relaxed(void);
void signal_fence_seq(void);
int check_word_extension(const unsigned *);

int check_ordered_atomics(void)
{
    unsigned words[] = {0x11223344U, 0xeeddccbbU, 0x76543210U};
    unsigned long dwords[] = {0x0123456789abcdefUL, 0, 0xaa55aa55aa55aa55UL};
    _Atomic unsigned c11_word;
    _Atomic unsigned long c11_dword;

    if (load_relaxed(&words[1]) != 0xeeddccbbU ||
        load_consume(&words[1]) != 0xeeddccbbU ||
        load_acquire(&words[1]) != 0xeeddccbbU ||
        check_word_extension(&words[1]) != 0)
        return 1;
    load_discard(&words[1]);
    store_release(&c11_word, 0xcafed00dU);
    if (__c11_atomic_load(&c11_word, __ATOMIC_RELAXED) != 0xcafed00dU)
        return 2;
    __c11_atomic_init(&c11_dword, 0x9ace1357ace09876UL);
    if (load_seq(&c11_dword) != 0x9ace1357ace09876UL)
        return 3;
    store_seq(&dwords[1], 0xff126543789abcdeUL);
    if (dwords[0] != 0x0123456789abcdefUL || dwords[1] != 0xff126543789abcdeUL ||
        dwords[2] != 0xaa55aa55aa55aa55UL)
        return 4;
    if (store_then_load(&words[1], 0x89238123U) != 0x89238123U ||
        words[0] != 0x11223344U || words[2] != 0x76543210U)
        return 5;
    unsigned out = 0;
    load_to_word(&words[1], &out);
    if (out != 0x89238123U)
        return 7;
    store_from_xlen(&dwords[1], &dwords[0]);
    if (dwords[1] != 0x0123456789abcdefUL || dwords[2] != 0xaa55aa55aa55aa55UL)
        return 8;
    thread_fence_acq();
    thread_fence_rel();
    thread_fence_both();
    thread_fence_seq();
    thread_fence_relaxed();
    signal_fence_seq();
    return 0;
}
