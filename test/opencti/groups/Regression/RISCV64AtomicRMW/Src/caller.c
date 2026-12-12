/* Use the same Clang caller against both implementations. */
unsigned c11_add_acq_rel(_Atomic unsigned *, unsigned);
unsigned add_fetch_release(unsigned *, unsigned);
unsigned long fetch_sub_acquire(unsigned long *, unsigned long);
void fetch_xor_discard(unsigned long *, unsigned long);
unsigned and_fetch_relaxed(unsigned *, unsigned);
unsigned long or_fetch_consume(unsigned long *, unsigned long);
unsigned long exchange_seq(unsigned long *, unsigned long);
unsigned home_update(unsigned, unsigned);

/* Use Linux shared memory and clone without a target runtime library. */
static long system_call(long call, long x0, long x1, long x2, long x3, long x4, long x5)
{
    register long nr __asm__("a7") = call;
    register long a0 __asm__("a0") = x0;
    register long a1 __asm__("a1") = x1;
    register long a2 __asm__("a2") = x2;
    register long a3 __asm__("a3") = x3;
    register long a4 __asm__("a4") = x4;
    register long a5 __asm__("a5") = x5;
    __asm__ volatile("ecall" : "+r"(a0) : "r"(nr), "r"(a1), "r"(a2),
                     "r"(a3), "r"(a4), "r"(a5) : "memory");
    return a0;
}

enum { UPDATES = 512 };
struct shared_counter {
    _Atomic unsigned count;
    _Atomic unsigned ready;
    unsigned observed[2][UPDATES];
};

#ifdef CHECK_NAND
unsigned fetch_nand32_relaxed(unsigned *, unsigned);
unsigned nand_fetch32_release(unsigned *, unsigned);
unsigned long fetch_nand64_acquire(unsigned long *, unsigned long);
unsigned long fetch_nand64_acqrel(unsigned long *, unsigned long);
unsigned long nand_fetch64_seq(unsigned long *, unsigned long);
void nand_discard(unsigned *, unsigned);
#endif

/* On the Open64 run, the parent uses candidate code and Clang owns the child update. */
static int check_shared_counter(void)
{
    enum { LINUX_MMAP = 222, LINUX_CLONE = 220, LINUX_WAIT4 = 260, LINUX_EXIT = 93 };
    enum { PROT_READ_WRITE = 3, MAP_SHARED_ANON = 0x21, SIGCHLD = 17 };
    long mapping = system_call(LINUX_MMAP, 0, sizeof(struct shared_counter),
                               PROT_READ_WRITE, MAP_SHARED_ANON, -1, 0);
    if (mapping < 0 && mapping >= -4095)
        return 11;

    struct shared_counter *shared = (struct shared_counter *)mapping;
    __c11_atomic_init(&shared->count, 0);
    __c11_atomic_init(&shared->ready, 0);
    const long pid = system_call(LINUX_CLONE, SIGCHLD, 0, 0, 0, 0, 0);
    if (pid < 0)
        return 12;
    if (pid == 0) {
        __c11_atomic_store(&shared->ready, 1, __ATOMIC_RELEASE);
        for (unsigned i = 0; i < UPDATES; ++i)
#ifdef CHECK_NAND
            shared->observed[1][i] = __atomic_fetch_nand((unsigned *)&shared->count, ~0U, __ATOMIC_RELAXED);
#else
            shared->observed[1][i] = __c11_atomic_fetch_add(&shared->count, 1, __ATOMIC_ACQ_REL);
#endif
        system_call(LINUX_EXIT, 0, 0, 0, 0, 0, 0);
        __builtin_unreachable();
    }

    while (!__c11_atomic_load(&shared->ready, __ATOMIC_ACQUIRE)) {}
    for (unsigned i = 0; i < UPDATES; ++i)
#ifdef CHECK_NAND
        shared->observed[0][i] = fetch_nand32_relaxed((unsigned *)&shared->count, ~0U);
#else
        shared->observed[0][i] = c11_add_acq_rel(&shared->count, 1);
#endif
    int status = -1;
    if (system_call(LINUX_WAIT4, pid, (long)&status, 0, 0, 0, 0) != pid || status != 0)
        return 13;
#ifdef CHECK_NAND
    if (__c11_atomic_load(&shared->count, __ATOMIC_RELAXED) != 0)
        return 14;
    unsigned inverted = 0;
    for (unsigned row = 0; row < 2; ++row) {
        for (unsigned i = 0; i < UPDATES; ++i) {
            unsigned value = shared->observed[row][i];
            if (value != 0 && value != ~0U)
                return 15;
            inverted += value == ~0U;
        }
    }
    if (inverted != UPDATES)
        return 16;
#else
    if (__c11_atomic_load(&shared->count, __ATOMIC_RELAXED) != 2 * UPDATES)
        return 13;
    unsigned char seen[2 * UPDATES];
    for (unsigned i = 0; i < 2 * UPDATES; ++i)
        seen[i] = 0;
    for (unsigned row = 0; row < 2; ++row) {
        for (unsigned i = 0; i < UPDATES; ++i) {
            unsigned value = shared->observed[row][i];
            if (value >= 2 * UPDATES || seen[value])
                return 14;
            seen[value] = 1;
        }
    }
#endif
    return 0;
}

int check_atomic_rmw(void)
{
#ifdef CHECK_NAND
    unsigned word[] = {0x76543210U, 0xf1f2e3c4U, 0xaaaabbbbU};
    unsigned long xlen[] = {0xa9876543210fedcbUL, 0xf0f0eeee11112222UL, 0xffee88773645abcdUL};
    unsigned initial_word = word[1];
    unsigned expected_word = ~(initial_word & 0x7654e3d2U);
    if (fetch_nand32_relaxed(&word[1], 0x7654e3d2U) != initial_word || word[1] != expected_word)
        return 1;
    expected_word = ~(expected_word & 0xabcdeabbU);
    if (nand_fetch32_release(&word[1], 0xabcdeabbU) != expected_word || word[1] != expected_word)
        return 2;
    nand_discard(&word[1], ~0U);
    if (word[1] != ~expected_word || word[0] != 0x76543210U || word[2] != 0xaaaabbbbU)
        return 3;

    unsigned long initial_xlen = xlen[1];
    unsigned long expected_xlen = ~(initial_xlen & 0x1122101011113333UL);
    if (fetch_nand64_acquire(&xlen[1], 0x1122101011113333UL) != initial_xlen ||
        xlen[1] != expected_xlen)
        return 4;
    if (fetch_nand64_acqrel(&xlen[1], ~0UL) != expected_xlen || xlen[1] != ~expected_xlen)
        return 5;
    expected_xlen = ~(~expected_xlen & 0xabcde90213209987UL);
    if (nand_fetch64_seq(&xlen[1], 0xabcde90213209987UL) != expected_xlen ||
        xlen[1] != expected_xlen || xlen[0] != 0xa9876543210fedcbUL ||
        xlen[2] != 0xffee88773645abcdUL)
        return 6;
#else
    _Atomic unsigned c11_word;
    unsigned word[] = {0x12345678U, 0xfffffffeU, 0x76543210U};
    unsigned long xlen[] = {0x0123456789abcdefUL, 1, 0x8877665544332211UL};

    __c11_atomic_init(&c11_word, 0xfffffffdU);
    if (c11_add_acq_rel(&c11_word, 4) != 0xfffffffdU ||
        __c11_atomic_load(&c11_word, __ATOMIC_RELAXED) != 1)
        return 1;
    if (add_fetch_release(&word[1], 1) != 0xffffffffU || word[1] != 0xffffffffU)
        return 2;
    if (fetch_sub_acquire(&xlen[1], 2) != 1 || xlen[1] != 0xffffffffffffffffUL)
        return 3;
    fetch_xor_discard(&xlen[1], 0x05500abc1234fedcUL);
    if (xlen[1] != 0xfaaff543edcb0123UL)
        return 4;
    if (and_fetch_relaxed(&word[1], 0x80123456U) != 0x80123456U ||
        word[1] != 0x80123456U)
        return 5;
    if (or_fetch_consume(&xlen[1], 0x00000a0000040000UL) != 0xfaafff43edcf0123UL ||
        xlen[1] != 0xfaafff43edcf0123UL)
        return 6;
    if (exchange_seq(&xlen[1], 0x9111931459222155UL) != 0xfaafff43edcf0123UL ||
        xlen[1] != 0x9111931459222155UL)
        return 7;
    if (home_update(0, 1) != 0xffffffffU)
        return 8;
    if (word[0] != 0x12345678U || word[2] != 0x76543210U ||
        xlen[0] != 0x0123456789abcdefUL || xlen[2] != 0x8877665544332211UL)
        return 9;
#endif
    return check_shared_counter();
}
