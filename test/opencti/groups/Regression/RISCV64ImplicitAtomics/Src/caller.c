int load_implicit(_Atomic int *);
void store_implicit(_Atomic int *, int);
int increment_implicit(_Atomic int *);
int decrement_implicit(_Atomic int *);
void add_implicit(_Atomic unsigned *, unsigned);
void xor_implicit(_Atomic unsigned long *, unsigned long);
unsigned char load_byte_implicit(_Atomic unsigned char *);

int check_implicit_atomics(void)
{
    _Atomic int word;
    _Atomic unsigned unsigned_word;
    _Atomic unsigned long xlen;
    _Atomic unsigned char byte;

    __c11_atomic_init(&word, -82);
    if (load_implicit(&word) != -82)
        return 1;
    store_implicit(&word, -5);
    if (increment_implicit(&word) != -4 ||
        __c11_atomic_load(&word, __ATOMIC_RELAXED) != -4)
        return 2;
    if (decrement_implicit(&word) != -4 ||
        __c11_atomic_load(&word, __ATOMIC_RELAXED) != -5)
        return 3;
    __c11_atomic_init(&unsigned_word, 0xfffffffcU);
    add_implicit(&unsigned_word, 6);
    if (__c11_atomic_load(&unsigned_word, __ATOMIC_RELAXED) != 2)
        return 4;
    __c11_atomic_init(&xlen, 0xdeadbeef12345678UL);
    xor_implicit(&xlen, 0xdeadbeef00000000UL);
    if (__c11_atomic_load(&xlen, __ATOMIC_RELAXED) != 0x12345678UL)
        return 5;
    __c11_atomic_init(&byte, 0xe8);
    return load_byte_implicit(&byte) == 0xe8 ? 0 : 6;
}
