unsigned char load_byte(const unsigned char *p) {
    return __atomic_load_n(p, __ATOMIC_ACQUIRE);
}
short load_half(_Atomic short *p) {
    return __c11_atomic_load(p, __ATOMIC_SEQ_CST);
}
int load_half_to_int(const unsigned short *p) {
    return __atomic_load_n(p, __ATOMIC_RELAXED);
}
void store_byte(unsigned char *p, unsigned char x) {
    __atomic_store_n(p, x, __ATOMIC_RELEASE);
}
void store_half(_Atomic short *p, short x) {
    __c11_atomic_store(p, x, __ATOMIC_SEQ_CST);
}
void load_into_byte(unsigned char *p, unsigned char *out) {
    __atomic_load(p, out, __ATOMIC_ACQUIRE);
}
void store_from_half(short *p, short *in) {
    __atomic_store(p, in, __ATOMIC_RELEASE);
}
