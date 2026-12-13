/* Plain C11 expressions with no explicit atomic builtin. */
int load_implicit(_Atomic int *p) { return *p; }
void store_implicit(_Atomic int *p, int x) { *p = x; }
int increment_implicit(_Atomic int *p) { return ++*p; }
int decrement_implicit(_Atomic int *p) { return (*p)--; }
void add_implicit(_Atomic unsigned *p, unsigned x) { *p += x; }
void xor_implicit(_Atomic unsigned long *p, unsigned long x) { *p ^= x; }
unsigned char load_byte_implicit(_Atomic unsigned char *p) { return *p; }
