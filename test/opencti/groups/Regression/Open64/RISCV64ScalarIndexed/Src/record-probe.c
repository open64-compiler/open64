/* C ABI boundaries for the scalar -O0 checks. The GCC half supplies the
   caller and independent sinks. Build the other half with each compiler. */
struct mixed { float x; int y; };
struct reverse { int y; float x; };
struct pair { float x, y; };
struct triple { unsigned char a, b, c; };
struct buffer { int words[11]; };

#ifdef CALLER
#include "array-entry.c"

/* Supply the freestanding block copy used by GCC for large records. */
void *memcpy(void *out, const void *in, __SIZE_TYPE__ size)
{
    unsigned char *to = out;
    const unsigned char *from = in;
    for (__SIZE_TYPE__ i = 0; i < size; ++i)
        to[i] = from[i];
    return out;
}

#if defined(MIXED) || defined(PAIR)
static int observed;
#ifdef MIXED
struct s1 { int : 0; float f; int i; int : 0; };
extern void f(struct s1);

/* Check both banks through the scalar callback. */
void dummy(float f, int i) { observed = f == 3.5f && i == -8; }
#else
struct s1 { int : 0; float f; float g; int : 0; };
extern void f(struct s1);

/* Require two distinct FP results in field order. */
void dummy(float f, float g) { observed = f == 3.5f && g == -7; }
#endif

/* Call the upstream definition with an exactly representable pair. */
int main(void)
{
    struct s1 s = { 2.5f, -9 };
    f(s);
    return !observed;
}
#elif defined(UNION)
union U { double d; __complex__ int c; };
extern double foo(int, double, int, int);

/* Check both halves of the union's integer carrier. */
double bar(union U u)
{
    return __real__ u.c == -37 && __imag__ u.c == 51 ? 8.25 : -1;
}

/* Exercise both the direct double path and the union call. */
int main(void)
{
    return foo(1, 1.25, 0, 0) != 1.25 || foo(0, 0, -37, 51) != 8.25;
}
#elif defined(BITFIELD)
struct a { signed : 22; };
extern void d(int, struct a);
extern volatile short b;

/* The unnamed bits have no C value. Never dereference the escaped local. */
int main(void)
{
    struct a value;
    memset(&value, 0, sizeof value);
    b = 17;
    d(-7, value);
    return b != 17;
}
#elif defined(COPIES)
typedef struct {
    __complex__ double e, f, g, h, i, j, k, l, m, n, o, p;
} Scl16;
#define GLOBAL(n) extern Scl16 g##n##sScl16
GLOBAL(1); GLOBAL(2); GLOBAL(3); GLOBAL(4); GLOBAL(5); GLOBAL(6);
GLOBAL(7); GLOBAL(8); GLOBAL(9); GLOBAL(10); GLOBAL(11); GLOBAL(12);
GLOBAL(13); GLOBAL(14); GLOBAL(15); GLOBAL(16);
static Scl16 *const originals[] = {
    &g1sScl16, &g2sScl16, &g3sScl16, &g4sScl16, &g5sScl16, &g6sScl16,
    &g7sScl16, &g8sScl16, &g9sScl16, &g10sScl16, &g11sScl16, &g12sScl16,
    &g13sScl16, &g14sScl16, &g15sScl16, &g16sScl16
};
static int observed;
extern void testitScl16(void);

/* Each copy has distinct storage even when the source global repeats.
   Read both ends before overwriting a byte in each private copy. */
void testvaScl16(Scl16 a, Scl16 b, Scl16 c, Scl16 d, Scl16 e, Scl16 f,
                 Scl16 g, Scl16 h, Scl16 i, Scl16 j, Scl16 k, Scl16 l,
                 Scl16 m, Scl16 n, Scl16 o, Scl16 p, Scl16 q, Scl16 r,
                 Scl16 s, Scl16 t, Scl16 u)
{
    Scl16 *args[] = { &a, &b, &c, &d, &e, &f, &g, &h, &i, &j, &k, &l, &m,
                       &n, &o, &p, &q, &r, &s, &t, &u };
    for (int index = 0; index < 21; ++index) {
        int tag = index < 5 ? index + 10 : index - 4;
        if (__real__ args[index]->e != tag || __imag__ args[index]->p != -tag)
            return;
        __real__ args[index]->e = 0;
    }
    observed = 1;
}

/* Verify the indirect argument boundary across eight GPRs and 13 stack slots. */
int main(void)
{
    for (int i = 0; i < 16; ++i) {
        __real__ originals[i]->e = i + 1;
        __imag__ originals[i]->p = -i - 1;
    }
    testitScl16();
    for (int i = 0; i < 16; ++i)
        if (__real__ originals[i]->e != i + 1)
            return 2;
    return !observed;
}
#elif defined(RETURN)
extern struct buffer produce(int);

/* The upstream zero-extend loop never returns. Use a returning function
   with the same size and check that the hidden pointer precedes the tag. */
int main(void)
{
    struct buffer result = produce(37);
    return result.words[0] != 37 || result.words[10] != -37;
}
#elif defined(UNWIND)
extern long unwind_probe(long);

/* The original zcmp input reads uninitialized storage. Run a defined leaf. */
int main(void) { return unwind_probe(42) != 43; }
#elif defined(BOUNDARY)
extern int forward(struct mixed, struct reverse, struct pair, struct triple);
extern int fallback(double, double, double, double, double, double, double,
                    struct pair, float);
extern int full_int(long, long, long, long, long, long, long, long, struct mixed);

/* Observe the same fields after an Open64 entry and outbound call. */
int sink(struct triple a, struct pair b, struct reverse c, struct mixed d)
{
    return a.a == 3 && a.b == 66 && a.c == 251 && b.x == 1.5f && b.y == -3 &&
           c.y == -4 && c.x == 6.25f && d.x == 7.75f && d.y == -24;
}

/* The fallback must leave the last FP register available to the next float. */
int main(void)
{
    struct mixed m = { 7.75f, -24 };
    struct reverse r = { -4, 6.25f };
    struct pair p = { 1.5f, -3 };
    struct triple t = { 3, 66, 251 };
    return !forward(m, r, p, t) || !fallback(1,2,3,4,5,6,7,p,3.5f) ||
           !full_int(1,2,3,4,5,6,7,8,m);
}
#endif
#elif defined(RETURN)
/* Return a fully initialized 44-byte record in caller-owned storage. */
struct buffer produce(int tag)
{
    struct buffer out;
    for (int i = 0; i < 11; ++i)
        out.words[i] = tag;
    out.words[10] = -tag;
    return out;
}
#elif defined(UNWIND)
/* Repeated requests in one procedure must reuse its save set. */
long unwind_probe(long value)
{
    __builtin_unwind_init();
    __builtin_unwind_init();
    return value + 1;
}
#elif defined(BOUNDARY)
extern int sink(struct triple, struct pair, struct reverse, struct mixed);

/* Reorder the field groups without reading neighboring storage. */
int forward(struct mixed m, struct reverse r, struct pair p, struct triple t)
{
    return sink(t, p, r, m);
}

/* Only one FP register remains for the pair. */
int fallback(double a, double b, double c, double d, double e, double f, double g,
             struct pair p, float tail)
{
    return p.x == 1.5f && p.y == -3 && tail == 3.5f;
}

/* Exhaust all integer registers before the mixed record. */
int full_int(long a, long b, long c, long d, long e, long f, long g, long h,
             struct mixed m)
{
    return m.x == 7.75f && m.y == -24;
}
#else
#error Select a record probe
#endif
