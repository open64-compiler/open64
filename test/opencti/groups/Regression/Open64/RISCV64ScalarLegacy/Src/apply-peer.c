/* A GCC caller creates the original argument capsule and invokes the
   Open64 implementation. The integer and hard-float tests independently
   observe both return registers, every register argument and stack words. */
typedef unsigned long word;
typedef struct { word first, second; } integer_pair;
typedef struct { double first, second; } real_pair;
extern void apply_probe(void *, void *, unsigned long, unsigned long *);

void *memcpy(void *dest, const void *src, unsigned long size)
{
    unsigned char *d = dest;
    const unsigned char *s = src;
    while (size--)
        *d++ = *s++;
    return dest;
}

#define ARGS word a,word b,word c,word d,word e,word f,word g,word h,word i,word j
#ifdef HARD_FLOAT
#define FPARGS ,double x0,double x1,double x2,double x3,double x4,double x5,double x6,double x7
#define FPVALS ,1.0,2.0,3.0,4.0,5.0,6.0,7.0,8.0
#else
#define FPARGS
#define FPVALS
#endif

static integer_pair integers(ARGS FPARGS)
{
    integer_pair r = { a+2*b+3*c+4*d+5*e+6*f+7*g+8*h+9*i+10*j, i*100+j };
#ifdef HARD_FLOAT
    r.second += (word)(x0+2*x1+3*x2+4*x3+5*x4+6*x5+7*x6+8*x7);
#endif
    return r;
}

#ifdef HARD_FLOAT
static real_pair reals(ARGS FPARGS)
{
    real_pair r = { x0+2*x1+3*x2+4*x3+5*x4+6*x5+7*x6+8*x7,
                    (double)(a+b+c+d+e+f+g+h+i+j) };
    return r;
}
#endif

static integer_pair register_only(word a, word b, word c, word d,
                                  word e, word f, word g, word h)
{
    integer_pair r = { a+b+c+d+e+f+g+h, a*100+h };
    return r;
}

static int forward(ARGS FPARGS)
{
    void *args = __builtin_apply_args();
    word output[4] = { 0, 0, 0, 0 };
    apply_probe((void *)integers, args, 16, output);
    if (output[0] != 385 || output[1] !=
#ifdef HARD_FLOAT
        1114
#else
        910
#endif
       )
        return 1;
#ifdef HARD_FLOAT
    union { word u; double d; } first, second;
    apply_probe((void *)reals, args, 16, output);
    first.u = output[2];
    second.u = output[3];
    if (first.d != 204.0 || second.d != 55.0)
        return 2;
#endif
    apply_probe((void *)register_only, args, 0, output);
    if (output[0] != 36 || output[1] != 108)
        return 3;
    return 0;
}

void _start(void)
{
    register long status __asm__("a0") =
        forward(1,2,3,4,5,6,7,8,9,10 FPVALS);
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
