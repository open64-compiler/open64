/* Use GCC's argument capsule and compare all eight GPRs, stack words and
   the hard-float bank through a caller compiled independently of Open64. */
typedef unsigned long word;
extern void apply_probe(void *, void *, word, word *, double *);

void *memcpy(void *dest, const void *src, word size)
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
static word integers(ARGS FPARGS)
{
    return a+2*b+3*c+4*d+5*e+6*f+7*g+8*h+9*i+10*j;
}
#ifdef HARD_FLOAT
static double reals(ARGS FPARGS)
{
    return a+b+c+d+e+f+g+h+i+j+x0+2*x1+3*x2+4*x3+5*x4+6*x5+7*x6+8*x7;
}
#endif
static int forward(ARGS FPARGS)
{
    void *args = __builtin_apply_args();
    word integer = 0;
    double real = 0;
    apply_probe((void *)integers, args, 8, &integer, &real);
    if (integer != 385)
        return 1;
#ifdef HARD_FLOAT
    apply_probe((void *)reals, args, 8, &integer, &real);
    if (real != 259.0)
        return 2;
#endif
    return 0;
}
void _start(void)
{
    register long status __asm__("a0") = forward(1,2,3,4,5,6,7,8,9,10 FPVALS);
    register long syscall __asm__("a7") = 93;
    __asm__ volatile("ecall" : : "r"(status), "r"(syscall) : "memory");
    __builtin_unreachable();
}
