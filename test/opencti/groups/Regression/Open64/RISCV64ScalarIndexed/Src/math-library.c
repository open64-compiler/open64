/* Clang-built, freestanding ABI callees for the two scalar test objects.
   The caller checks exact square roots and signs independently. This is
   test support only and does not implement a production math library. */

/* The integer siblings in the generic fabs fixture also reference abs. */
int abs(int x)
{
    return x < 0 ? -x : x;
}

/* Keep the declared widths for the sign operations, including signed zero. */
#define SIGN_FUNCTIONS(T, U, bit, absolute, copy) \
    T absolute(T x) \
    { \
        union { T value; U bits; } a = { x }; \
        a.bits &= ~((U)1 << bit); \
        return a.value; \
    } \
    T copy(T x, T y) \
    { \
        union { T value; U bits; } a = { x }, b = { y }; \
        U mask = (U)1 << bit; \
        a.bits = (a.bits & ~mask) | (b.bits & mask); \
        return a.value; \
    }
SIGN_FUNCTIONS(_Float16, unsigned short, 15, fabsf16, copysignf16)
SIGN_FUNCTIONS(float, unsigned int, 31, fabsf, copysignf)
SIGN_FUNCTIONS(double, unsigned long, 63, fabs, copysign)

/* Test inputs have exact single-precision roots, including both zeros. */
_Float16 sqrtf16(_Float16 x)
{
    return (_Float16)__builtin_sqrtf((float)x);
}

/* Provide the ordinary float sibling using the target's F instruction. */
float sqrtf(float x)
{
    return __builtin_sqrtf(x);
}

/* Provide the ordinary double sibling using the target's D instruction. */
double sqrt(double x)
{
    return __builtin_sqrt(x);
}
