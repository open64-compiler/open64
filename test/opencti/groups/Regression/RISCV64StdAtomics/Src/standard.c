#include <stdatomic.h>

struct positioned_flag {
    unsigned long prefix;
    atomic_flag flag;
    unsigned char suffix[7];
};

_Bool set_flag(atomic_flag *p)
{
    return atomic_flag_test_and_set_explicit(p, memory_order_acquire);
}

void clear_flag(atomic_flag *p)
{
    atomic_flag_clear_explicit(p, memory_order_release);
}

_Bool set_positioned_flag(struct positioned_flag *p)
{
    return atomic_flag_test_and_set(&p->flag);
}

void clear_positioned_flag(struct positioned_flag *p)
{
    atomic_flag_clear(&p->flag);
}

_Bool lock_free_byte(_Atomic unsigned char *p)
{
    return atomic_is_lock_free(p);
}

_Bool lock_free_half(_Atomic unsigned short *p)
{
    return atomic_is_lock_free(p);
}

_Bool lock_free_word(_Atomic unsigned *p)
{
    return atomic_is_lock_free(p);
}

_Bool lock_free_xlen(_Atomic unsigned long *p)
{
    return atomic_is_lock_free(p);
}
