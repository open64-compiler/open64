#include <stdatomic.h>

struct positioned_flag {
    unsigned long prefix;
    atomic_flag flag;
    unsigned char suffix[7];
};

_Bool set_flag(atomic_flag *);
void clear_flag(atomic_flag *);
_Bool set_positioned_flag(struct positioned_flag *);
void clear_positioned_flag(struct positioned_flag *);
_Bool lock_free_byte(_Atomic unsigned char *);
_Bool lock_free_half(_Atomic unsigned short *);
_Bool lock_free_word(_Atomic unsigned *);
_Bool lock_free_xlen(_Atomic unsigned long *);

int check_standard(void)
{
    _Alignas(4) atomic_flag flags[4] = {
        ATOMIC_FLAG_INIT, ATOMIC_FLAG_INIT, ATOMIC_FLAG_INIT, ATOMIC_FLAG_INIT
    };
    if (set_flag(&flags[3]) || !set_flag(&flags[3]) || set_flag(&flags[2]))
        return 1;
    clear_flag(&flags[3]);
    if (set_flag(&flags[3]) || !set_flag(&flags[2]))
        return 2;

    struct positioned_flag member = {0xfedcba9876543210UL, ATOMIC_FLAG_INIT, {99, 98, 97, 96}};
    if (set_positioned_flag(&member) || !set_positioned_flag(&member))
        return 3;
    clear_positioned_flag(&member);
    if (set_positioned_flag(&member) || member.prefix != 0xfedcba9876543210UL ||
        member.suffix[0] != 99 || member.suffix[1] != 98 || member.suffix[2] != 97 ||
        member.suffix[3] != 96)
        return 4;

    _Atomic unsigned char byte = 0;
    _Atomic unsigned short half = 0;
    _Atomic unsigned word = 0;
    _Atomic unsigned long xlen = 0;
    if (!lock_free_byte(&byte) || !lock_free_half(&half) ||
        !lock_free_word(&word) || !lock_free_xlen(&xlen))
        return 5;
    return 0;
}
