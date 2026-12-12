extern void foo(int left, int right, int *quotient, int *remainder);

struct slot {
    int lower_guard;
    int value;
    int upper_guard;
};

static void reset_slot(struct slot *slot)
{
    slot->lower_guard = 0x13572468;
    slot->value = 0x12345678;
    slot->upper_guard = 0x24681357;
}

static int slot_matches(const struct slot *slot, int value)
{
    return slot->lower_guard == 0x13572468 && slot->value == value &&
           slot->upper_guard == 0x24681357;
}

static int check_case(int left, int right, int quotient, int remainder)
{
    struct slot q;
    struct slot r;
    reset_slot(&q);
    reset_slot(&r);
    foo(left, right, &q.value, &r.value);
    return slot_matches(&q, quotient) && slot_matches(&r, remainder);
}

int check_divmod(void)
{
    if (!check_case(19, 4, 4, 3))
        return 1;
    if (!check_case(-19, 4, -4, -3))
        return 2;
    if (!check_case(19, -4, -4, 3))
        return 3;
    if (!check_case(-19, -4, 4, -3))
        return 4;
    if (!check_case(-2147483647 - 1, 3, -715827882, -2))
        return 5;
    if (!check_case(2147483647, -2, -1073741823, 1))
        return 6;
    if (!check_case(0, -7, 0, 0))
        return 7;

    /* Both stores target the same word. The later remainder must win. */
    struct slot alias;
    reset_slot(&alias);
    foo(-19, 4, &alias.value, &alias.value);
    return slot_matches(&alias, -3) ? 0 : 8;
}
