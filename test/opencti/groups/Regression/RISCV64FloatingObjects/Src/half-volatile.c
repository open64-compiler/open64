extern void observe_half(_Float16 value);

_Float16 half_volatile_local(_Float16 first, _Float16 second)
{
    volatile _Float16 slot = first;
    (void)slot;
    observe_half(slot);
    slot = second;
    observe_half(slot);
    return slot;
}
