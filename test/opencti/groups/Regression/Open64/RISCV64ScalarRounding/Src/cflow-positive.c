/* A small independent CG-only positive phase control. */
long choose_branch(long value)
{
    if (value < 0)
        return 7;
    if (value > 3)
        return 11;
    return 19;
}
