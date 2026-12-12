#ifdef TEST_SYMBOL
void bad_symbol(void)
{
    __asm__ volatile ("# %0" : : "s"(19));
}
#else
void bad_goto(void)
{
    __asm__ goto ("j %l[exit_label]" : : : : exit_label);
exit_label:
    return;
}
#endif
