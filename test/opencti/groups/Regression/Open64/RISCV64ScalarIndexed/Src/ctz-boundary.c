/* Count the word and XLEN values once each, including their updates. */
int count_pair(unsigned *word, unsigned long *wide)
{
    return __builtin_ctz((*word)++) + __builtin_ctzl((*wide)++);
}
