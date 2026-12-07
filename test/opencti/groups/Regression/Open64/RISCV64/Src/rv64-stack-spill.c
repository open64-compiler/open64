unsigned long stack_spill(unsigned long a, unsigned long b)
{
    unsigned long slots[512];
    slots[511] = a;
    return (a + b) * (slots[511] ^ b);
}
