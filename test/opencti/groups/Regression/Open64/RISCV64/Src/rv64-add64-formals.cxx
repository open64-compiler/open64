// Isolate formal operands and the return value from memory accesses.
extern "C" unsigned long add64(unsigned long left, unsigned long right)
{
    return left + right;
}
