unsigned long counted_loop(unsigned long n)
{
    unsigned long sum = 0;
    while (n != 0) {
        sum += n;
        n -= 1;
    }
    return sum;
}
