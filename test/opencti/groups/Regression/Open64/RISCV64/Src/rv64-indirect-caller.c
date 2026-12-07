typedef unsigned long (*scalar_fn)(unsigned long);

unsigned long indirect_caller(scalar_fn target, unsigned long value)
{
    unsigned long result = target(value);
    return result + value;
}
