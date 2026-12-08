/* Force RV64 WHIRL type conversion after a scalar declaration was emitted. */
int scalar(void)
{
    return 1;
}

typedef unsigned char vector16 __attribute__((vector_size(16)));
vector16 value;
