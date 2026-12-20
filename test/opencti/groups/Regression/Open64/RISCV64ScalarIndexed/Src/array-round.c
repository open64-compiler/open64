/* A signed or unsigned integer must round to half before the index cast.
   Compare both direct casts and reads of stored elements with known ties. */
static int check(int x, unsigned y, int expected_x, unsigned expected_y)
{
    _Float16 a[2];
    a[0] = (_Float16)x;
    a[1] = (_Float16)y;
    int signed_index = (_Float16)x;
    unsigned unsigned_index = (_Float16)y;
    return signed_index != expected_x || unsigned_index != expected_y ||
           (int)a[0] != expected_x || (unsigned)a[1] != expected_y;
}

/* Exercise both tie directions, exact values and the largest finite half. */
int main(void)
{
    return check(-2049, 2051, -2048, 2052) ||
           check(-2051, 2049, -2052, 2048) ||
           check(-65504, 65504, -65504, 65504) ||
           check(0, 127, 0, 127);
}
