extern int foo(int parameter, int *values);

static int check_case(int parameter, int first, int second)
{
    int words[4];
    words[0] = 0x13572468;
    words[1] = 17;
    words[2] = 23;
    words[3] = 0x24681357;
    /* Both destinations are elements of the same array, with an outer guard on each side. */
    int result = foo(parameter, &words[1]);
    return result == 3 && words[0] == 0x13572468 && words[1] == first &&
           words[2] == second && words[3] == 0x24681357;
}

int check_offsets(void)
{
    if (!check_case(9, 17, 6))
        return 1;
    if (!check_case(8, 6, 23))
        return 2;
    if (!check_case(10, 6, 23))
        return 3;
    if (!check_case(-2147483647 - 1, 6, 23))
        return 4;
    return 0;
}
