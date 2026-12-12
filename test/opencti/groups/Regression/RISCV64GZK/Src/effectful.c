extern volatile int sink;

int effectful(void)
{
    sink = 37;
}
