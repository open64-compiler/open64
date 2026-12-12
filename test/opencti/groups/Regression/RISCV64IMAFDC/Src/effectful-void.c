extern volatile int sink;

void effectful_void(int value)
{
    sink = value;
}
