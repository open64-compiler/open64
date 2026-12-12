struct Payload { unsigned long x, y, z; };

struct Payload lp64_hidden_callee(const struct Payload *p)
{

    return *p;
}
