struct Payload { unsigned long x, y; };

struct Payload lp64_return_pair_callee(const struct Payload *p)
{

    return *p;
}
