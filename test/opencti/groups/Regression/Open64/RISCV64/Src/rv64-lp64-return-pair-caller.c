struct Payload { unsigned long x, y; };
extern struct Payload lp64_return_pair_callee(const struct Payload *);

struct Payload lp64_return_pair_caller(const struct Payload *p)
{
    struct Payload result = lp64_return_pair_callee(p);
    return result;
}
