struct Payload { unsigned long x, y, z; };
extern struct Payload lp64_hidden_callee(const struct Payload *);

struct Payload lp64_hidden_caller(const struct Payload *p)
{
    return lp64_hidden_callee(p);
}
