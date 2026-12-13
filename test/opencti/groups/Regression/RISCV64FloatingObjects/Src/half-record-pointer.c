struct half_record {
    unsigned short head;
    _Float16 value;
    unsigned short tail;
};
typedef _Complex _Float16 half_pair;

_Float16 half_record_local(_Float16 value)
{
    struct half_record local;
    local.value = value;
    return local.value;
}

void half_record_copy(struct half_record *out, const struct half_record *in)
{
    out->value = in->value;
}

half_pair half_pair_load(const half_pair *in)
{
    return *in;
}

void half_pair_store(half_pair *out, half_pair value)
{
    *out = value;
}

void half_pair_copy(half_pair *out, const half_pair *in)
{
    *out = *in;
}
