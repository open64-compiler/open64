// Exercise three-byte element addresses in the shared RV32I CG pipeline.
// See doc/OPEN64-RISCV-CG-RETARGETING-PLAN-v0.2.md.

struct Triple { unsigned char value[3]; };

extern "C" {
Triple triples[4];

Triple *select_triple(unsigned index)
{
    return &triples[index];
}

Triple *advance_triple(Triple *base, int index)
{
    return base + index;
}

Triple *select_fixed_triple()
{
    return &triples[2];
}

unsigned char read_triple(const Triple *base, int index)
{
    return base[index].value[2];
}

void write_triple(unsigned index, unsigned char value)
{
    triples[index].value[1] = value;
}

Triple *advance_triple_once(Triple *base, volatile int *index)
{
    return base + (*index)++;
}
}
