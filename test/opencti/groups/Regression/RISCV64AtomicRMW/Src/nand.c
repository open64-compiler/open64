unsigned fetch_nand32_relaxed(unsigned *p, unsigned v) { return __atomic_fetch_nand(p, v, __ATOMIC_RELAXED); }
unsigned nand_fetch32_release(unsigned *p, unsigned v) { return __atomic_nand_fetch(p, v, __ATOMIC_RELEASE); }
unsigned long fetch_nand64_acquire(unsigned long *p, unsigned long v) { return __atomic_fetch_nand(p, v, __ATOMIC_ACQUIRE); }
unsigned long fetch_nand64_acqrel(unsigned long *p, unsigned long v) { return __atomic_fetch_nand(p, v, __ATOMIC_ACQ_REL); }
unsigned long nand_fetch64_seq(unsigned long *p, unsigned long v) { return __atomic_nand_fetch(p, v, __ATOMIC_SEQ_CST); }
void nand_discard(unsigned *p, unsigned v) { (void)__atomic_fetch_nand(p, v, __ATOMIC_SEQ_CST); }
