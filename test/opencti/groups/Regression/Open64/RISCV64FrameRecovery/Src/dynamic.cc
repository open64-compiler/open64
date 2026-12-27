// Shared frame allocation and EH ranges in doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// The peer samples both endpoints while the SP differs from the incoming CFA.
extern void through(volatile char *, long, int);
extern void record(int);
struct Guard {
  int value;
  ~Guard() noexcept;
};
Guard::~Guard() noexcept { record(value); }

void dynamic(long size, int mode) {
  volatile char *storage = (volatile char *)__builtin_alloca_with_align(size, 512);
  storage[0] = 17;
  storage[size - 1] = 39;
  Guard guard{9};
  through(storage, size, mode);
  record(storage[0] + storage[size - 1]);
}
