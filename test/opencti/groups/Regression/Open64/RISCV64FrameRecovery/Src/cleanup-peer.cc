// The independent thrower and typed catcher own the exception lifetime.
// See doc/OPEN64-RISCV-SHARED-CG-DESIGN.md for the split between compilers.
extern void cleanup();
extern void two();
extern void transit();
static int throwing, sequence, calls, destroyed;

// Record the actual object constructed in exception storage. A catch by
// reference must observe that same address after every cleanup and resume.
struct Token;
static const Token *origin;
struct Token {
  int payload;
  Token() : payload(731) { origin = this; }
  Token(const Token &) = delete;
  ~Token() { ++destroyed; }
};

// Deliberately clobber both incoming EH arguments while the destructor
// is active. The Open64 pad must preserve the original resume argument.
void observed(int tag) noexcept
{
  sequence = sequence * 10 + tag;
  asm volatile("li a0, 77; li a1, 99" ::: "a0", "a1", "memory");
}

// Exercise both edges of the same protected call from a separate object.
void foreign()
{
  ++calls;
  if (throwing) throw Token{};
}

// The external handler checks identity and destruction order before
// releasing the exception. Each normal and exceptional path runs once.
int main()
{
  void (*paths[])() = {cleanup, two, transit};
  const int expected[] = {1, 32, 0};
  for (int i = 0; i < 3; ++i) {
    for (throwing = 0; throwing < 2; ++throwing) {
      calls = sequence = destroyed = 0;
      origin = nullptr;
      try {
        paths[i]();
        if (throwing) return 10 + i;
      } catch (const Token &token) {
        if (!throwing || &token != origin || token.payload != 731) return 20 + i;
        if (sequence != expected[i] || destroyed) return 30 + i;
      } catch (...) {
        return 40 + i;
      }
      if (sequence != expected[i] || calls != 1 || destroyed != throwing)
        return 50 + i;
    }
  }
  return 0;
}
