// External C++ exception owner and ABI oracle for scalar frame recovery.
// Build with Clang, libc++abi and LLVM libunwind under the unit README.md.
// See doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. No Open64 landing pads are used.

extern int leaf(int);
extern int cross();
extern int preserved();
extern int floating();
extern int large();
extern int split();
extern int nested();

struct Token {
  int site;
  int cookie;
};

static int requested, calls, mask, cleanups, path;

// The foreign cleanup must complete once before the caller's catch.
struct Guard {
  ~Guard() { ++cleanups; }
};

// Keep the throw independent of the transit code and its frame layout.
static __attribute__((noinline)) void visit(int site)
{
  Guard guard;
  ++calls;
  mask |= site;
  if (requested == site) throw Token{site, 731};
}

// Each external call is a distinct PC and the normal path has a known result.
void foreign() { visit(1); }
int after() { visit(2); return 41; }
int value() { return 0; }
double initial() { return 2.5; }
int mode() { return path; }
void touch(volatile char *p) { p[0] = 3; }

// A typed catch and a normal control must agree on which calls ran.
// Keep a saved GPR and FPR live across both exits from the foreign frame.
static bool check(int (*bridge)(), int site, int expected)
{
  requested = site;
  calls = mask = cleanups = 0;
  register long integer asm("s4") = 0x12345678;
  register double real asm("fs5") = 3.25;
  asm volatile("" : "+r"(integer), "+f"(real));
  try {
    if (bridge() != expected || site != 0) return false;
  } catch (const Token &token) {
    if (!site || token.site != site || token.cookie != 731) return false;
  } catch (...) {
    return false;
  }
  asm volatile("" : "+r"(integer), "+f"(real));
  const int count = site == 1 ? 1 : 2;
  return integer == 0x12345678 && real == 3.25 && calls == count &&
         cleanups == count && mask == (site == 1 ? 1 : 3);
}

// Return distinct codes for failed shapes and for a broken early return.
int main()
{
  if (leaf(41) != 42) return 1;
  path = 1;
  if (split() != 43) return 2;
  path = 0;
  int (*const bridges[])() = {cross, preserved, floating, large, split, nested};
  for (int i = 0; i < 6; ++i) {
    for (int site = 0; site <= 2; ++site) {
      if (!check(bridges[i], site, i == 5 ? 43 : 42)) return 10 + 3 * i + site;
    }
  }
  return 0;
}
