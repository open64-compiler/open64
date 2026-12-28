// Independent lifetime and exception-storage oracle for
// doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. LLD wraps only the caller's ABI calls.
extern int recover_object(int);
extern void construct();
extern void raise_object(int);
static int sequence;
static int failure;
static void *pending;
static int freed;
static int destroyed;
static int bad;

void event(int id) { sequence = sequence * 10 + id; }
void step(int id) { if (failure == id) throw id; }

extern "C" void *__real___cxa_allocate_exception(unsigned long) noexcept;
extern "C" void __real___cxa_free_exception(void *) noexcept;
extern "C" void *__wrap___cxa_allocate_exception(unsigned long n) noexcept {
  void *storage = __real___cxa_allocate_exception(n);
  if (!pending) pending = storage;
  return storage;
}
extern "C" void __wrap___cxa_free_exception(void *p) noexcept {
  if (!p || p != pending) bad = 1;
  ++freed;
  __real___cxa_free_exception(p);
}

struct Payload {
  int id;
  Payload(int);
  ~Payload() noexcept;
};
Payload::Payload(int n) : id(n) {
  if (this != pending) bad = 2;
  if (n == 7) throw 41;
}
Payload::~Payload() noexcept {
  if (this != pending) bad = 3;
  ++destroyed;
}

// Each distinct digit identifies one destructor in execution order.
int main() {
  const int expected[] = {9658, 0, 8, 58, 658};
  for (failure = 0; failure <= 4; ++failure) {
    sequence = 0;
    try {
      construct();
      if (failure) return 20;
    } catch (int value) {
      if (value != failure) return 21;
    }
    if (sequence != expected[failure]) return 30 + failure;
  }
  pending = nullptr;
  try {
    raise_object(7);
    return 40;
  } catch (int value) {
    if (value != 41 || !pending || destroyed || freed != 1 || bad) return 42;
  }
  pending = nullptr;
  if (recover_object(7) != 41 || !pending || destroyed || freed != 2 || bad)
    return 46;
  pending = nullptr;
  try {
    raise_object(9);
    return 43;
  } catch (const Payload &item) {
    if (&item != pending || item.id != 9 || destroyed || bad) return 44;
  }
  return destroyed == 1 && freed == 2 && !bad ? 0 : 45;
}
