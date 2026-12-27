// Translate every ownership transition in the same PU family described by
// doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. The peer owns the independent log.
extern void event(int);
extern void step(int);
struct Base {
  Base();
  ~Base() noexcept;
};
struct Part {
  int id;
  Part(int);
  ~Part() noexcept;
};
struct Whole : Base {
  Part a, b;
  Whole();
  ~Whole() noexcept;
};

Base::Base() { step(1); }
Base::~Base() noexcept { event(8); }
Part::Part(int n) : id(n) { step(n); }
Part::~Part() noexcept { event(id + 3); }
Whole::Whole() : a(2), b(3) { step(4); }
Whole::~Whole() noexcept { event(9); }

// The completed-object destructor runs only on normal completion.
void construct() {
  Whole w;
}

// Use a destructor owned by the peer to observe the transfer at __cxa_throw.
struct Payload {
  int id;
  Payload(int);
  ~Payload() noexcept;
};
// Local dispatch must release storage before entering this catch.
int recover_object(int n) {
  try { throw Payload(n); }
  catch (int value) { return value; }
  return -1;
}

void raise_object(int n) {
  throw Payload(n);
}
