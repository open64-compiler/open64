// Open64 owns both destruction paths. Verify against a separate ABI peer.
// See doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
extern void foreign();
extern void observed(int) noexcept;

// The definition below belongs to the Open64 translation unit.
struct Guard {
  int tag;
  ~Guard() noexcept;
};

// Report the tag from generated destructor code on either path.
Guard::~Guard() noexcept
{
  observed(tag);
}

// A single automatic object needs one exceptional cleanup.
void cleanup()
{
  Guard guard{1};
  foreign();
}

// The two updates distinguish reverse destruction from construction order.
void two()
{
  Guard first{2};
  Guard second{3};
  foreign();
}

// This PU follows both protected functions and must not inherit their tables.
void transit()
{
  foreign();
}
