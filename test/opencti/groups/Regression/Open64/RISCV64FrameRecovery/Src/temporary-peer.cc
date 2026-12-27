// An independent C++ ABI peer observes full expressions constructed by
// Open64. See doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
struct Item;
extern void condition(bool);
extern void explicit_throw(bool);
extern void extended(bool);
extern void repeated();
extern void joined(bool);
extern void discarded(bool);
extern void exercise(int);
extern void logical(bool);
static int stop, trace, attempts, depth, bad;
static const void *objects[4];
static int ids[4];
void record(int id) { trace = trace * 10 + id; }

// Keep actual addresses as well as IDs so a skipped constructor or a
// duplicate destructor cannot hide behind the expected digits.
void completed(int id, const void *address) {
  if (depth == 4) {
    bad = 1;
    return;
  }
  ids[depth] = id;
  objects[depth++] = address;
}

void destroyed(int id, const void *address) {
  if (!depth || objects[depth - 1] != address || ids[depth - 1] != id) {
    bad = 1;
    return;
  }
  --depth;
  record(id);
}

// Point 5 is beyond the control-flow join, inside the full expression.
// Every completed object must still be alive there.
void step(int n) {
  if (n == 5 && trace)
    bad = 1;
  if (n < 5)
    attempts = attempts * 10 + n;
  if (n == stop)
    throw n;
}

bool accept(const Item &) {
  step(9);
  return true;
}

struct Path {
  int arm, fail, calls, order;
};

// Trace 9 marks the following statement. A local bound to a reference
// outlives it. Exit ranges separate missed throws, wrong payloads, foreign
// exceptions and lifetime violations. Each executable runs all paths.
int main() {
  const Path cases[] = {
    {1, 0, 12, 219}, {1, 1, 1, 0}, {1, 6, 1, 1}, {1, 2, 12, 1},
    {1, 7, 12, 21}, {1, 5, 12, 21}, {1, 12, 12, 21}, {1, 11, 12, 21},
    {2, 0, 3, 39}, {2, 3, 3, 0}, {2, 8, 3, 3}, {2, 5, 3, 3},
    {3, 0, 0, 9}, {3, 5, 0, 0},
    {4, 0, 4, 49}, {4, 4, 4, 0}, {4, 9, 4, 4}, {4, 5, 4, 4},
    {5, 0, 0, 9}, {5, 5, 0, 0},
    {6, 0, 1, 198}, {6, 1, 1, 8}, {6, 5, 1, 18}, {6, 11, 1, 18},
    {7, 0, 2, 298}, {7, 2, 2, 8}, {7, 7, 2, 28}, {7, 5, 2, 28},
    {8, 0, 1, 19}, {8, 1, 1, 0}, {8, 5, 1, 1},
    {9, 0, 2, 29}, {9, 2, 2, 0}, {9, 5, 2, 2},
    {10, 0, 1, 918}, {10, 1, 1, 8}, {10, 5, 1, 18},
    {11, 0, 2, 928}, {11, 2, 2, 8}, {11, 7, 2, 28},
    {12, 0, 44, 49949}, {12, 4, 4, 0}, {12, 9, 4, 4},
    {13, 0, 4, 49}, {13, 4, 4, 0}, {13, 9, 4, 4}, {14, 0, 0, 7},
    {15, 15, 3, 3}, {16, 0, 0, 9}
  };
  int pos = 0;
  for (const Path &p : cases) {
    ++pos;
    stop = p.fail;
    trace = attempts = depth = bad = 0;
    try {
      if (p.arm <= 3)
        exercise(p.arm);
      else if (p.arm <= 5)
        logical(p.arm == 5);
      else if (p.arm <= 7)
        joined(p.arm == 6);
      else if (p.arm <= 9)
        discarded(p.arm == 8);
      else if (p.arm <= 11)
        extended(p.arm == 10);
      else if (p.arm == 12)
        repeated();
      else if (p.arm <= 14)
        condition(p.arm == 13);
      else
        explicit_throw(p.arm == 15);
      if (p.fail)
        return pos;
    } catch (int n) {
      if (!p.fail || n != p.fail)
        return 50 + pos;
    } catch (...) {
      return 100 + pos;
    }
    if (bad || depth || attempts != p.calls || trace != p.order)
      return 150 + pos;
  }
  return 0;
}
