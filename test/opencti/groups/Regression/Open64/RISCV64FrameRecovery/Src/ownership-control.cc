// Independent scope and allocation checks for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Payload 92 is reserved for allocation failure. Digit 9 rejects an
// adjusted address, a duplicate release or a release without acquisition.
extern void exercise();
static int stage, events, acquired;
alignas(16) static char buffer[1024];
void observe(int n) { events = events * 10 + n; }
void fail() { throw 41; }
int choose() { return stage; }
void *allocate(unsigned long n) {
  if (stage == 5 || n > sizeof buffer) throw 92;
  if (acquired) observe(9);
  acquired = 1;
  return buffer;
}
void release(void *p) {
  observe(acquired && p == buffer ? 3 : 9);
  acquired = 0;
}

// Observe every failed position, normal completion and the ownership
// transfer boundary. Reject both changed exceptions and missing releases.
int main() {
  const int checks[] = { EXPECTED_TRACE };
  const int payloads[] = { EXPECTED_PAYLOADS };
  for (stage = 0; stage < int(sizeof checks / sizeof *checks); ++stage) {
    int got = 0;
    events = 0;
    try { exercise(); } catch (int n) { got = n; }
    catch (...) { return 98; }
    if (got != payloads[stage]) return 10 + stage;
    if (events != checks[stage]) return 20 + stage;
    if (acquired) return 30 + stage;
  }
  return 0;
}
