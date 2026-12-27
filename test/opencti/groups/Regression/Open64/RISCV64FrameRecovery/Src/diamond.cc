// Open64 constructs the full hierarchy and the thrown copy. Both paths
// are observed in doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
struct Right { long second; };
struct Root : Right { long value; };
struct V1 : virtual Root { long first; };
struct V2 : virtual Root { long other; };
struct Join : V1, V2 {};

void launch() {
  Join obj;
  obj.second = 11;
  obj.value = 22;
  obj.first = 33;
  obj.other = 44;
  throw obj;
}

// Complete-object construction, matching and rethrow within Open64.
long local_diamond() {
  try {
    launch();
  } catch (Root &base) {
    base.second += 5;
    throw;
  }
  return -1;
}
