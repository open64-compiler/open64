// Open64 owns these exception edges. The personality supplies the adjusted
// base address, as described in doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
#include "bases.hpp"

void launch(int mode, Both *object) {
  if (mode == 1) throw Both{{11}, {77}, 33};
  if (mode == 2) throw object;
  if (mode == 3) throw Hidden{};
  throw Repeat{{{51}}, {{63}}};
}

long dispatch(int mode) {
  try {
    foreign(mode);
  } catch (const Right &base) {
    return base.second;
  } catch (const Left &first) {
    return first.first;
  } catch (...) {
    return -5;
  }
  return 0;
}

Right *adjust() {
  try {
    foreign(2);
  } catch (Right *p) {
    return p;
  }
  return nullptr;
}

void bounce() {
  try {
    foreign(1);
  } catch (Right &base) {
    base.second += 5;
    throw;
  }
}

// Exercise pointer RTTI and a virtual base shared by both branches.
void send(Join *p) {
  throw p;
}

long receive() {
  try {
    foreign(5);
  } catch (const Root &base) {
    return base.value + base.second;
  }
  return -1;
}

// Mutating the slice must leave the complete thrown object intact.
long slice() {
  try {
    foreign(1);
  } catch (Right copy) {
    copy.second += 9;
    return copy.second;
  }
  return -1;
}
