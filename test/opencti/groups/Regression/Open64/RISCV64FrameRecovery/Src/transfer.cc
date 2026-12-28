// Lexical exit probes for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// No manual cleanup or catch is needed for the ordinary transfers.
extern void observe(int);
extern void fail();
struct Guard {
  int id;
  Guard(int n) : id(n) {}
  ~Guard() noexcept { observe(id); }
};

// Preserve one common object on the taken edge and both on fallthrough.
void split(bool leave) {
  Guard older(1);
  {
    Guard middle(2);
    Guard recent(3);
    if (leave)
      goto out;
    observe(4);
  }
out:
  observe(5);
}

// A same-block forward jump leaves both objects alive at the label.
void same() {
  Guard first(1);
  Guard second(2);
  goto here;
here:
  observe(3);
}

// The label precedes a declaration in the very same compound.
void back() {
  int n = 0;
  Guard older(1);
again:
  ++n;
  Guard fresh(n + 1);
  if (n < 2)
    goto again;
  observe(4);
}

// A break leaves only the switch. Continue skips it and leaves the loop body.
void select_edge(bool next) {
  Guard outer(1);
  for (int i = 0; i < 2; ++i) {
    Guard body(2);
    switch (i) {
    default: {
      Guard inner(3);
      if (next)
        continue;
      break;
    }
    }
    observe(4);
  }
  observe(5);
}

// A jump escaping the handler must release its ownership once.
void caught() {
  try { fail(); }
  catch (int) {
    Guard local(3);
    goto done;
  }
done:
  observe(5);
}

struct Throwing {
  ~Throwing() noexcept(false) { observe(2); fail(); }
};

// If this normal transfer throws, the jump is abandoned. The older
// guard is still live and the failing destructor cannot run again.
void interrupt_exit() {
  Guard older(1);
  {
    Throwing value;
    goto out;
  }
out:
  observe(9);
}

// A loop initializer survives continue and is released at the common exit.
void initial(bool stop) {
  Guard first(1);
  int i = 0;
  for (Guard guard(4); i < 2; ++i) {
    Guard second(2);
    if (stop)
      break;
    continue;
  }
  observe(5);
}

// Exiting the handler must close the catch even without a local object.
void empty_handler() {
  try { fail(); }
  catch (int) { goto outside; }
outside:
  observe(6);
}
