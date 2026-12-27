extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
void exercise(){ for(int k=0;k<1;++k) { Mark x(1); break; } observe(2); }
