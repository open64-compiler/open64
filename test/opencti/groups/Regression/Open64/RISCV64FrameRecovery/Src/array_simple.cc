extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct A { int id; A(int i):id(i){} ~A() noexcept {observe(id);} };
void exercise(){ A a[]={A(1),A(2),A(3)}; }
