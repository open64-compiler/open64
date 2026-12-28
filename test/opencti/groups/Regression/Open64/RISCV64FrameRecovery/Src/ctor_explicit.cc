extern void observe(int);
extern void fail();
struct Mark {
 int n;
 Mark(int i) : n(i) {}
 ~Mark() noexcept { observe(n); }
};
struct Owner { Mark a; Owner() try : a(1) {fail();} catch(int) {observe(2);throw;} };
void exercise(){ try { Owner a; } catch(int) { observe(3);throw; } }
