// Independent exception and storage observer for doc/OPEN64-RISCV-SHARED-CG-DESIGN.md.
// Only release of the original buffer contributes the final digit 3.
extern void exercise();
static int seen;
void observe(int i){ seen=seen*10+i; }
void fail(){ throw 41; }
int choose(){ return 0; }
alignas(16) static char buffer[1024];
void *allocate(unsigned long n) { if (n>sizeof buffer) throw 92; return buffer; }
void release(void *p) { observe(p==buffer ? 3 : 9); }
int main() {
 int got=0;
 try { exercise(); } catch(int n) { got=n; }
 catch(...) {return 98;}
 if(got!=EXPECTED_PAYLOAD) return 95;
 return seen==EXPECTED_TRACE ? 0 : 100+seen%150;
}
