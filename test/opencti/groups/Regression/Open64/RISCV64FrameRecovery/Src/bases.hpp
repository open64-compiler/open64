// Shared definitions for the independent C++ ABI peers described in
// doc/OPEN64-RISCV-SHARED-CG-DESIGN.md. Only the layout is shared.
struct Left { long first; };
struct Right { long second; };
struct Both : Left, Right { long tail; };
struct Hidden : private Right {};
struct A : Right {};
struct B : Right {};
struct Repeat : A, B {};
struct Root : Right { long value; };
struct V1 : virtual Root { long first; };
struct V2 : virtual Root { long other; };
struct Join : V1, V2 {};
struct Life : Left, Right { ~Life() noexcept; };

void foreign(int);
void launch(int, Both *);
long dispatch(int);
Right *adjust();
void bounce();
void send(Join *);
long receive();
long slice();
