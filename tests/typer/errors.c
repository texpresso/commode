// Each declaration below contains one error; elaboration recovers and
// reports all of them.

struct point { int x, y; };
struct incomplete;
typedef int T;

int undeclared(void) { return missing; }
int bad_member(struct point p) { return p.z; }
int not_struct(int i) { return i.x; }
int bad_arrow(struct point p) { return p->x; }
int deref_int(int i) { return *i; }
void assign_rvalue(int i) { (i + 1)++; }
void assign_const(const int *p) { *p = 1; }
void assign_array(int a[2], int b[2]) { int c[2]; c = a; }
void incomplete_local(void) { struct incomplete s; }
int sizeof_incomplete(void) { return sizeof(struct incomplete); }
void bad_call(void) { int x; x(); }
int too_many(int);
void call_too_many(void) { too_many(1, 2); }
void call_too_few(void) { too_many(); }
void struct_to_int(struct point p) { int i = p; }
void add_pointers(int *p, int *q) { p + q; }
void bad_cond(struct point p) { if (p) ; }
void bad_switch(double d) { switch (d) { } }
void dup_case(int i) { switch (i) { case 1: case 1: ; } }
void stray_case(void) { case 1: ; }
void stray_break(void) { break; }
void stray_continue(void) { switch (0) { continue; } }
void return_value(void) { return 1; }
void undefined_label(void) { goto nowhere; }
void dup_label(void) { l: l: ; }
void not_constant_case(int i) { switch (i) { case i: ; } }
void redeclared(void) { int a; double a; }
int conflicting;
double conflicting;
int redefined(void) { return 0; }
int redefined(void) { return 1; }
struct point { int z; };
struct dup_member { int a; char a; };
struct bad_bitfield { double d : 3; };
struct wide_bitfield { char c : 9; };
struct flexible_middle { int a[]; int b; };
int negative[-1];
int vla_global[sizeof(int) + undeclared()];
int not_constant_init = undeclared();
_Static_assert(sizeof(int) == 8, "int is 64-bit");
void address_register(void) { register int r; int *p = &r; }
void address_bitfield(void) { struct { int b : 3; } s; int *p = &s.b; }
void array_init(void) { int a[2] = 3; }
void excess_designator(void) { int a[2] = { [5] = 1 }; }
void unknown_field(void) { struct point p = { .z = 1 }; }
enum e1 { A }; enum e1 { B };
void bad_cast(struct point p) { (int)p; }
void bad_float_cast(int *p) { (double)p; }
