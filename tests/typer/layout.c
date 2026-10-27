// Struct and union layout, checked against the x86-64 System V ABI.
// (unsigned long)&((T *)0)->m is the usual offsetof idiom.

struct basic { char c; int i; short s; };
_Static_assert(sizeof(struct basic) == 12 && _Alignof(struct basic) == 4, "basic");
_Static_assert((unsigned long)&((struct basic *)0)->i == 4, "basic.i");
_Static_assert((unsigned long)&((struct basic *)0)->s == 8, "basic.s");

struct with_double { char c; double d; char e; };
_Static_assert(sizeof(struct with_double) == 24, "with_double");
_Static_assert((unsigned long)&((struct with_double *)0)->d == 8, "with_double.d");

struct nested { char tag; struct basic b; long l; };
_Static_assert(sizeof(struct nested) == 24, "nested");
_Static_assert((unsigned long)&((struct nested *)0)->b.s == 12, "nested.b.s");

union u { char c[5]; int i; double d; };
_Static_assert(sizeof(union u) == 8 && _Alignof(union u) == 8, "union");

struct bits {
  unsigned a : 3;
  unsigned b : 5;
  int c : 30;      // does not fit in the first unit: moves to offset 4
  char d;
  unsigned : 0;    // aligns the next bit-field to a new unit
  unsigned e : 1;
};
_Static_assert(sizeof(struct bits) == 16, "bits");

struct char_bits { char a : 4; char b : 4; char c : 4; };
_Static_assert(sizeof(struct char_bits) == 2 && _Alignof(struct char_bits) == 1, "char_bits");

struct unnamed_bits { char c; int : 4; };   // unnamed bit-fields do not align
_Static_assert(sizeof(struct unnamed_bits) == 2, "unnamed_bits");

struct flexible { int n; double data[]; };
_Static_assert(sizeof(struct flexible) == 8, "flexible");
_Static_assert((unsigned long)&((struct flexible *)0)->data == 8, "flexible.data");

struct anonymous {
  int kind;
  union { int i; float f; struct { short lo, hi; }; };
};
_Static_assert(sizeof(struct anonymous) == 8, "anonymous");
_Static_assert((unsigned long)&((struct anonymous *)0)->hi == 6, "anonymous.hi");

struct aligned { char c; _Alignas(16) int x; };
_Static_assert(sizeof(struct aligned) == 32, "aligned");
_Static_assert((unsigned long)&((struct aligned *)0)->x == 16, "aligned.x");

struct list { int value; struct list *next; };
_Static_assert(sizeof(struct list) == 16, "list");

_Static_assert(sizeof(long double) == 16 && _Alignof(long double) == 16, "long double");
_Static_assert(sizeof(_Bool) == 1 && sizeof(long long) == 8 && sizeof(void *) == 8, "scalars");
_Static_assert(sizeof(int[3][5]) == 60 && sizeof(struct basic[2]) == 24, "arrays");
_Static_assert(sizeof(_Complex double) == 16 && _Alignof(_Complex float) == 4, "complex");
