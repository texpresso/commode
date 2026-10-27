// Function declarations, definitions and calls.

int unprototyped();
int unprototyped(int a, double b);   // composite type gets the prototype
_Static_assert(_Generic(unprototyped, int (*)(int, double): 1), "");

static int helper(int x) { return x * 2; }
inline int inlined(int x) { return x + 1; }
_Noreturn void stop(void);

int knr(a, b) { return a + b; }

int apply(int (*f)(int), int x) { return f(x); }
int twice(int x) { return apply(helper, apply(&helper, x)); }

int (*choose(int which))(int) {
  return which ? helper : inlined;
}

long recursive(long n) { return n <= 1 ? 1 : n * recursive(n - 1); }

void calls(void) {
  int r = choose(1)(3);
  r = unprototyped(1, 2);
  r = knr(1.5f, 2);
  (*choose)(0);
  void (*vp)(void) = stop;
  vp();
}

struct pair { int a, b; };
struct pair make_pair(int a, int b) {
  struct pair p = { a, b };
  return p;
}
int sum_pair(struct pair p) { return p.a + p.b; }
int use_pair(void) { return sum_pair(make_pair(1, 2)) + make_pair(3, 4).b; }
