  $ commode parse -std c11 -roundtrip < expressions.c
  int f(int x)
  {
    return - -x + - -x + - --x + + +x + + ++x + !!x + ~~x + *&x;
  }
  int g(int *p)
  {
    return *p / *p + (1.5).x + (0x1e)++ + (0x1p-3)->y;
  }
  int q(void)
  {
    return sizeof (int){1} + sizeof(int) + sizeof q + (int){2};
  }
  void e(int a, int b)
  {
    a = (a, b);
    a = b ? a : b ? 1 : 2;
    a = (a = b) ? (a, b) : (b = 3);
    a = (a + b) * (a - b) / (a % b) << (a | b) && (a || b);
    a = b = 3;
    (a = b) = 3;
    a = __extension__({
      int z = 3;
      z;
    });
    a = _Generic(a, int: 1, default: 2);
    a = (char)b + (unsigned long long)a + (int)-a;
    f(a, (a, b));
  }
  $ commode parse -std c11 -roundtrip < declarations.c
  int x __asm__("foo");
  int y __attribute__((aligned(16)));
  void h(void) __attribute__((noreturn));
  struct __attribute__((packed)) S {
    char c;
    int i;
  };
  struct S2 {
    char c;
    int i;
  } __attribute__((packed));
  __attribute__((aligned(16))) struct A {
    int a;
  } va;
  struct B {
    int b;
  } __attribute__((aligned(16))) vb;
  __extension__ typedef long long ll;
  static const unsigned int ci = 3;
  inline static int is(void);
  int const ic;
  const int *const volatile *restrict pp;
  int (*(*fp)(int))[3];
  void k(int (*)(int), int *(*)[2], int (*[4])(void));
  void (*signal(int, void (*)(int)))(int);
  void arrays(int a[static const 3], int b[*], int c[restrict]);
  typedef int T;
  int m(int (T));
  struct F {
    unsigned a : 3, : 2, b : 1;
    struct {
      int x;
    };
    union {
      int y;
      float z;
    } u;
  };
  struct {
    int u, v;
  } s = {.u = 1, .v = 2},
    *ps = &s;
  int arr[] = {[0] = 1, [2] = 3};
  enum E {A, B = 3, C};
  _Static_assert(1, "ok");
  $ commode parse -std c11 -roundtrip < statements.c
  void r(int a, int b)
  {
    if (a) if (b) a = 1; else b = 2;
    if (a)
    {
      if (b) a = 1;
    }
    else
      b = 2;
    if (a) a = 1; else if (b) b = 2; else a = b;
    while (a) if (b) a--;
    for (int i = 0, j; i < 3; i++)
    {
    }
    for (;;) break;
    for (; a;) continue;
    switch (a)
    {
      case 1:
      case 2:
      b++;
      break;
      default:
      ;
    }
    l:
    a = 0;
    goto l;
    do a++; while (a < 3);
    do
    {
      a++;
    }
    while (a < 3);
    while (a);
  }
  $ commode parse -std c11 -roundtrip < gnu.c
  __asm__(".globl marker");
  typedef __builtin_va_list va_list;
  struct empty {};
  enum __attribute__((packed)) color {
    RED,
    GREEN __attribute__((deprecated)) = 2,
    BLUE
  };
  struct point {
    int x, y;
    int arr[4];
  };
  unsigned __int128 wide;
  int sum(int n, ...)
  {
    va_list ap;
    __builtin_va_start(ap, n);
    int s = 0;
    for (int i = 0; i < n; i++) s += __builtin_va_arg(ap, int);
    __builtin_va_end(ap);
    return s;
  }
  int classify(int c)
  {
    switch (c)
    {
      case '0' ... '9':
      return 1;
      case 'a' ... 'z':
      c++;
      __attribute__((fallthrough));
      case 'A':
      return 2;
    }
    return 0;
  }
  int dispatch(int op)
  {
    static void *table[] = {&&add, &&sub};
    goto *table[op];
    add: __attribute__((unused))
    return 1;
    sub:
    return 2;
  }
  int max(int a, int b)
  {
    __typeof__(a) m = __extension__({
      __typeof__(b) _b = b;
      a > _b ? a : _b;
    });
    __typeof__(int *) p = &m;
    return *p + __builtin_offsetof(struct point, arr[2]);
  }
  int lookup[16] = {[0 ... 3] = 1, [8 ... 15] = 2};
  unsigned long cycles(void)
  {
    unsigned lo, hi;
    __asm__ volatile("rdtsc" : "=a"(lo), "=d"(hi));
    __asm__ volatile("" : : : "memory");
    __asm__("mov %[src], %[dst]" : [dst] "=r"(lo) : [src] "r"(hi) : "cc");
    return (unsigned long)hi << 32 | lo;
  }
  int jump(int x)
  {
    __asm__ goto("jmp %l0" : : : : out);
    return x;
    out:
    return -x;
  }
