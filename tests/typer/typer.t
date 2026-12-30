The elaborator checks a C file and prints it back with every conversion made
explicit, sizeof/alignof folded and struct layouts in comments.

Positive tests also compile with `gcc -std=gnu11 -fsyntax-only` (warnings.c
and the old-style definition in functions.c need -fpermissive), so their
_Static_assert checks are cross-validated against GCC.

Layout of structs, unions and bit-fields (default target, x86-64 System V):

  $ commode elaborate layout.c
  struct basic { /* size 12, align 4 */
    char c; /* offset 0 */
    int i; /* offset 4 */
    short s; /* offset 8 */
  };
  struct with_double { /* size 24, align 8 */
    char c; /* offset 0 */
    double d; /* offset 8 */
    char e; /* offset 16 */
  };
  struct nested { /* size 24, align 8 */
    char tag; /* offset 0 */
    struct basic b; /* offset 4 */
    long l; /* offset 16 */
  };
  union u { /* size 8, align 8 */
    char c[5]; /* offset 0 */
    int i; /* offset 0 */
    double d; /* offset 0 */
  };
  struct bits { /* size 16, align 4 */
    unsigned int a : 3; /* offset 0, bit 0 */
    unsigned int b : 5; /* offset 0, bit 3 */
    int c : 30; /* offset 4, bit 0 */
    char d; /* offset 8 */
    unsigned int e : 1; /* offset 12, bit 0 */
  };
  struct char_bits { /* size 2, align 1 */
    char a : 4; /* offset 0, bit 0 */
    char b : 4; /* offset 0, bit 4 */
    char c : 4; /* offset 1, bit 0 */
  };
  struct unnamed_bits { /* size 2, align 1 */
    char c; /* offset 0 */
    int : 4; /* offset 0, bit 8 */
  };
  struct flexible { /* size 8, align 8 */
    int n; /* offset 0 */
    double data[]; /* offset 8 */
  };
  struct <anonymous1> { /* size 4, align 2 */
    short lo; /* offset 0 */
    short hi; /* offset 2 */
  };
  union <anonymous2> { /* size 4, align 4 */
    int i; /* offset 0 */
    float f; /* offset 0 */
    struct <anonymous1>; /* offset 0 */
  };
  struct anonymous { /* size 8, align 4 */
    int kind; /* offset 0 */
    union <anonymous2>; /* offset 4 */
  };
  struct aligned { /* size 32, align 16 */
    char c; /* offset 0 */
    int x; /* offset 16 */
  };
  struct list { /* size 16, align 8 */
    int value; /* offset 0 */
    struct list *next; /* offset 8 */
  };

Literals:

  $ commode elaborate constants.c
  const char *s = (const char *)"tab\there \"quoted\" \001";
  const int *w = (const int *)L"wide";
  unsigned long big = 18446744073709551615UL;
  double d = 0.1;
  float f = 10000000000.0f;
  long double ld = -2.5L;
  int neg = (int)-2147483648L;

Integer promotions and usual arithmetic conversions:

  $ commode elaborate conversions.c
  char c;
  unsigned char uc;
  short s;
  unsigned short us;
  _Bool b;
  int i;
  unsigned int u;
  long l;
  unsigned long ul;
  long long ll;
  float f;
  double d;
  long double ld;
  enum e {
    E0 = 0,
    E1 = 1,
  };
  enum e en;
  struct <anonymous1> { /* size 8, align 4 */
    unsigned int small : 7; /* offset 0, bit 0 */
    unsigned int full : 32; /* offset 4, bit 0 */
  };
  struct <anonymous1> bf;
  void conversions(void)
  {
    i = (int)c + (int)s;
    u = (unsigned int)i;
    d = (double)(f * (float)i);
    c = (char)ld;
    ul = (unsigned long)-1;
    b = (_Bool)&i;
    l = (long)(u + (unsigned int)i - (unsigned int)(int)c);
  }

Declarators and typedefs:

  $ commode elaborate declarators.c
  int *p;
  int **pp;
  int a[3];
  int *ap[4];
  int (*pa)[5];
  int (*fp)(int, char *);
  int (*fps[2])(void);
  void (*signal_like(int sig, void (*handler)(int)))(int);
  char *(*(*complex)[3])(double);
  const int *pci;
  int *const cpi = (int *)0;
  const volatile int *const *cvp;
  int *restrict rp;
  _Atomic int ai;
  int *_Atomic aip;
  int matrix[2][3];
  int old_style();
  int prototyped(void);
  int variadic(const char *fmt, ...);
  int array_param(int *a, int *b, int n, int *vla, int (*m)[*]);
  int function_param(int (*f)(int));
  typedef int myint;
  typedef myint *myint_ptr;
  typedef int fn_t(int);
  typedef fn_t *fn_ptr;
  typedef int arr3[3];
  typedef const int cint;
  myint_ptr q;
  fn_ptr fq;
  fn_t declared_via_typedef;
  arr3 table[2];
  cint constant = 1;
  unsigned long size(arr3 *x)
  {
    return 12UL + 24UL;
  }

Initializers, with designators and brace elision:

  $ commode elaborate initializers.c
  struct point { /* size 8, align 4 */
    int x; /* offset 0 */
    int y; /* offset 4 */
  };
  struct line { /* size 16, align 4 */
    struct point from; /* offset 0 */
    struct point to; /* offset 8 */
  };
  union value { /* size 8, align 8 */
    int i; /* offset 0 */
    double d; /* offset 0 */
    char bytes[8]; /* offset 0 */
  };
  int scalars[3] = { [0] = 1, [1] = 2, [2] = 3 };
  int sparse[10] = { [2] = 2, [7] = 7, [8] = 8 };
  int overridden[3] = { [0] = 1, [1] = 20, [2] = 3 };
  int grid[2][3] = { [0] = { [0] = 1, [1] = 2, [2] = 3 }, [1] = { [0] = 4 } };
  int grid_braced[2][3] = { [0] = { [0] = 1 }, [1] = { [0] = 4, [1] = 5 } };
  struct point origin = { .x = 0 };
  struct point designated = { .x = 2, .y = 1 };
  struct line elided = { .from = { .x = 1, .y = 2 }, .to = { .x = 3, .y = 4 } };
  struct line mixed = { .from = { .y = 6 }, .to = { .x = 5 } };
  struct line lines[3] = { [1] = { .to = { .x = 1, .y = 2 } }, [2] = { .from = { .x = 3 } } };
  union value v1 = { .i = 42 };
  union value v2 = { .d = 1.5 };
  union value v3 = { .bytes = "abc" };
  char str[6] = "hello";
  char exact[5] = "hello";
  char padded[8] = "hi";
  char chars[2] = { [0] = (char)97, [1] = (char)98 };
  const char *strings[3] = { [0] = (const char *)"one", [1] = (const char *)"two", [2] = (const char *)0 };
  int scalar_braces = 3;
  struct point *ptr = &origin;
  int *elem_ptr = &grid[1][2];
  long address_arith = (long)0;
  int *offset = scalars + 1;
  union <anonymous1> { /* size 4, align 4 */
    int i; /* offset 0 */
    float f; /* offset 0 */
  };
  struct anonymous { /* size 8, align 4 */
    int kind; /* offset 0 */
    union <anonymous1>; /* offset 4 */
  };
  struct anonymous anon = { .kind = 1, { .f = (float)2 } };
  struct anonymous anon2 = { { .f = 2.5f } };
  void locals(int n)
  {
    struct point p = { .x = n, .y = n + 1 };
    struct point q = p;
    int vals[2] = { [0] = n, [1] = n * 2 };
    struct point *cl = &(struct point){ .y = n };
    int *ints = (int [3]){ [0] = 1, [1] = 2, [2] = 3 };
    char buf[16] = "";
    static int counter = 0;
  }

Expressions:

  $ commode elaborate expressions.c
  struct s { /* size 32, align 8 */
    int a; /* offset 0 */
    struct s *next; /* offset 8 */
    int arr[4]; /* offset 16 */
  };
  int printf(const char *, ...);
  int g(int, double);
  int unproto();
  void expressions(struct s *p, struct s v, int *ip, void *vp, const char *cp, int i, unsigned int u, double d, float f)
  {
    long diff = ip - (ip + 2);
    ip = ip + i;
    ip = 1 + ip;
    ip += 2;
    ip--;
    vp = (void *)ip;
    ip = (int *)vp;
    cp = (const char *)vp;
    i = ip == (int *)0;
    i = vp != ip;
    i = ip < ip + 1;
    i = !ip;
    i = p->next->a + v.a + v.arr[1] + p->arr[i] + i[p->arr];
    i = *ip + ip[0] + *&i;
    ip = &p->arr[2];
    ip = p->arr;
    i = (int)16UL + (int)32UL;
    i = g((int)u, (double)i);
    i = g((int)f, (double)f);
    i = unproto((double)f, 99, (int)(short)1);
    printf((const char *)"%d %f %s\n", i, (double)f, cp);
    d = i ? d : (double)u;
    vp = i ? (void *)ip : vp;
    ip = i ? ip : (int *)0;
    cp = (const char *)(i ? "yes" : "no");
    i = i, u = (unsigned int)i;
    i += d;
    u <<= 3;
    u = (~u ^ (u & (unsigned int)255)) | (u >> 2);
    i = -i + +i - !i;
    v = *p;
    p->next = &v;
    i = ((i > 0) && (u < 10U)) || (d >= 1.0);
    i++, ++i, i--, --i;
    d++;
    (void)i;
    int (*fp)(int, double) = g;
    i = fp(1, (double)2) + (*fp)(3, (double)4);
    i = 1 + 2;
    i = ({ int t = i * 2; t + 1; });
    i = (struct s){ .a = 1 }.a;
  }

Statements:

  $ commode elaborate statements.c
  int statements(int n, const char *s)
  {
    int total = 0;
    for (int i = 0; i < n; i++)
    {
      if (i % 2)
        continue;
      total += i;
    }
    for (; ; )
      break;
    while (n > 0)
      n--;
    do
    {
      total++;
    }
    while (total < 10);
    switch ((int)*s)
    {
      case 97:
      case 98:
        total = 1;
      break;
      case 99:
        {
          int local = total;
          total = local * 2;
        }
      default:
        total = -1;
    }
    switch (n)
      case 1:
        total = 0;
    if (!s)
      goto out;
    else if ((int)*s == 120)
      return 2;
    total += __func__[0];
    out:
    return total;
  }
  void nothing(void)
  {
    return;
  }
  void loop_scopes(void)
  {
    for (int i = 0; i < 3; i++)
      for (int i = 0; i < 2; i++)
        ;
    long i = (long)4;
    {
      struct local { /* size 4, align 4 */
        int x; /* offset 0 */
      };
      struct local l = { .x = 1 };
      i += l.x;
    }
  }

Scopes, tags and linkage:

  $ commode elaborate scopes.c
  typedef int T;
  int x = 1;
  struct S { /* size 4, align 4 */
    int a; /* offset 0 */
  };
  enum color {
    RED = 0,
    GREEN = 5,
    BLUE = 6,
  };
  enum color c = (enum color)BLUE;
  enum <anonymous1> {
    NEG = -1,
    POS = 1,
  };
  extern int later;
  int later = 2;
  int later;
  int tentative[];
  int tentative[4];
  static int internal;
  int f(int);
  int f(int x)
  {
    return x;
  }
  void shadowing(void)
  {
    T t = x;
    int x = 2;
    {
      double x = (double)3;
      T T = 1;
      t = T + (int)x;
    }
    struct S { /* size 8, align 8 */
      double d; /* offset 0 */
    };
    struct S inner = { .d = (double)x };
    struct S *ip = &inner;
    ip->d = (double)1;
    {
      struct S;
      struct S *opaque = (struct S *)0;
      struct S { /* size 1, align 1 */
        char ch; /* offset 0 */
      };
      struct S done;
      opaque = &done;
    }
    enum color {
      RED2 = 10,
    };
    enum color shade = (enum color)RED2;
    extern int later;
    later = (int)shade;
  }
  void tag_forward(void)
  {
    struct list *head;
    struct list { /* size 16, align 8 */
      int v; /* offset 0 */
      struct list *next; /* offset 8 */
    };
    struct list node = { .v = 1, .next = (struct list *)0 };
    head = &node;
    head->next = head;
  }

Functions:

  $ commode elaborate functions.c
  int unprototyped();
  int unprototyped(int a, double b);
  static int helper(int x)
  {
    return x * 2;
  }
  int inlined(int x)
  {
    return x + 1;
  }
  void stop(void);
  int knr(a, b)
  {
    return a + b;
  }
  int apply(int (*f)(int), int x)
  {
    return f(x);
  }
  int twice(int x)
  {
    return apply(helper, apply(&helper, x));
  }
  int (*choose(int which))(int)
  {
    return which ? helper : inlined;
  }
  long recursive(long n)
  {
    return n <= (long)1 ? (long)1 : n * recursive(n - (long)1);
  }
  void calls(void)
  {
    int r = choose(1)(3);
    r = unprototyped(1, (double)2);
    r = knr((double)1.5f, 2);
    (*choose)(0);
    void (*vp)(void) = stop;
    vp();
  }
  struct pair { /* size 8, align 4 */
    int a; /* offset 0 */
    int b; /* offset 4 */
  };
  struct pair make_pair(int a, int b)
  {
    struct pair p = { .a = a, .b = b };
    return p;
  }
  int sum_pair(struct pair p)
  {
    return p.a + p.b;
  }
  int use_pair(void)
  {
    return sum_pair(make_pair(1, 2)) + make_pair(3, 4).b;
  }

Variable length arrays:

  $ commode elaborate vla.c
  void vla(int n, int m)
  {
    int a[n];
    int b[n][m];
    int (*p)[m] = b;
    unsigned long s1 = sizeof(int [n]);
    unsigned long s2 = sizeof(int [m]);
    unsigned long s3 = sizeof(int [4][m]);
    a[0] = b[1][2] + p[0][1];
  }
  int matrix_sum(int rows, int cols, int (*m)[cols])
  {
    int total = 0;
    for (int i = 0; i < rows; i++)
      for (int j = 0; j < cols; j++)
        total += m[i][j];
    return total;
  }

Warnings do not stop elaboration:

  $ commode elaborate -q warnings.c
  warnings.c:3.28-41: warning: implicit declaration of function 'later_defined'
  warnings.c:4.38-39: warning: initializing makes pointer from integer without a cast
  warnings.c:5.38-39: warning: initializing makes integer from pointer without a cast
  warnings.c:6.49-50: warning: incompatible pointer types initializing 'double *' from 'int *'
  warnings.c:7.45-47: warning: initializing discards qualifiers from pointer target type
  warnings.c:8.42-47: warning: comparison between pointer and integer
  warnings.c:9.49-55: warning: comparison of distinct pointer types ('int *' and 'char *')
  warnings.c:10.28-35: warning: 'return' with no value, in function returning non-void
  warnings.c:11.38-40: warning: excess elements in initializer
  warnings.c:12.31-35: warning: multi-character character constant
  warnings.c:13.34-39: warning: initializer-string for array is too long
  warnings.c:14.49-69: warning: integer constant is so large that it is unsigned
  warnings.c:15.52-61: warning: pointer type mismatch in conditional expression
  warnings.c:16.35-52: warning: invalid application of 'sizeof' to a function type
  warnings.c:17.0-4: warning: declaration does not declare anything

Errors are reported, elaboration resumes at the next declaration or
statement and the exit code is 1:

  $ commode elaborate -q errors.c
  errors.c:8.30-37: error: 'missing' undeclared
  errors.c:9.42-43: error: 'struct point' has no member named 'z'
  errors.c:10.31-34: error: request for member 'x' in something not a structure or union ('int')
  errors.c:11.39-43: error: invalid type argument of '->' (have 'struct point')
  errors.c:12.30-32: error: invalid type argument of unary '*' (have 'int')
  errors.c:13.29-34: error: expression is not assignable
  errors.c:14.34-36: error: assignment of read-only location
  errors.c:15.50-51: error: assignment to expression with array type 'int [2]'
  errors.c:16.48-49: error: storage size of 's' isn't known
  errors.c:17.37-62: error: invalid application of 'sizeof' to incomplete type 'struct incomplete'
  errors.c:18.29-32: error: called object is not a function ('int')
  errors.c:20.27-41: error: too many arguments to function
  errors.c:21.26-36: error: too few arguments to function
  errors.c:22.45-46: error: incompatible types initializing 'int' from 'struct point'
  errors.c:23.36-41: error: invalid operands to binary operator ('int *' and 'int *')
  errors.c:24.36-37: error: condition has type 'struct point' where a scalar is required
  errors.c:25.36-37: error: switch quantity not an integer
  errors.c:26.49-50: error: duplicate case value
  errors.c:27.24-33: error: case label not within a switch statement
  errors.c:28.25-31: error: break statement not within loop or switch
  errors.c:29.41-50: error: continue statement not within a loop
  errors.c:30.26-35: error: 'return' with a value, in function returning void
  errors.c:31.34-41: error: label 'nowhere' used but not defined
  errors.c:32.26-27: error: duplicate label 'l'
  errors.c:33.50-51: error: case label is not an integer constant expression (variable 'i')
  errors.c:34.38-39: error: redeclaration of 'a'
  errors.c:36.7-18: error: conflicting types for 'conflicting' ('int' and 'double')
  errors.c:38.4-13: error: redefinition of 'redefined'
  errors.c:39.7-12: error: redefinition of 'struct point'
  errors.c:40.0-36: error: duplicate member 'a'
  errors.c:41.29-30: error: bit-field has invalid type 'double'
  errors.c:42.28-29: error: width of bit-field 'c' exceeds its type
  errors.c:43.29-30: error: flexible array member not at end of struct
  errors.c:44.13-15: error: size of array is negative
  errors.c:45.4-14: error: object 'vla_global' with variably modified type must have automatic storage
  errors.c:46.4-21: error: initializer element is not constant
  errors.c:47.15-31: error: static assertion failed: "int is 64-bit"
  errors.c:48.55-57: error: address of register variable 'r' requested
  errors.c:49.64-68: error: cannot take address of bit-field
  errors.c:50.35-36: error: invalid initializer for an object of type 'int [2]'
  errors.c:51.44-47: error: array index in initializer exceeds array bounds
  errors.c:52.46-48: error: unknown field 'z' specified in initializer
  errors.c:53.20-22: error: redefinition of 'enum e1'
  errors.c:54.32-38: error: invalid cast from 'struct point' to 'int'
  errors.c:55.30-39: error: invalid cast from 'int *' to 'double'
  [1]

The parser test corpus elaborates without errors, except for the files that
are not meant to parse and one that includes <stdio.h> (no system include path):

  $ for f in ../parser/*.c; do
  >   commode elaborate -q -atomic-permissive-syntax $f > /dev/null 2>&1 || echo "failed: $f"
  > done
  failed: ../parser/bitfield_declaration_ambiguity.fail.c
  failed: ../parser/dangling_else_misleading.fail.c
  failed: ../parser/enum-trick.c

The target platform is configurable:

  $ commode elaborate -list-targets
  x86_64-linux     x86-64 System V (LP64)
  i386-linux       i386 System V (ILP32)
  aarch64-linux    AArch64 AAPCS64 (LP64)
  arm-linux        32-bit ARM EABI (ILP32)
  riscv64-linux    RISC-V LP64D
  x86_64-windows   x86-64 Windows, MSVC ABI (LLP64)
  x86_64-mingw     x86-64 Windows, MinGW-w64 (LLP64)
  wasm32-emscripten WebAssembly, Emscripten (ILP32)

  $ for t in x86_64-linux i386-linux aarch64-linux arm-linux riscv64-linux x86_64-windows; do
  >   echo "== $t"; commode elaborate -target $t targets.c
  > done
  == x86_64-linux
  char size_of_long[8];
  char size_of_pointer[8];
  char size_of_long_double[16];
  char align_of_long_long[8];
  char align_of_double[8];
  char char_is_signed[2];
  char size_of_wide_string[8];
  char size_of_va_list[24];
  unsigned long sizes = 4UL + (unsigned long)((char *)0 - (char *)0) + (unsigned long)97;
  struct scalars { /* size 48, align 16 */
    char c; /* offset 0 */
    long long ll; /* offset 8 */
    double d; /* offset 16 */
    long double ld; /* offset 32 */
  };
  struct bitfields { /* size 16, align 8 */
    char c; /* offset 0 */
    char d; /* offset 4 */
    long long x : 40; /* offset 8, bit 0 */
    short s : 9; /* offset 14, bit 0 */
  };
  struct unnamed { /* size 2, align 1 */
    char c; /* offset 0 */
    int : 4; /* offset 0, bit 8 */
  };
  union bits { /* size 4, align 4 */
    char a : 3; /* offset 0, bit 0 */
    int b : 17; /* offset 0, bit 0 */
  };
  == i386-linux
  char size_of_long[4];
  char size_of_pointer[4];
  char size_of_long_double[12];
  char align_of_long_long[4];
  char align_of_double[4];
  char char_is_signed[2];
  char size_of_wide_string[8];
  char size_of_va_list[4];
  unsigned long sizes = (unsigned long)(4U + (unsigned int)((char *)0 - (char *)0) + (unsigned int)97);
  struct scalars { /* size 32, align 4 */
    char c; /* offset 0 */
    long long ll; /* offset 4 */
    double d; /* offset 12 */
    long double ld; /* offset 20 */
  };
  struct bitfields { /* size 12, align 4 */
    char c; /* offset 0 */
    char d; /* offset 4 */
    long long x : 40; /* offset 4, bit 8 */
    short s : 9; /* offset 10, bit 0 */
  };
  struct unnamed { /* size 2, align 1 */
    char c; /* offset 0 */
    int : 4; /* offset 0, bit 8 */
  };
  union bits { /* size 4, align 4 */
    char a : 3; /* offset 0, bit 0 */
    int b : 17; /* offset 0, bit 0 */
  };
  == aarch64-linux
  char size_of_long[8];
  char size_of_pointer[8];
  char size_of_long_double[16];
  char align_of_long_long[8];
  char align_of_double[8];
  char char_is_signed[1];
  char size_of_wide_string[8];
  char size_of_va_list[32];
  unsigned long sizes = 4UL + (unsigned long)((char *)0 - (char *)0) + (unsigned long)97U;
  struct scalars { /* size 48, align 16 */
    char c; /* offset 0 */
    long long ll; /* offset 8 */
    double d; /* offset 16 */
    long double ld; /* offset 32 */
  };
  struct bitfields { /* size 16, align 8 */
    char c; /* offset 0 */
    char d; /* offset 4 */
    long long x : 40; /* offset 8, bit 0 */
    short s : 9; /* offset 14, bit 0 */
  };
  struct unnamed { /* size 4, align 4 */
    char c; /* offset 0 */
    int : 4; /* offset 0, bit 8 */
  };
  union bits { /* size 4, align 4 */
    char a : 3; /* offset 0, bit 0 */
    int b : 17; /* offset 0, bit 0 */
  };
  == arm-linux
  char size_of_long[4];
  char size_of_pointer[4];
  char size_of_long_double[8];
  char align_of_long_long[8];
  char align_of_double[8];
  char char_is_signed[1];
  char size_of_wide_string[8];
  char size_of_va_list[4];
  unsigned long sizes = (unsigned long)(4U + (unsigned int)((char *)0 - (char *)0) + 97U);
  struct scalars { /* size 32, align 8 */
    char c; /* offset 0 */
    long long ll; /* offset 8 */
    double d; /* offset 16 */
    long double ld; /* offset 24 */
  };
  struct bitfields { /* size 16, align 8 */
    char c; /* offset 0 */
    char d; /* offset 4 */
    long long x : 40; /* offset 8, bit 0 */
    short s : 9; /* offset 14, bit 0 */
  };
  struct unnamed { /* size 4, align 4 */
    char c; /* offset 0 */
    int : 4; /* offset 0, bit 8 */
  };
  union bits { /* size 4, align 4 */
    char a : 3; /* offset 0, bit 0 */
    int b : 17; /* offset 0, bit 0 */
  };
  == riscv64-linux
  char size_of_long[8];
  char size_of_pointer[8];
  char size_of_long_double[16];
  char align_of_long_long[8];
  char align_of_double[8];
  char char_is_signed[1];
  char size_of_wide_string[8];
  char size_of_va_list[8];
  unsigned long sizes = 4UL + (unsigned long)((char *)0 - (char *)0) + (unsigned long)97;
  struct scalars { /* size 48, align 16 */
    char c; /* offset 0 */
    long long ll; /* offset 8 */
    double d; /* offset 16 */
    long double ld; /* offset 32 */
  };
  struct bitfields { /* size 16, align 8 */
    char c; /* offset 0 */
    char d; /* offset 4 */
    long long x : 40; /* offset 8, bit 0 */
    short s : 9; /* offset 14, bit 0 */
  };
  struct unnamed { /* size 2, align 1 */
    char c; /* offset 0 */
    int : 4; /* offset 0, bit 8 */
  };
  union bits { /* size 4, align 4 */
    char a : 3; /* offset 0, bit 0 */
    int b : 17; /* offset 0, bit 0 */
  };
  == x86_64-windows
  char size_of_long[4];
  char size_of_pointer[8];
  char size_of_long_double[8];
  char align_of_long_long[8];
  char align_of_double[8];
  char char_is_signed[2];
  char size_of_wide_string[6];
  char size_of_va_list[8];
  unsigned long sizes = (unsigned long)(4ULL + (unsigned long long)((char *)0 - (char *)0) + (unsigned long long)(int)97);
  struct scalars { /* size 32, align 8 */
    char c; /* offset 0 */
    long long ll; /* offset 8 */
    double d; /* offset 16 */
    long double ld; /* offset 24 */
  };
  struct bitfields { /* size 24, align 8 */
    char c; /* offset 0 */
    char d; /* offset 1 */
    long long x : 40; /* offset 8, bit 0 */
    short s : 9; /* offset 16, bit 0 */
  };
  struct unnamed { /* size 8, align 4 */
    char c; /* offset 0 */
    int : 4; /* offset 4, bit 0 */
  };
  union bits { /* size 4, align 1 */
    char a : 3; /* offset 0, bit 0 */
    int b : 17; /* offset 0, bit 0 */
  };

GNU extensions:
  $ commode elaborate gnu.c
  __asm__(".globl marker");
  typedef struct __va_list_tag va_list[1];
  struct empty { /* size 0, align 1 */
  };
  enum color {
    RED = 0,
    GREEN = 2,
    BLUE = 3,
  };
  struct point { /* size 24, align 4 */
    int x; /* offset 0 */
    int y; /* offset 4 */
    int arr[4]; /* offset 8 */
  };
  int sum(int n, ...)
  {
    va_list ap;
    __builtin_va_start(ap, n);
    int s = 0;
    for (int i = 0; i < n; i++)
      s += __builtin_va_arg(ap, int);
    __builtin_va_end(ap);
    return s;
  }
  int classify(int c)
  {
    switch (c)
    {
      case 48 ... 57:
        return 1;
      case 97 ... 122:
        c++;
      ;
      case 65:
        return 2;
    }
    return 0;
  }
  int dispatch(int op)
  {
    static void *table[2] = { [0] = &&add, [1] = &&sub };
    goto *table[op];
    add:
    return 1;
    sub:
    return 2;
  }
  int max(int a, int b)
  {
    int m = ({ int _b = b; a > _b ? a : _b; });
    int *p = &m;
    return (int)((unsigned long)*p + 16UL);
  }
  int lookup[16] = { [0] = 1, [1] = 1, [2] = 1, [3] = 1, [8] = 2, [9] = 2, [10] = 2, [11] = 2, [12] = 2, [13] = 2, [14] = 2, [15] = 2 };
  unsigned long cycles(void)
  {
    unsigned int lo;
    unsigned int hi;
    __asm__ volatile("rdtsc" : "=a"(lo), "=d"(hi));
    __asm__ volatile("" : : : "memory");
    __asm__("mov %[src], %[dst]" : [dst] "=r"(lo) : [src] "r"(hi) : "cc");
    return ((unsigned long)hi << 32) | (unsigned long)lo;
  }
  int jump(int x)
  {
    __asm__ goto("jmp %l0" : : : : out);
    return x;
    out:
    return -x;
  }
