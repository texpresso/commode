  $ commode parse -std c11 -atomic-permissive-syntax < argument_scope.c
  typedef struct foo foo;
  void blah(int foo)
  {
    foo = 1;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < atomic.c
  typedef _Atomic(int) atomic_int;
  typedef _Atomic int atomic_int;
  typedef _Atomic _Atomic _Atomic(int) atomic_int;
  typedef const int const_int;
  typedef const atomic_int const_atomic_int;
  typedef _Atomic const int const_atomic_int;
  typedef const _Atomic int const_atomic_int;
  typedef const _Atomic(int) const_atomic_int;
  typedef _Atomic const_int const_atomic_int;
  typedef int *_Atomic atomic_int_ptr;
  typedef _Atomic(int *) atomic_int_ptr;
  typedef int _Atomic *int_atomic_ptr;
  typedef _Atomic(int) *int_atomic_ptr;
  typedef int int_fn();
  typedef _Atomic int atomic_int_array[3];
  _Atomic struct S {
    int n;
  };
  struct S _Atomic atomic_s_no_missing_semicolon;
  int *const _Atomic atomic_return_type();
  $ commode parse -std c11 -atomic-permissive-syntax < c11-noreturn.c
  _Noreturn int f();
  int _Noreturn f();
  $ commode parse -std c11 -atomic-permissive-syntax < c1x-alignas.c
  _Alignas(4) char c1;
  unsigned char _Alignas(long) c2;
  char _Alignas(16) c3;
  char _Alignas(_Alignof(int)) c5;
  $ commode parse -std c11 -atomic-permissive-syntax < char-literal-printing.c
  int test1(void)
  {
    return '\\';
  }
  int test2(void)
  {
    return L'\\';
  }
  int test3(void)
  {
    return '\'';
  }
  int test4(void)
  {
    return L'\'';
  }
  int test5(void)
  {
    return '\a';
  }
  int test6(void)
  {
    return L'\a';
  }
  int test7(void)
  {
    return '\b';
  }
  int test8(void)
  {
    return L'\b';
  }
  int test11(void)
  {
    return '\f';
  }
  int test12(void)
  {
    return L'\f';
  }
  int test13(void)
  {
    return '\n';
  }
  int test14(void)
  {
    return L'\n';
  }
  int test15(void)
  {
    return '\r';
  }
  int test16(void)
  {
    return L'\r';
  }
  int test17(void)
  {
    return '\t';
  }
  int test18(void)
  {
    return L'\t';
  }
  int test19(void)
  {
    return '\v';
  }
  int test20(void)
  {
    return L'\v';
  }
  int test21(void)
  {
    return 'c';
  }
  int test22(void)
  {
    return L'c';
  }
  int test23(void)
  {
    return '\x3';
  }
  int test24(void)
  {
    return L'\x3';
  }
  int test25(void)
  {
    return L'\x333';
  }
  $ commode parse -std c11 -atomic-permissive-syntax < c-namespace.c
  void bla1()
  {
    struct XXX;
    int XXX;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < control-scope.c
  int f(int z)
  {
    if (z + sizeof(enum {a})) return 1 + sizeof(enum {a});
    return 0;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < declarators.c
  extern int a1[];
  void f1(int [*]);
  char *X;
  void (*signal(int, void (*)(int)))(int);
  int aaaa, ***C, *const D, B(int);
  int *A;
  struct str;
  void test2(int *P, int A)
  {
    struct str;
    int Array[*(int *)P + A];
  }
  struct xyz {
    int y;
  };
  enum myenum {ASDFAS};
  struct test10 {
    int a;
  } static test10x;
  struct test11 {
    int a;
  } const test11x;
  struct test13 {
    int a;
  } test13x;
  struct EnumBitfield {
    enum E2 {e2} : 4;
  };
  enum E11 {A1 = 1};
  int PR20634 = sizeof(struct {
    int n;
  } [5]);
  $ commode parse -std c11 -atomic-permissive-syntax < designator.c
  int X[] = {[5] = 7};
  struct foo {
    int arr[10];
  };
  struct foo Y[10] = {[4].arr[2] = 4};
  $ commode parse -std c11 -atomic-permissive-syntax < expressions.c
  void test1()
  {
    if (sizeof (int){1})
    {
    }
    if (sizeof(int))
    {
    }
    (void)(int)4;
    (void)(int){4};
    int A = (struct {
      int a;
    }){1}.a;
  }
  int test2(int a, int b)
  {
    return a ? ((void)a, b) : a;
  }
  int test3(int a, int b, int c)
  {
    return a = b = c;
  }
  int test4()
  {
    test4();
    return 0;
  }
  struct X0 {
    struct {
      struct {
        int c[10][9];
      } b;
    } a;
  };
  void test_sizeof()
  {
    int arr[10];
    (void)sizeof arr[0];
    (void)sizeof arr[0];
    (void)sizeof arr[0];
  }
  $ commode parse -std c11 -atomic-permissive-syntax < long-long-struct.c
  typedef struct {
    long long foo;
  } mystruct;
  $ commode parse -std c11 -atomic-permissive-syntax < function-decls.c
  void foo()
  {
    int X;
    X = sizeof(void (*(*)())());
    X = sizeof(int (*)(int, float, ...));
    X = sizeof(void (*(int arga, void (*argb)(double Y)))(void *Z));
  }
  $ commode parse -std c11 -atomic-permissive-syntax < statements.c
  void test1()
  {
    {
      ;
      {
        ;
        ;
      }
    }
    ;
    ;
  }
  void test2()
  {
    if (0)
    {
      if (1)
      {
      }
    }
    else
    {
    }
    do
    {
    }
    while (0);
    while (0) while (0) do; while (0);
    for ((void)0; 0; (void)0) for (;;) for ((void)9; 0; (void)2);
    for (int X = 0; 0; (void)0);
  }
  void test3()
  {
    switch (0)
    {
      case 4:
      if (0)
      {
        case 6:
        ;
      }
      default:
      ;
    }
  }
  void test4()
  {
    if (0);
    int X;
    foo:
    if (0);
  }
  typedef int t;
  void test5()
  {
    if (0);
    t x = 0;
    if (0);
  }
  $ commode parse -std c11 -atomic-permissive-syntax < struct-recursion.c
  struct s1 {
    struct s2 *A;
  };
  struct s2 {
    struct s1 *B;
  };
  struct s1 a;
  struct s2 b;
  $ commode parse -std c11 -atomic-permissive-syntax < types.c
  typedef int X;
  struct Y {
    short X;
  };
  typedef struct foo {
    int x;
  } foo;
  void test()
  {
    foo *foo;
    foo->x = 0;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < local_typedef.c
  typedef int T1;
  void f(void)
  {
    typedef int *T2;
    T1 x1;
    T2 x2;
    x1 = 0;
    x2 = 0;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < declaration_ambiguity.c
  typedef int T;
  void f(void)
  {
    unsigned int;
    const T;
    T x;
    unsigned T;
    T = 1;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < declarator_visibility.c
  typedef int T, T1(T);
  void f(void)
  {
    int (*T)(T x) = 0;
    int T1 = sizeof ((int)T1);
  }
  $ commode parse -std c11 -atomic-permissive-syntax < enum_shadows_typedef.c
  typedef int T;
  void f(void)
  {
    int x = (int)(enum {T})1;
    x = (int)T;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < enum_constant_visibility.c
  typedef int T;
  void f(void)
  {
    int x;
    x = (enum {T, U = T + 1})1 + T;
    int y = U - T;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < namespaces.c
  typedef int S, T, U;
  struct S {
    int T;
  };
  union U {
    int x;
  };
  void f(void)
  {
    struct S s = {.T = 1};
    T:
    s.T = 2;
    union U u = {1};
    goto T;
    S ss = 1;
    T tt = 1;
    U uu = 1;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < local_scope.c
  typedef int T;
  void f(void)
  {
    T y = 1;
    if (1)
    {
      int T;
      T = 1;
    }
    T x = 1;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < block_scope.c
  typedef int T;
  int x;
  void f(void)
  {
    {
      T T;
      T = 1;
      typedef int x;
    }
    x = 1;
    T u;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < if_scopes.c
  typedef int T, U;
  int x;
  void f(void)
  {
    if (sizeof(enum {T}))
      x = sizeof(enum {U}) + T;
    else
    {
      U u = (int)T;
    }
    switch (sizeof(enum {U})) x = U;
    T t;
    U u;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < loop_scopes.c
  typedef int T, U;
  int x;
  void f(void)
  {
    for (int T = 0; sizeof(enum {U});) x = U + T;
    for (sizeof(enum {U});;) x = U + sizeof(enum {T});
    while (sizeof(enum {U})) x = U;
    do x = sizeof(enum {U}) + U; while ((U)1 + sizeof(enum {U}));
    T u3;
    U u4;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < no_local_scope.c
  typedef int T, U, V;
  int x;
  int f(void)
  {
    x = sizeof(enum {T});
    label:
    x = sizeof(enum {U});
    return sizeof(enum {V});
    x = T + U + V;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < function_parameter_scope.c
  typedef long T, U;
  enum {V} (*f(T T, enum {U} y, int x[T + U]))(T t);
  T x[(U)V + 1];
  $ commode parse -std c11 -atomic-permissive-syntax < function_parameter_scope_extends.c
  typedef long T, U;
  enum {V} (*f(T T, enum {U} y, int x[T + U]))(T t)
  {
    long l = T + U + V + x[0] + y;
    return 0;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < dangling_else.c
  int f(void)
  {
    if (0) if (1) return 1; else return 0;
    return 1;
  }
SHOULD FAIL:
  $ commode parse -std c11 -atomic-permissive-syntax < dangling_else_misleading.fail.c
  :8.10-11: (offset 129) error: parse error
  [1]
  $ commode parse -std c11 -atomic-permissive-syntax < dangling_else_lookahead.c
  typedef int T;
  void f(void)
  {
    for (int T;;) if (1);
    T x;
    x = 0;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < dangling_else_lookahead.if.c
  typedef int T;
  void f(void)
  {
    if (sizeof(enum {T}) == 0);
    T x;
    x = 0;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < parameter_declaration_ambiguity.c
  typedef int T;
  void f(int x, int (T), int T);
  $ commode parse -std c11 -atomic-permissive-syntax < parameter_declaration_ambiguity.test.c
  typedef int T;
  void f(int (T), T x);
  $ commode parse -std c11 -atomic-permissive-syntax < bitfield_declaration_ambiguity.c
  typedef signed int T;
  struct S {
    unsigned T : 3;
    const T : 3;
  };
SHOULD FAIL (does not because we do not have a semantic analysis):
  $ commode parse -std c11 -atomic-permissive-syntax < bitfield_declaration_ambiguity.fail.c
  typedef signed int T;
  struct S {
    const T : 3;
  };
  int f(struct S s)
  {
    return s.T;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < bitfield_declaration_ambiguity.ok.c
  typedef signed int T;
  struct S {
    unsigned T : 3;
  };
  int f(struct S s)
  {
    return s.T;
  }
  $ commode parse -std c11 -atomic-permissive-syntax < atomic_parenthesis.c
  int _Atomic x;
  $ commode parse -std c11 -atomic-permissive-syntax < aligned_struct_c18.c
  struct {
    _Alignas(int) char x;
  };
  $ ls *.c
  aligned_struct_c18.c
  argument_scope.c
  atomic.c
  atomic_parenthesis.c
  bitfield_declaration_ambiguity.c
  bitfield_declaration_ambiguity.fail.c
  bitfield_declaration_ambiguity.ok.c
  block_scope.c
  c-namespace.c
  c11-noreturn.c
  c1x-alignas.c
  char-literal-printing.c
  control-scope.c
  dangling_else.c
  dangling_else_lookahead.c
  dangling_else_lookahead.if.c
  dangling_else_misleading.fail.c
  declaration_ambiguity.c
  declarator_visibility.c
  declarators.c
  designator.c
  enum-trick.c
  enum.c
  enum_constant_visibility.c
  enum_shadows_typedef.c
  expressions.c
  function-decls.c
  function_parameter_scope.c
  function_parameter_scope_extends.c
  if_scopes.c
  local_scope.c
  local_typedef.c
  long-long-struct.c
  loop_scopes.c
  namespaces.c
  no_local_scope.c
  parameter_declaration_ambiguity.c
  parameter_declaration_ambiguity.test.c
  statements.c
  struct-recursion.c
  typedef_star.c
  types.c
  variable_star.c

Every program prints back to the same syntax tree:
  $ for f in *.c; do commode parse -std c11 -atomic-permissive-syntax -roundtrip < $f > /dev/null 2>&1 || echo $f; done
  dangling_else_misleading.fail.c
  enum-trick.c
