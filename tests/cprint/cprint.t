commode prints the elaborated program back as C that compiles again. Each
output is checked with `gcc -std=gnu11 -Wall -Werror`.

  $ check() { commode rewrite "$@" > out.c && gcc -std=gnu11 -Wall -Werror -Wno-unused -c out.c -o /dev/null && grep -v '^typedef\|^extern' out.c; }

Untagged structs, unions and enums get a reserved tag, named after the
typedef that follows them, if any. Anonymous members are printed inline,
and so are their members in designated initializers. A tag defined in a
controlling expression stays in the scope of its statement:

  $ check tags.c
  struct __anon_point {
    int x;
  };
  enum __anon_color {
    RED = 0,
    GREEN = 1,
  };
  struct __anon_outer_named {
    char a;
    char b;
  };
  struct outer {
    int kind;
    union {
      int i;
      float f;
    };
    struct __anon_outer_named named;
  };
  struct outer o = { .kind = 1, .i = 2, .named = { .a = 97, .b = 98 } };
  int get(struct outer *p)
  {
    return p->i + p->named.a;
  }
  void tags_in_conditions(int n)
  {
    typedef int T;
    {
      enum __anon {
        T = 1,
      };
      if (4UL)
        n++;
    }
    T x = n;
    while (x--)
    {
      struct S {
        int a;
      };
      struct S s = { .a = x };
      n += s.a;
    }
  }

Dangling elses, labels before declarations, multiple declarations in a for
loop and the parentheses suggested by -Wparentheses:

  $ check stmts.c
  int f(int a, int b)
  {
    if (a)
      if (b)
        return 1;
      else
        return 2;
    else
      a = 3;
    goto label;
    label:
    ;
    int c = a;
    {
      int i = 0;
      int j = 1;
      for (; i < c; i++, j++)
        a += j;
    }
    switch (a)
    {
      case 0:
        {
          int d = 1;
          return d;
        }
      default:
        break;
    }
    if ((a = b))
      return a;
    return ((a & 3) + (b << (c - 1)) && a) || b;
  }

va_list parameters, constants without literal, declaration specifiers and
attributes. In the explicit-cast mode, the cast of 0 refers to the type
behind T, since T is a variable at that point:

  $ check -cc-system-dirs gcc misc.c
  int sum(int n, __builtin_va_list ap)
  {
    int s = 0;
    while (n--)
      s += __builtin_va_arg(ap, int);
    return s;
  }
  int vsum(int n, ...)
  {
    va_list ap;
    __builtin_va_start(ap, n);
    int s = sum(n, ap);
    __builtin_va_end(ap);
    return s;
  }
  int imin = -2147483647 - 1;
  long long lmin = -9223372036854775807LL - 1;
  unsigned int u = -1;
  double inf = __builtin_inf();
  double nan_ = 0.0 / 0.0;
  static inline int sq(int x)
  {
    return x * x;
  }
  _Noreturn void stop(void);
  _Thread_local int tls;
  _Alignas(16) char buf[3];
  __attribute__((noinline)) int attr(int x)
  {
    return x;
  }
  void shadow(void)
  {
    int (*T)(T x) = 0;
    (void)T;
  }
  int knr(a, b)
  int a;
  int b;
  {
    return a + b;
  }
  $ check -explicit-casts -cc-system-dirs gcc misc.c | grep -A3 '^void shadow'
  void shadow(void)
  {
    int (*T)(T x) = (int (*)(int x))0;
    (void)T;
  $ grep renamed out.c
  extern int renamed(void) __asm__("other_name");

The parser tests round-trip, except the tags declared in parameter lists,
which have prototype scope and cannot be moved (and the invalid tests):

  $ for f in ../parser/*.c ../typer/*.c; do
  >   case $f in *.fail.c|*/errors.c|*/warnings.c|*/atomic_parenthesis.c) continue;; esac
  >   commode rewrite -cc-system-dirs gcc $f > out.c 2>/dev/null &&
  >   gcc -std=gnu11 -fsyntax-only -w out.c 2>/dev/null || echo "FAIL $f"
  > done
  FAIL ../parser/function_parameter_scope.c
  FAIL ../parser/function_parameter_scope_extends.c
