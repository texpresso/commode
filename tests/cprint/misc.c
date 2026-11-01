#include <stdarg.h>
/* va_list parameters, extreme constants, specifiers, shadowed typedefs */
int sum(int n, va_list ap) { int s = 0; while (n--) s += va_arg(ap, int); return s; }
int vsum(int n, ...) { va_list ap; va_start(ap, n); int s = sum(n, ap); va_end(ap); return s; }
int imin = -2147483647 - 1;
long long lmin = -9223372036854775807LL - 1;
unsigned u = -1;
double inf = 1e999, nan_ = 0.0 / 0.0;
static inline int sq(int x) { return x * x; }
_Noreturn void stop(void);
_Thread_local int tls;
_Alignas(16) char buf[3];
extern int renamed(void) __asm__("other_name");
__attribute__((noinline)) int attr(int x) { return x; }
typedef int T;
void shadow(void) {
  int (*T)(T x) = 0;   /* the cast of 0 is printed after T is a variable */
  (void)T;
}
int knr(a, b) { return a + b; }
