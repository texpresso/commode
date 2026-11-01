__asm__(".globl marker");
typedef __builtin_va_list va_list;
struct empty {};
enum __attribute__((packed)) color { RED, GREEN __attribute__((deprecated)) = 2, BLUE };
struct point { int x, y; int arr[4]; };
unsigned __int128 wide;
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
  switch (c) {
  case '0' ... '9': return 1;
  case 'a' ... 'z':
    c++;
    __attribute__((fallthrough));
  case 'A': return 2;
  }
  return 0;
}
int dispatch(int op)
{
  static void *table[] = { &&add, &&sub };
  goto *table[op];
add: __attribute__((unused))
  return 1;
sub:
  return 2;
}
int max(int a, int b)
{
  __typeof__(a) m = ({ __typeof__(b) _b = b; a > _b ? a : _b; });
  typeof(int *) p = &m;
  return *p + __builtin_offsetof(struct point, arr[2]);
}
int lookup[16] = { [0 ... 3] = 1, [8 ... 15] = 2 };
unsigned long cycles(void)
{
  unsigned lo, hi;
  __asm__ __volatile__("rdtsc" : "=a"(lo), "=d"(hi));
  asm volatile("" : : : "memory");
  asm("mov %[src], %[dst]" : [dst] "=r"(lo) : [src] "r"(hi) : "cc");
  return ((unsigned long)hi << 32) | lo;
}
int jump(int x)
{
  asm goto("jmp %l0" : : : : out);
  return x;
out:
  return -x;
}
