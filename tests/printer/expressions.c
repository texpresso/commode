int f(int x) { return - -x + -(-x) + - --x + +(+x) + +(++x) + !!x + ~~x + *&x; }
int g(int *p) { return *p / *p + (1.5).x + (0x1e)++ + (0x1p-3)->y; }
int q(void) { return sizeof (int){1} + sizeof(int) + sizeof q + (int){2}; }
void e(int a, int b) {
  a = (a, b);
  a = b ? a : b ? 1 : 2;
  a = (a = b) ? (a, b) : (b = 3);
  a = (a + b) * (a - b) / (a % b) << (a | b) && (a || b);
  a = b = 3;
  (a = b) = 3;
  a = __extension__ ({ int z = 3; z; });
  a = _Generic(a, int: 1, default: 2);
  a = (char)b + (unsigned long long)a + (int)-a;
  f(a, (a, b));
}
