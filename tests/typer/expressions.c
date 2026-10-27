// Typing of expressions.

struct s { int a; struct s *next; int arr[4]; };
int printf(const char *, ...);
int g(int, double);
int unproto();

void expressions(struct s *p, struct s v, int *ip, void *vp, const char *cp,
                 int i, unsigned u, double d, float f) {
  long diff = ip - (ip + 2);
  ip = ip + i;
  ip = 1 + ip;
  ip += 2;
  ip--;
  vp = ip;
  ip = vp;
  cp = (const char *)vp;
  i = ip == 0;
  i = vp != ip;
  i = ip < ip + 1;
  i = !ip;
  i = p->next->a + v.a + v.arr[1] + p->arr[i] + i[p->arr];
  i = *ip + ip[0] + *&i;
  ip = &p->arr[2];
  ip = p->arr;
  i = (int)sizeof p->arr + (int)sizeof(struct s);
  i = g(u, i);
  i = g(f, f);
  i = unproto(f, 'c', (short)1);
  printf("%d %f %s\n", i, f, cp);
  d = i ? d : u;
  vp = i ? ip : vp;
  ip = i ? ip : 0;
  cp = i ? "yes" : "no";
  i = i, u = i;
  i += d;
  u <<= 3;
  u = ~u ^ (u & 0xff) | (u >> 2);
  i = -i + +i - !i;
  v = *p;
  p->next = &v;
  i = (i > 0) && (u < 10u) || (d >= 1.0);
  i++, ++i, i--, --i;
  d++;
  (void)i;
  int (*fp)(int, double) = g;
  i = fp(1, 2) + (*fp)(3, 4);
  i = _Generic(i, int: 1, default: 2) + _Generic(d, int: 1, default: 2);
  i = __extension__ ({ int t = i * 2; t + 1; });
  i = (struct s){ .a = 1 }.a;
}
