// Integer promotions and usual arithmetic conversions.

char c; unsigned char uc; short s; unsigned short us; _Bool b;
int i; unsigned u; long l; unsigned long ul; long long ll;
float f; double d; long double ld;
enum e { E0, E1 } en;
struct { unsigned small : 7; unsigned full : 32; } bf;

_Static_assert(_Generic(c, char: 1) && _Generic(+c, int: 1), "");
_Static_assert(_Generic(-uc, int: 1) && _Generic(~s, int: 1), "");
_Static_assert(_Generic(us + us, int: 1) && _Generic(b + b, int: 1), "");
_Static_assert(_Generic(i + u, unsigned: 1) && _Generic(u + l, long: 1), "");
_Static_assert(_Generic(i + ul, unsigned long: 1) && _Generic(l + ll, long long: 1), "");
_Static_assert(_Generic(ul + ll, unsigned long long: 1), "");
_Static_assert(_Generic(u + ll, long long: 1), "");
_Static_assert(_Generic(i + f, float: 1) && _Generic(f + d, double: 1), "");
_Static_assert(_Generic(d + ld, long double: 1) && _Generic(ll + f, float: 1), "");
_Static_assert(_Generic(c << l, int: 1) && _Generic(l >> c, long: 1), "shifts");
_Static_assert(_Generic(i < u, int: 1) && _Generic(!d, int: 1), "");
_Static_assert(_Generic(i && d, int: 1), "");
_Static_assert(_Generic(E0, int: 1) && _Generic(en + 0, unsigned: 1), "enums");
_Static_assert(_Generic(bf.small + 0, int: 1) && _Generic(bf.full + 0, unsigned: 1), "");
_Static_assert(_Generic(i ? c : s, int: 1) && _Generic(i ? i : u, unsigned: 1), "");
_Static_assert(_Generic(i ? f : d, double: 1), "");
_Static_assert(_Generic(c = 1, char: 1) && _Generic(s += 1, short: 1), "");
_Static_assert(_Generic(uc++, unsigned char: 1), "");
_Static_assert(_Generic(sizeof(int), unsigned long: 1), "");
_Static_assert(_Generic((char)i, char: 1) && _Generic((i, l), long: 1), "");

_Static_assert(-1 < 0 && !(-1 < 0u), "");
_Static_assert((unsigned char)-1 == 255 && (signed char)200 == -56, "");
_Static_assert(-7 / 2 == -3 && -7 % 2 == -1 && 7u / 2 == 3, "");
_Static_assert(-1 >> 1 == -1 && 0xffffffffu >> 31 == 1 && (_Bool)256 == 1, "");
_Static_assert((unsigned short)65537 == 1 && (int)3.9 == 3 && (int)-3.9 == -3, "");
_Static_assert(-1L == 0xffffffffffffffffUL && 0u - 1 == 4294967295u, "");

void conversions(void) {
  i = c + s;
  u = i;
  d = f * i;
  c = ld;
  ul = -1;
  b = &i;
  l = u + i - c;
}
