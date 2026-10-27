// Types and values of literals. _Generic(e, T: 1) fails to compile unless
// e has type T.

_Static_assert(_Generic(1, int: 1) && _Generic(1u, unsigned: 1), "");
_Static_assert(_Generic(1l, long: 1) && _Generic(1ul, unsigned long: 1), "");
_Static_assert(_Generic(1ll, long long: 1) && _Generic(1ull, unsigned long long: 1), "");
_Static_assert(_Generic(1LU, unsigned long: 1) && _Generic(1LLU, unsigned long long: 1), "");
_Static_assert(_Generic(2147483647, int: 1) && _Generic(2147483648, long: 1), "");
_Static_assert(_Generic(0x7fffffff, int: 1) && _Generic(0x80000000, unsigned: 1), "");
_Static_assert(_Generic(0x100000000, long: 1), "");
_Static_assert(_Generic(0xffffffffffffffff, unsigned long: 1), "");
_Static_assert(_Generic(017777777777, int: 1) && _Generic(020000000000, unsigned: 1), "");
_Static_assert(010 == 8 && 0x10 == 16 && 0XfF == 255, "");

_Static_assert(_Generic(1.0, double: 1) && _Generic(1.0f, float: 1), "");
_Static_assert(_Generic(1.0L, long double: 1) && _Generic(1e3, double: 1), "");
_Static_assert(_Generic(0x1p4, double: 1) && (int)0x1.8p1 == 3 && (int)1e3 == 1000, "");
_Static_assert((int)(0.5 + 0.25) == 0 && 1.5 > 1, "");

_Static_assert(_Generic('a', int: 1) && 'a' == 97 && '\n' == 10 && '\0' == 0, "");
_Static_assert('\x41' == 65 && '\101' == 65 && '\'' == 39 && '\\' == 92, "");
_Static_assert('\xff' == -1 && '\377' == -1, "plain char is signed");
_Static_assert(L'x' == 120 && u'x' == 120 && U'\U0001F600' == 0x1F600, "");

_Static_assert(sizeof("abc") == 4 && sizeof("a" "bc") == 4 && sizeof("") == 1, "");
_Static_assert(sizeof("\x41\101\n") == 4 && sizeof("é") == 3, "");
_Static_assert(sizeof(L"ab") == 12 && sizeof(u"ab") == 6 && sizeof(U"ab") == 12, "");
_Static_assert(sizeof(L"é") == 8 && sizeof("ab" L"c") == 16, "");

const char *s = "tab\there \"quoted\" \x01";
const int *w = L"wide" L"";
unsigned long big = 18446744073709551615u;
double d = 0.1;
float f = 1e10f;
long double ld = -2.5L;
int neg = -2147483648;
