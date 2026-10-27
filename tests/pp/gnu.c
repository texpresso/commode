#define eprintf(fmt, ...) fprintf(stderr, fmt, ## __VA_ARGS__)
eprintf("a");
eprintf("b %d", 1);
#define named(args...) f(args)
named(1, 2, 3);
#define opt(x, ...) g(x __VA_ARGS__)
opt(1);
int id1 = __COUNTER__, id2 = __COUNTER__;
_Pragma("omp parallel") after_pragma
const char *where = __FILE__; int line = __LINE__; int level = __INCLUDE_LEVEL__;
#define foo foo
#define bar baz bar
foo bar
#define self(x) self(x) x
self(1)
#define f(x) x f
f(1)(2)
#define EMPTY
#define LPAREN (
#define call(m) m LPAREN 3)
call(f)
