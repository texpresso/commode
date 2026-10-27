// Declarators, typedefs and the printing of types.

int *p, **pp, a[3], *ap[4], (*pa)[5];
int (*fp)(int, char *);
int (*fps[2])(void);
void (*signal_like(int sig, void (*handler)(int)))(int);
char *(*(*complex)[3])(double);
const int *pci;
int *const cpi = 0;
const volatile int *const *cvp;
int *restrict rp;
_Atomic int ai;
_Atomic(int *) aip;
int matrix[2][3];
int old_style();
int prototyped(void);
int variadic(const char *fmt, ...);
int array_param(int a[], int b[static 4], int n, int vla[n], int (*m)[*]);
int function_param(int f(int));

typedef int myint;
typedef myint *myint_ptr;
typedef int fn_t(int);
typedef fn_t *fn_ptr;
typedef int arr3[3];
typedef const myint cint;
myint_ptr q;
fn_ptr fq;
fn_t declared_via_typedef;
arr3 table[2];
cint constant = 1;
unsigned long size(arr3 *x) { return sizeof(*x) + sizeof(table); }

_Static_assert(_Generic(&matrix, int (*)[2][3]: 1), "");
_Static_assert(_Generic(matrix[0], int *: 1), "");
_Static_assert(_Generic(&fps[0], int (**)(void): 1), "");
_Static_assert(_Generic(signal_like, void (*(*)(int, void (*)(int)))(int): 1), "");
_Static_assert(sizeof(table) == 24 && sizeof(table[1]) == 12, "");
