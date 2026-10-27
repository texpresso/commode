// Constructs that are accepted with a warning, as GCC does with -fpermissive.

int implicit(void) { return later_defined(1); }
void int_to_pointer(int i) { int *p = i; }
void pointer_to_int(int *p) { int i = p; }
void incompatible_pointers(int *p) { double *d = p; }
void discard_const(const int *cp) { int *p = cp; }
void compare_pointer_int(int *p) { (void)(p < 1); }
void distinct_pointers(int *p, char *c) { (void)(p == c); }
int no_return_value(void) { return; }
void excess(void) { int a[2] = { 1, 2, 3 }; }
void multichar(void) { int c = 'ab'; }
void too_long(void) { char s[2] = "abc"; }
void unsigned_constant(void) { unsigned long u = 18446744073709551615; }
void cond_mismatch(int i, int *p, char *c) { (void)(i ? p : c); }
void sizeof_function(void) { (void)sizeof(int (int)); }
int; 
