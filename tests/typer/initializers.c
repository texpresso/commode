// Initializers: designators, brace elision, strings, unknown sizes.

struct point { int x, y; };
struct line { struct point from, to; };
union value { int i; double d; char bytes[8]; };

int scalars[] = { 1, 2, 3 };
int sparse[10] = { [2] = 2, [7] = 7, 8 };
int overridden[3] = { 1, 2, 3, [1] = 20 };
int grid[2][3] = { 1, 2, 3, 4 };
int grid_braced[][3] = { { 1 }, { 4, 5 } };
struct point origin = { 0 };
struct point designated = { .y = 1, .x = 2 };
struct line elided = { 1, 2, 3, 4 };
struct line mixed = { .to = { 5 }, .from.y = 6 };
struct line lines[] = { [1].to.x = 1, 2, { 3 } };
union value v1 = { 42 };
union value v2 = { .d = 1.5 };
union value v3 = { .bytes = "abc" };
char str[] = "hello";
char exact[5] = "hello";
char padded[8] = { "hi" };
char chars[] = { 'a', 'b' };
const char *strings[] = { "one", "two", 0 };
int scalar_braces = { 3 };
struct point *ptr = &origin;
int *elem_ptr = &grid[1][2];
long address_arith = 0;
int *offset = scalars + 1;
_Static_assert(sizeof(scalars) == 12 && sizeof(grid_braced) == 24, "");
_Static_assert(sizeof(lines) == 48 && sizeof(str) == 6 && sizeof(chars) == 2, "");

struct anonymous { int kind; union { int i; float f; }; } anon = { 1, { .f = 2 } };
struct anonymous anon2 = { .f = 2.5f };

void locals(int n) {
  struct point p = { n, n + 1 };
  struct point q = p;
  int vals[] = { n, n * 2 };
  struct point *cl = &(struct point){ .y = n };
  int *ints = (int[]){ 1, 2, 3 };
  char buf[16] = "";
  static int counter = 0;
}
