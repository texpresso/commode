// Name resolution: shadowing, tags, enum constants, linkage.

typedef int T;
int x = 1;
struct S { int a; };
enum color { RED, GREEN = 5, BLUE } c = BLUE;
enum { NEG = -1, POS = 1 };
_Static_assert(GREEN == 5 && BLUE == 6 && NEG < 0, "");
_Static_assert(_Generic(c, enum color: 1), "");

extern int later;
int later = 2;
int later;
int tentative[];
int tentative[4];
static int internal;
int f(int);
int f(int x) { return x; }

void shadowing(void) {
  T t = x;
  int x = 2;
  {
    double x = 3;
    T T = 1;
    t = T + (int)x;
  }
  struct S { double d; } inner = { x };
  struct S *ip = &inner;
  ip->d = 1;
  {
    struct S;           // new incomplete type, hides the outer one
    struct S *opaque = 0;
    struct S { char ch; } done;
    opaque = &done;
  }
  enum color { RED2 = RED + 10 } shade = RED2;
  extern int later;
  later = shade;
}

void tag_forward(void) {
  struct list *head;
  struct list { int v; struct list *next; } node = { 1, 0 };
  head = &node;
  head->next = head;
}
