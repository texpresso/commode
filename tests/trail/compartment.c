/* A compartment with state in globals, a static local and heap blocks */
#include <stdlib.h>
#include <string.h>
struct node { int value; unsigned marked : 1; struct node *next; };
struct node *list;
int total;
char name[16];
void tick(void);
/* primitives writing and reading a buffer, see trail.annot */
void fill(char *buf, unsigned long n, char c);
int peek(char *buf);

int count(void) { static int calls; return ++calls; }

void push(int v)
{
  struct node *n = malloc(sizeof *n);
  n->value = v;
  n->marked = 0;
  n->next = list;
  list = n;
  total += v;
}

void pop(void)
{
  struct node *n = list;
  if (!n) return;
  list = n->next;
  total -= n->value;
  free(n);
}

void mark(void) { for (struct node *n = list; n; n = n->next) n->marked = 1; }

void rename_to(const char *s) { strcpy(name, s); }

void blank(void) { fill(name, 5, '-'); total += peek(name); }

/* never returns: polls the stop flag */
void spin(void) { for (;;) { total++; tick(); } }
