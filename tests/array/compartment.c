/* A compartment with array variables (see array.annot): cells of 4 bytes,
   words of 8 bytes as TeX's memory words, pairs of 16 bytes */
#include <stdlib.h>
typedef union { struct { int lh, rh; } hh; double d; } word;
struct pair { long a, b; };
/* a primitive releasing an object of the outside, deferred */
void release(int id, const char *what);
int *cells;
word *words;
struct pair *pairs;
int ncells;
/* the element set last, dead between the calls (transient) */
int last;
/* a stack of characters */
short *pool;
int pool_ptr;

void init(int n)
{
  ncells = n;
  cells = calloc(n, sizeof *cells);
  words = calloc(n, sizeof *words);
  pairs = calloc(n, sizeof *pairs);
  pool = calloc(64, sizeof *pool);
}

void push(int c) { pool[pool_ptr++] = c; }
void pop(int n) { pool_ptr -= n; }

long pool_sum(void)
{
  long s = 0;
  for (int i = 0; i < pool_ptr; i++) s = 31 * s + pool[i];
  return s;
}

void set(int i, int v)
{
  last = i;
  cells[last] = v;
  words[i].hh.rh = v;
  words[i].hh.lh += 1;
  pairs[i].b = v;
  pairs[i].a++;
}

void set_cell(int i, int v) { cells[i] = v; }

/* moves the cells */
void grow(void)
{
  ncells *= 2;
  cells = realloc(cells, ncells * sizeof *cells);
  for (int i = ncells / 2; i < ncells; i++) cells[i] = -i;
}

long sum(void)
{
  long s = 0;
  for (int i = 0; i < ncells; i++) s += cells[i];
  for (int i = 0; i < ncells && i < 8; i++) s += words[i].hh.rh + words[i].hh.lh + pairs[i].a + pairs[i].b;
  return s;
}

void drop(int id) { release(id, "object"); }
