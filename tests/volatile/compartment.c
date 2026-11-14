/* The state of a thread of an interpreter: its structure, its frames and
   its stack are volatile blocks, whose stores are not instrumented
   (annotation [untracked]); the heap is logged as usual */
#include <stdlib.h>

void retcon_trail_volatile(void *p);

struct slot { long v; };
struct frame { struct frame *prev; long pc; };
struct thread { struct slot *stack; int top, size; struct frame *frame; };

static struct thread *th;
static long *heap;

void init(void)
{
  th = malloc(sizeof *th);
  retcon_trail_volatile(th);
  th->size = 4;
  th->stack = malloc(th->size * sizeof *th->stack);
  retcon_trail_volatile(th->stack);
  th->top = 0;
  th->frame = NULL;
  heap = calloc(4, sizeof *heap);
}

void push(long v)
{
  if (th->top == th->size) {
    struct slot *s = malloc(2 * th->size * sizeof *s);
    retcon_trail_volatile(s);
    for (int i = 0; i < th->top; i++) s[i] = th->stack[i];
    free(th->stack);
    th->stack = s;
    th->size *= 2;
  }
  th->stack[th->top++].v = v;
}

void call(long pc)
{
  struct frame *f = malloc(sizeof *f);
  retcon_trail_volatile(f);
  f->prev = th->frame;
  f->pc = pc;
  th->frame = f;
}

void ret(void)
{
  struct frame *f = th->frame;
  th->frame = f->prev;
  free(f);
}

void put(int i, long v)
{
  heap[i] = v;
}

/* the state, as a number */
long state(void)
{
  long s = th->top * 1000 + th->size * 100000;
  for (int i = 0; i < th->top; i++) s += th->stack[i].v * (i + 1);
  for (struct frame *f = th->frame; f; f = f->prev) s = s * 7 + f->pc;
  for (int i = 0; i < 4; i++) s = s * 3 + heap[i];
  return s;
}

/* small blocks of the heap, kept: they cut slabs again */
void fill(int n)
{
  for (int i = 0; i < n; i++) {
    long *p = malloc(64);
    p[0] = i;
    heap[3] += p[0] & 1;
  }
}

/* the value at the top of the stack (0 if empty) */
long top(void)
{
  return th->top ? th->stack[th->top - 1].v : 0;
}

int size(void)
{
  return th->size;
}

/* a store into the stack (not logged: the stack is volatile) */
void poke(int i, long v)
{
  th->stack[i].v = v;
}
