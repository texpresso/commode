/* The large blocks: freed, they give their slabs back, for blocks of any
   size of the compartment, whatever the checkpoints; the backtracks
   restore them, so that a replay gets the same addresses, and a large
   block alive at a checkpoint its contents, even if its slabs were cut
   again */
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include "retcon_trail.h"

void *retcon_trail_malloc(size_t n);
void retcon_trail_free(void *p);
size_t retcon_trail_footprint(void);

void retcon_trail_register_all(void) {}

static char *old;

static void fill(char *p, size_t n, int v) { memset(retcon_trail_store(p, n), v, n); }

static int filled(const char *p, size_t n, int v)
{
  for (size_t k = 0; k < n; k++)
    if (p[k] != (char)v) return 0;
  return 1;
}

/* a large block cut and freed, then blocks of other sizes: in [out] */
static void run(char **out)
{
  out[0] = retcon_trail_malloc(300000);
  fill(out[0], 300000, 1);
  retcon_trail_free(out[0]);
  out[1] = retcon_trail_malloc(70000);     /* another class, in its slabs */
  fill(out[1], 70000, 2);
  out[2] = retcon_trail_malloc(40);        /* a slab of a small class too */
  fill(out[2], 40, 3);
  retcon_trail_free(old);                  /* alive at the checkpoint: kept */
  out[3] = retcon_trail_malloc(200000);
  fill(out[3], 200000, 4);
}

static int inside(const char *p, const char *b, size_t n) { return p >= b && p < b + n; }

/* a large block freed and cut again, with a checkpoint between or not:
   the same blocks */
static retcon_checkpoint_t seq(char **o, int with_checkpoint)
{
  retcon_checkpoint_t d = 0;
  o[0] = retcon_trail_malloc(150000);
  fill(o[0], 150000, 1);
  if (with_checkpoint) d = retcon_trail_checkpoint();
  retcon_trail_free(o[0]);
  o[1] = retcon_trail_malloc(100000);
  fill(o[1], 100000, 2);
  o[2] = retcon_trail_malloc(3000);
  fill(o[2], 3000, 3);
  return d;
}

int main(void)
{
  retcon_checkpoint_t c0 = retcon_trail_checkpoint();
  old = retcon_trail_malloc(100000);
  fill(old, 100000, 9);
  retcon_checkpoint_t c = retcon_trail_checkpoint();
  unsigned long long h = retcon_trail_hash();
  size_t f = retcon_trail_footprint();
  char *first[4], *second[4];
  run(first);
  printf("reused by other sizes: %d %d\n", inside(first[1], first[0], 300000), inside(first[2], first[0], 300000));
  printf("the old block not reused: %d\n", !inside(first[3], old, 100000));
  /* 5 slabs, then 2 + 1 of them, and 4: 9, not 12, of which 2 are free
     again, and the 2 of the old block */
  printf("slabs taken: %zu\n", (retcon_trail_footprint() - f) >> 16);
  retcon_trail_backtrack(c);
  printf("backtracked: old kept %d, same state %d\n", filled(old, 100000, 9), retcon_trail_hash() == h);
  run(second);
  int same = 1;
  for (int k = 0; k < 4; k++) same &= first[k] == second[k];
  printf("replay at the same addresses: %d\n", same);

  /* a checkpoint with slabs free: a backtrack to it gives them again */
  retcon_trail_backtrack(c);
  char *a = retcon_trail_malloc(300000);
  retcon_trail_free(a);
  retcon_checkpoint_t c2 = retcon_trail_checkpoint();
  char *b = retcon_trail_malloc(150000);
  fill(b, 150000, 5);
  retcon_trail_backtrack(c2);
  char *b2 = retcon_trail_malloc(150000);
  printf("after a checkpoint: reused %d, the same again %d\n", b == a, b2 == b);

  /* the block alive at the checkpoint, freed: its slabs cut again for
     another size, and its contents back after a backtrack */
  retcon_trail_backtrack(c);
  retcon_trail_free(old);
  char *o2 = retcon_trail_malloc(70000);
  fill(o2, 70000, 7);
  printf("old block reused: %d\n", o2 == old);
  retcon_trail_backtrack(c);
  printf("backtracked: old kept %d, same state %d\n", filled(old, 100000, 9), retcon_trail_hash() == h);
  retcon_trail_free(old);
  printf("freed again, the same block: %d\n", retcon_trail_malloc(70000) == o2);

  /* the block alive at the checkpoint, written, freed and back with a
     backtrack: its words logged again when written */
  retcon_trail_backtrack(c);
  fill(old, 100, 5);
  retcon_trail_free(old);
  retcon_trail_backtrack(c);
  fill(old, 100, 6);
  retcon_trail_backtrack(c);
  printf("written after a backtrack, logged: %d\n", filled(old, 100000, 9));

  /* the blocks do not depend on the checkpoints */
  retcon_trail_backtrack(c);
  char *p[3], *q[3];
  seq(p, 0);
  retcon_trail_backtrack(c);
  retcon_checkpoint_t d = seq(q, 1);
  printf("with a checkpoint between: the same blocks %d\n", p[0] == q[0] && p[1] == q[1] && p[2] == q[2]);
  retcon_trail_backtrack(d);
  printf("backtracked: its block kept %d\n", filled(q[0], 150000, 1));
  retcon_trail_free(q[0]);
  printf("replay at the same addresses: %d\n", retcon_trail_malloc(100000) == q[1] && retcon_trail_malloc(3000) == q[2]);

  /* a replay that differs: no block overlaps another */
  retcon_trail_backtrack(c);
  char *x = retcon_trail_malloc(300000), *y;
  retcon_trail_free(x);
  char *z[8];
  for (int k = 0; k < 8; k++) {
    z[k] = retcon_trail_malloc(20000 + 30000 * k);
    fill(z[k], 20000 + 30000 * k, 10 + k);
  }
  y = retcon_trail_malloc(1000);
  fill(y, 1000, 30);
  int apart = filled(old, 100000, 9) && filled(y, 1000, 30);
  for (int k = 0; k < 8; k++) apart &= filled(z[k], 20000 + 30000 * k, 10 + k);
  printf("diverging replay, blocks apart: %d\n", apart);

  /* no checkpoint live: the slabs free for all */
  retcon_trail_release(c0);
  for (int k = 0; k < 8; k++) retcon_trail_free(z[k]);
  /* (below the last block cut at the top) */
  printf("settled: reused %d\n", (char *)retcon_trail_malloc(300000) < z[7]);
  return 0;
}
