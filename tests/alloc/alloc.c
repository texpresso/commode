/* The allocation of the runtime, as the compartment calls it: blocks freed
   while a checkpoint is live are reused, and the backtracks restore the
   free lists, so that a replay gets the same addresses, and the contents
   of the reused blocks */
#include <stdio.h>
#include <string.h>
#include "retcon_trail.h"

void *retcon_trail_malloc(size_t n);
void *retcon_trail_realloc(void *p, size_t n);
void retcon_trail_free(void *p);

void retcon_trail_register_all(void) {}

static char *kept;

/* allocate, write, free, allocate again: the blocks in [out], and the
   first one in out[4] */
static void run(char **out)
{
  char *b = retcon_trail_malloc(100);
  strcpy(retcon_trail_store(b, 6), "first");
  retcon_trail_free(kept);
  out[0] = retcon_trail_malloc(40);              /* reuses kept, same class */
  strcpy(retcon_trail_store(out[0], 7), "second");
  out[1] = retcon_trail_malloc(40);              /* the top */
  out[2] = retcon_trail_realloc(b, 110);         /* same class: in place */
  out[3] = retcon_trail_realloc(out[2], 1000);   /* another class */
  out[4] = b;
}

int main(void)
{
  char *before = retcon_trail_malloc(40);   /* before any checkpoint */
  retcon_checkpoint_t c0 = retcon_trail_checkpoint();
  kept = retcon_trail_malloc(48);
  strcpy(retcon_trail_store(kept, 5), "kept");
  retcon_checkpoint_t c = retcon_trail_checkpoint();
  unsigned long long h = retcon_trail_hash();
  char *first[5], *second[5];
  run(first);
  printf("reused the freed block: %d\n", first[0] == kept);
  printf("realloc in place: %d, moved: %d\n", first[2] == first[4], first[3] != first[2]);
  retcon_trail_backtrack(c);
  printf("backtracked: kept is \"%s\", same state %d\n", kept, retcon_trail_hash() == h);
  run(second);
  int same = 1;
  for (int k = 0; k < 5; k++) same &= first[k] == second[k];
  printf("replay at the same addresses: %d\n", same);
  retcon_trail_backtrack(c);
  printf("backtracked again: kept is \"%s\", same state %d\n", kept, retcon_trail_hash() == h);
  retcon_trail_release(c0);
  retcon_trail_free(kept);
  printf("settled: reused after: %d\n", retcon_trail_malloc(48) == kept);
  retcon_trail_free(before);
  return 0;
}
