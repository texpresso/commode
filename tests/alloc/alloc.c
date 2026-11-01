/* The allocation of the runtime, as the kernel calls it: blocks freed
   while a checkpoint is live are reused, and the backtracks restore the
   free lists, so that a replay gets the same addresses, and the contents
   of the reused blocks */
#include <stdio.h>
#include <string.h>
#include "kernel_trail.h"

void *kernel_trail_malloc(size_t n);
void *kernel_trail_realloc(void *p, size_t n);
void kernel_trail_free(void *p);

void kernel_trail_register_all(void) {}

static char *kept;

/* allocate, write, free, allocate again: the blocks in [out], and the
   first one in out[4] */
static void run(char **out)
{
  char *b = kernel_trail_malloc(100);
  strcpy(kernel_trail_store(b, 6), "first");
  kernel_trail_free(kept);
  out[0] = kernel_trail_malloc(40);              /* reuses kept, same class */
  strcpy(kernel_trail_store(out[0], 7), "second");
  out[1] = kernel_trail_malloc(40);              /* the top */
  out[2] = kernel_trail_realloc(b, 110);         /* same class: in place */
  out[3] = kernel_trail_realloc(out[2], 1000);   /* another class */
  out[4] = b;
}

int main(void)
{
  char *before = kernel_trail_malloc(40);   /* the C library */
  kernel_checkpoint_t c0 = kernel_trail_checkpoint();
  kept = kernel_trail_malloc(48);           /* the arena */
  strcpy(kernel_trail_store(kept, 5), "kept");
  kernel_checkpoint_t c = kernel_trail_checkpoint();
  unsigned long long h = kernel_trail_hash();
  char *first[5], *second[5];
  run(first);
  printf("reused the freed block: %d\n", first[0] == kept);
  printf("realloc in place: %d, moved: %d\n", first[2] == first[4], first[3] != first[2]);
  kernel_trail_backtrack(c);
  printf("backtracked: kept is \"%s\", same state %d\n", kept, kernel_trail_hash() == h);
  run(second);
  int same = 1;
  for (int k = 0; k < 5; k++) same &= first[k] == second[k];
  printf("replay at the same addresses: %d\n", same);
  kernel_trail_backtrack(c);
  printf("backtracked again: kept is \"%s\", same state %d\n", kept, kernel_trail_hash() == h);
  kernel_trail_release(c0);
  kernel_trail_free(kept);
  printf("settled: reused after: %d\n", kernel_trail_malloc(48) == kept);
  kernel_trail_free(before);
  return 0;
}
