/* Memory pressure: a program writing and freeing blocks while a checkpoint
   is live makes the history grow; with a limit, the hook releases the
   checkpoints as the program allocates, and the footprint stays near it */
#include <stdio.h>
#include <string.h>
#include "retcon_trail.h"

void *retcon_trail_malloc(size_t n);
void retcon_trail_free(void *p);

void retcon_trail_register_all(void) {}

static int released;
static void on_pressure(void)
{
  released++;
  retcon_trail_release(0);
}

int main(int argc, char **argv)
{
  size_t limit = (size_t)8 << 20;
  if (argc > 1) retcon_trail_set_pressure(limit, on_pressure);
  /* data of the program, rewritten after each checkpoint (as the pages of
     a document): the trail logs it each time */
  enum { N = 256, SIZE = 4096 };
  char *data[N];
  for (int k = 0; k < N; k++) data[k] = retcon_trail_malloc(SIZE);
  size_t peak = 0;
  for (int i = 0; i < 64; i++) {
    retcon_trail_checkpoint();
    for (int k = 0; k < N; k++) {
      memset(retcon_trail_store(data[k], SIZE), i & 255, SIZE);
      retcon_trail_free(retcon_trail_malloc(64));   /* (the program allocates) */
    }
    size_t f = retcon_trail_footprint();
    if (f > peak) peak = f;
  }
  if (argc > 1)
    printf("with a limit: released %d, peak under twice the limit %d\n", released > 0, peak < 2 * limit);
  else
    printf("without: peak over twice the limit %d\n", peak > 2 * limit);
  return 0;
}
