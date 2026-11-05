/* the outside: runs job in steps, checkpoints while it is suspended */
#include <stdio.h>
#include "compartment.h"
#include "retcon_trail.h"

static void show(const char *when, int r)
{
  printf("%s: %d, out", when, r);
  for (int k = 0; k < nout; k++) printf(" %d", out[k]);
  printf("\n");
}

int main(void)
{
  retcon_trail_set_step_limit(2);
  int steps = 0, r = job(10);
  retcon_checkpoint_t c = 0;
  unsigned long long h = 0;
  while (retcon_trail_is_suspended()) {
    if (++steps == 3) {
      c = retcon_trail_checkpoint();
      h = retcon_trail_hash();
      show("checkpoint", r);
    }
    r = job(0);
  }
  show("done", r);
  printf("%d suspensions\n", steps);
  retcon_trail_backtrack(c);
  printf("backtracked: suspended %d, same state %d\n",
         retcon_trail_is_suspended(), retcon_trail_hash() == h);
  while (retcon_trail_is_suspended())
    r = job(0);
  show("done again", r);
  return 0;
}
