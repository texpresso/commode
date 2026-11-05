/* copies two lines, takes a checkpoint, copies two more, backtracks, and
   copies the rest */
#include <stdio.h>
#include <unistd.h>
#include "compartment.h"
#include "retcon_trail.h"
#include "retcon_io.h"

int main(void)
{
  struct timeval clock = { 1700000000, 0 };
  retcon_io_set_clock(&clock);
  retcon_checkpoint_t c0 = retcon_trail_checkpoint();
  start();
  step();
  step();
  retcon_checkpoint_t c = retcon_trail_checkpoint();
  unsigned long long files = retcon_io_hash();
  step();
  step();
  retcon_trail_backtrack(c);
  printf("backtracked: copied %d, same files %d\n", copied, retcon_io_hash() == files);
  printf("out.txt on disk: %d\n", access("out.txt", F_OK) == 0);
  while (step());
  finish();
  retcon_trail_release(c0);
  printf("released, out.txt on disk: %d\n", access("out.txt", F_OK) == 0);
  return 0;
}
