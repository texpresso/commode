/* copies two lines, takes a checkpoint, copies two more, backtracks, and
   copies the rest */
#include <stdio.h>
#include <unistd.h>
#include "kernel.h"
#include "kernel_trail.h"
#include "kernel_io.h"

int main(void)
{
  struct timeval clock = { 1700000000, 0 };
  kernel_io_set_clock(&clock);
  kernel_checkpoint_t c0 = kernel_trail_checkpoint();
  start();
  step();
  step();
  kernel_checkpoint_t c = kernel_trail_checkpoint();
  unsigned long long files = kernel_io_hash();
  step();
  step();
  kernel_trail_backtrack(c);
  printf("backtracked: copied %d, same files %d\n", copied, kernel_io_hash() == files);
  printf("out.txt on disk: %d\n", access("out.txt", F_OK) == 0);
  while (step());
  finish();
  kernel_trail_release(c0);
  printf("released, out.txt on disk: %d\n", access("out.txt", F_OK) == 0);
  return 0;
}
