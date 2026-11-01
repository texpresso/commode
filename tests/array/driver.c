/* checkpoints, stores through the array variables, backtracks */
#include <stdio.h>
#include "kernel.h"
#include "kernel_trail.h"

void release(int id, const char *what) { printf("released %s %d\n", what, id); }

int main(void)
{
  drop(0);
  kernel_checkpoint_t c0 = kernel_trail_checkpoint();
  init(8);
  set(1, 10);
  printf("fresh blocks: sum %ld, %zu entries\n", sum(), kernel_trail_length());
  kernel_checkpoint_t c1 = kernel_trail_checkpoint();
  unsigned long long h = kernel_trail_hash();
  long s = sum();
  set(2, 20);
  set(2, 21);
  set(3, 30);
  printf("after stores: sum %ld, %zu entries\n", sum(), kernel_trail_length());
  grow();
  set_cell(9, 90);
  printf("after grow: sum %ld\n", sum());
  kernel_trail_backtrack(c1);
  printf("backtracked: sum %ld (was %ld), same state %d, last %d\n", sum(), s,
         kernel_trail_hash() == h, last);
  drop(1);
  printf("dropped 1\n");
  kernel_trail_backtrack(c1);
  drop(2);
  set(4, 40);
  set(4, 41);
  printf("again: sum %ld\n", sum());
  kernel_trail_backtrack(c0);
  printf("at the start: cells %s\n", cells ? "allocated" : "NULL");
  drop(3);
  printf("releasing\n");
  kernel_trail_release(c0);
  return 0;
}
