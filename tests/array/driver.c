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
  /* above the top at the checkpoint, the stores into the stack are not
     logged; below it, they are */
  for (int i = 0; i < 4; i++) push('a' + i);
  kernel_checkpoint_t c2 = kernel_trail_checkpoint();
  h = kernel_trail_hash();
  s = pool_sum();
  size_t before = kernel_trail_length();
  for (int i = 0; i < 8; i++) push('e' + i);
  printf("pushed 8: %zu entries\n", kernel_trail_length() - before);
  pop(10);
  push('x');
  push('y');
  printf("popped 10, pushed 2: %zu entries\n", kernel_trail_length() - before);
  kernel_trail_backtrack(c2);
  printf("backtracked: pool %ld (was %ld), same state %d\n", pool_sum(), s, kernel_trail_hash() == h);
  push('z');
  printf("pushed 1: %zu entries\n", kernel_trail_length() - before);
  kernel_trail_backtrack(c0);
  printf("at the start: cells %s\n", cells ? "allocated" : "NULL");
  drop(3);
  printf("releasing\n");
  kernel_trail_release(c0);
  return 0;
}
