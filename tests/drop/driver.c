/* checkpoints dropped in the middle, at the end and at the start */
#include <stdio.h>
#include "kernel.h"
#include "kernel_trail.h"

int main(void)
{
  init();
  kernel_checkpoint_t c0 = kernel_trail_checkpoint();
  unsigned long long h0 = kernel_trail_hash();
  op(1);
  unsigned long long h1 = kernel_trail_hash();
  kernel_checkpoint_t c1 = kernel_trail_checkpoint();
  op(2);
  unsigned long long h2 = kernel_trail_hash();
  kernel_trail_checkpoint();
  op(3);
  size_t before = kernel_trail_length();
  kernel_trail_drop(c1);
  printf("dropped the second: fewer entries %d, depth %zu\n", kernel_trail_length() < before,
         kernel_trail_depth());
  kernel_trail_backtrack(1);
  printf("backtracked to the third: same %d\n", kernel_trail_hash() == h2);
  kernel_trail_backtrack(c0);
  printf("backtracked to the first: same %d\n", kernel_trail_hash() == h0);
  op(1);
  printf("replayed: same %d\n", kernel_trail_hash() == h1);
  kernel_trail_checkpoint();
  op(2);
  kernel_trail_checkpoint();
  op(3);
  kernel_trail_drop(2);
  kernel_trail_backtrack(1);
  printf("dropped the last, backtracked: same %d\n", kernel_trail_hash() == h1);
  op(2);
  kernel_trail_drop(0);
  kernel_trail_backtrack(0);
  printf("dropped the first, backtracked: same %d, depth %zu\n", kernel_trail_hash() == h1,
         kernel_trail_depth());
  op(2);
  printf("replayed: same %d\n", kernel_trail_hash() == h2);
  kernel_trail_release(0);
  return 0;
}
