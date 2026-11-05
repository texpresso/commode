/* checkpoints dropped in the middle, at the end and at the start */
#include <stdio.h>
#include "compartment.h"
#include "retcon_trail.h"

int main(void)
{
  init();
  retcon_checkpoint_t c0 = retcon_trail_checkpoint();
  unsigned long long h0 = retcon_trail_hash();
  op(1);
  unsigned long long h1 = retcon_trail_hash();
  retcon_checkpoint_t c1 = retcon_trail_checkpoint();
  op(2);
  unsigned long long h2 = retcon_trail_hash();
  retcon_trail_checkpoint();
  op(3);
  size_t before = retcon_trail_length();
  retcon_trail_drop(c1);
  printf("dropped the second: fewer entries %d, depth %zu\n", retcon_trail_length() < before,
         retcon_trail_depth());
  retcon_trail_backtrack(1);
  printf("backtracked to the third: same %d\n", retcon_trail_hash() == h2);
  retcon_trail_backtrack(c0);
  printf("backtracked to the first: same %d\n", retcon_trail_hash() == h0);
  op(1);
  printf("replayed: same %d\n", retcon_trail_hash() == h1);
  retcon_trail_checkpoint();
  op(2);
  retcon_trail_checkpoint();
  op(3);
  retcon_trail_drop(2);
  retcon_trail_backtrack(1);
  printf("dropped the last, backtracked: same %d\n", retcon_trail_hash() == h1);
  op(2);
  retcon_trail_drop(0);
  retcon_trail_backtrack(0);
  printf("dropped the first, backtracked: same %d, depth %zu\n", retcon_trail_hash() == h1,
         retcon_trail_depth());
  op(2);
  printf("replayed: same %d\n", retcon_trail_hash() == h2);
  retcon_trail_release(0);
  return 0;
}
