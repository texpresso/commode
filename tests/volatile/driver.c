/* checkpoints, stores into the thread and the heap, backtracks */
#include <stdio.h>
#include "compartment.h"
#include "retcon_trail.h"

static void run(void)
{
  push(2);
  push(3);
  call(20);
  push(4);   /* the stack grows */
  put(0, 5);
  call(30);
  ret();
}

int main(void)
{
  init();
  push(1);
  call(10);
  retcon_checkpoint_t c = retcon_trail_checkpoint();
  long s = state();
  unsigned long long h = retcon_trail_hash();
  run();
  printf("after the run: changed %d, %zu words logged\n", state() != s, retcon_trail_logged());
  long s2 = state();
  retcon_checkpoint_t c2 = retcon_trail_checkpoint();
  ret();
  ret();
  push(6);
  put(1, 7);
  retcon_trail_backtrack(c2);
  printf("backtracked to the second: same %d\n", state() == s2);
  retcon_trail_backtrack(c);
  printf("backtracked to the first: same %d, same state %d\n", state() == s, retcon_trail_hash() == h);
  run();
  printf("replayed: same %d\n", state() == s2);
  retcon_trail_release(c);
  return 0;
}
