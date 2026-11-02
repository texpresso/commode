/* checkpoints, stores into the thread and the heap, backtracks */
#include <stdio.h>
#include "kernel.h"
#include "kernel_trail.h"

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
  kernel_checkpoint_t c = kernel_trail_checkpoint();
  long s = state();
  unsigned long long h = kernel_trail_hash();
  run();
  printf("after the run: changed %d, %zu words logged\n", state() != s, kernel_trail_logged());
  long s2 = state();
  kernel_checkpoint_t c2 = kernel_trail_checkpoint();
  ret();
  ret();
  push(6);
  put(1, 7);
  kernel_trail_backtrack(c2);
  printf("backtracked to the second: same %d\n", state() == s2);
  kernel_trail_backtrack(c);
  printf("backtracked to the first: same %d, same state %d\n", state() == s, kernel_trail_hash() == h);
  run();
  printf("replayed: same %d\n", state() == s2);
  kernel_trail_release(c);
  return 0;
}
