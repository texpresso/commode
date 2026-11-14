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

  /* A large stack (beyond SLAB / 4) grown again after a checkpoint: its
     old block freed, its slab cut again by small blocks; undone, the old
     stack is volatile again, whole, before its slab is given back */
  while (size() < 4096) push(1);
  retcon_checkpoint_t c3 = retcon_trail_checkpoint();
  long s3 = state();
  while (size() < 8192) push(2);
  fill(2000);
  retcon_trail_backtrack(c3);
  printf("large stack, backtracked: same %d\n", state() == s3);
  /* its words past the first ones are still copied with the checkpoints */
  retcon_checkpoint_t c4 = retcon_trail_checkpoint();
  for (int i = 0; i < 100; i++) poke(2000 - i, 9);
  retcon_trail_backtrack(c4);
  printf("then backtracked again: same %d, top %ld\n", state() == s3, top());
  retcon_trail_release(c3);
  return 0;
}
