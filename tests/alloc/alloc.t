The allocation of the runtime: a block freed while a checkpoint is live
is reused by the next allocation of its size class; the backtracks
restore the free lists and the contents of the reused blocks, and the
replays get the same addresses.

  $ R=../../runtime
  $ gcc -std=gnu11 -Wall -Werror -I $R alloc.c $R/retcon_trail.c -o run && ./run
  reused the freed block: 1
  realloc in place: 1, moved: 1
  backtracked: kept is "kept", same state 1
  replay at the same addresses: 1
  backtracked again: kept is "kept", same state 1
  settled: reused after: 1
