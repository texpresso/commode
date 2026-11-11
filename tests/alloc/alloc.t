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

A large block cut since the last checkpoint and freed gives its slabs
back, for blocks of any size of the compartment (9 slabs cut, not 12, of
which 2 are free again); a large block alive at the checkpoint keeps its
contents; the backtracks give the same slabs back, so that the replays get
the same addresses; a replay that differs gets blocks apart; with no
checkpoint live, the slabs are free for all.

  $ gcc -std=gnu11 -Wall -Werror -I $R large.c $R/retcon_trail.c -o large && ./large
  reused by other sizes: 1 1
  the old block not reused: 1
  slabs taken: 7
  backtracked: old kept 1, same state 1
  replay at the same addresses: 1
  after a checkpoint: reused 1, the same again 1
  diverging replay, blocks apart: 1
  settled: reused 1
