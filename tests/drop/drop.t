A checkpoint dropped alone: its trail entries merge into those of the one
before it, without those for words already logged there nor for blocks
allocated since, and the backtracks to the others still restore their
states.

  $ commode boundary -cc-system-dirs gcc -entry init -entry op -report report.txt -header prims.h -defaults prims.c -interface compartment.h -trail entries.c -out-dir out compartment.c
  $ R=../../runtime
  $ for f in out/compartment.c entries.c prims.c $R/retcon_trail.c driver.c; do gcc -std=gnu11 -Wall -Werror -fno-stack-protector -I $R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc compartment.o entries.o prims.o retcon_trail.o driver.o -o run && ./run
  dropped the second: fewer entries 1, depth 2
  backtracked to the third: same 1
  backtracked to the first: same 1
  replayed: same 1
  dropped the last, backtracked: same 1
  dropped the first, backtracked: same 1, depth 1
  replayed: same 1
