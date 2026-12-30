The state of a thread is in volatile blocks: the stores into the
structures annotated untracked are not instrumented, and the runtime copies
the blocks registered by retcon_trail_volatile at each checkpoint, writing
them back when it backtracks. The heap is logged as usual.

  $ commode boundary -cc-system-dirs gcc -entry init -entry push -entry call -entry ret -entry put -entry state -entry fill -entry top -entry size -entry poke -report report.txt -header prims.h -defaults prims.c -interface compartment.h -trail entries.c -annotations volatile.annot -out-dir out compartment.c
  $ sed -n '/^void retcon_body_push(/,/^}/p; /^void retcon_body_put(/,/^}/p' out/compartment.c
  void retcon_body_push(long v)
  {
    if (th->top == th->size)
    {
      struct slot *s = retcon_trail_malloc(2 * th->size * 8UL);
      retcon_trail_volatile(s);
      for (int i = 0; i < th->top; i++)
        s[i] = th->stack[i];
      retcon_trail_free(th->stack);
      th->stack = s;
      th->size *= 2;
    }
    th->stack[th->top++].v = v;
  }
  void retcon_body_put(int i, long v)
  {
    *(long *)retcon_trail_log((void *)&heap[i], 8UL) = v;
  }
  $ R=../../runtime
  $ for f in out/compartment.c entries.c prims.c $R/retcon_trail.c driver.c; do gcc -std=gnu11 -Wall -Werror -fno-stack-protector -I $R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc compartment.o entries.o prims.o retcon_trail.o driver.o -o run && ./run
  after the run: changed 1, 4 words logged
  backtracked to the second: same 1
  backtracked to the first: same 1, same state 1
  replayed: same 1
  large stack, backtracked: same 1
  then backtracked again: same 1, top 1
