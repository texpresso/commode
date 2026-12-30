cells, words and pairs are array variables: a store into one of their
elements logs the whole element, once per checkpoint, and checks inline
the stamp of the element. ncells is a snapshot variable: it is copied at
each checkpoint, and its stores are not instrumented. last is transient:
its stores are not instrumented either, and it is neither restored nor
hashed. The calls of release
are deferred while a checkpoint is live.

  $ commode boundary -cc-system-dirs gcc -entry init -entry set -entry set_cell -entry grow -entry drop -entry push -entry pop -entry pool_sum -entry sum -entry cells -entry last -report report.txt -header prims.h -defaults prims.c -interface compartment.h -trail entries.c -annotations array.annot -out-dir out compartment.c
  $ sed -n '/^void retcon_body_set(/,/^}/p' out/compartment.c
  void retcon_body_set(int i, int v)
  {
    last = i;
    *(int *)retcon_trail_log_elt((void *)&cells[last], 4UL, (void *)retcon_trail_array__cells, 4UL) = v;
    *(int *)retcon_trail_log_elt((void *)&words[i].hh.rh, 4UL, (void *)retcon_trail_array__words, 8UL) = v;
    *(int *)retcon_trail_log_elt((void *)&words[i].hh.lh, 4UL, (void *)retcon_trail_array__words, 8UL) += 1;
    *(long *)retcon_trail_log_elt((void *)&pairs[i].b, 8UL, (void *)retcon_trail_array__pairs, 16UL) = v;
    (*(long *)retcon_trail_log_elt((void *)&pairs[i].a, 8UL, (void *)retcon_trail_array__pairs, 16UL))++;
  }
  $ grep -n 'ncells \*= 2\|last = i\|region_snapshot(\|region_transient(\|trail_stack(' out/compartment.c
  89:extern void retcon_trail_region_snapshot(void *, unsigned long);
  90:extern void retcon_trail_region_transient(void *, unsigned long);
  91:extern void retcon_trail_stack(void *, void *, void *, unsigned long, unsigned long);
  525:  last = i;
  538:  ncells *= 2;
  566:  retcon_trail_region_snapshot((void *)&ncells, 4UL);
  567:  retcon_trail_region_snapshot((void *)&pool_ptr, 4UL);
  568:  retcon_trail_region_transient((void *)&last, 4UL);
  569:  retcon_trail_stack((void *)retcon_trail_array__pool, (void *)&pool, (void *)&pool_ptr, 4UL, 2UL);
  $ sed -n '/^void retcon_body_drop(/,/^}/p; /^static void retcon_trail_thunk__release(.*a0/,/^}/p' out/compartment.c
  void retcon_body_drop(int id)
  {
    retcon_trail_defer(retcon_trail_thunk__release, (unsigned long)id, (unsigned long)"object", 0UL, 0UL);
  }
  static void retcon_trail_thunk__release(unsigned long a0, unsigned long a1, unsigned long a2, unsigned long a3)
  {
    prim_release((int)a0, (const char *)a1);
  }

Before the checkpoint c1, the blocks are new: only the allocations and
the variables are logged. After it, set(2) twice and set(3) log each
element they touch once, by words of 8 bytes: the cells 2 and 3 share a
word, the words take one each, the pairs two. grow moves the cells, so
their cache is refreshed; backtracking restores the state. drop(0) runs
release at once, no checkpoint being live; drop(1) is cancelled by the
backtrack to c1, drop(2) by the one to c0; drop(3) runs when c0 is
released. pool is a stack whose elements are dead from pool_ptr: the
pushes above its top at the checkpoint c2 are not logged, those below it,
after a pop, are; the hash skips the dead elements, which the backtrack
leaves as they are.

  $ R=../../runtime
  $ for f in out/compartment.c entries.c prims.c $R/retcon_trail.c driver.c; do gcc -std=gnu11 -Wall -Werror -fno-stack-protector -I $R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc compartment.o entries.o prims.o retcon_trail.o driver.o -o run && ./run
  released object 0
  fresh blocks: sum 32, 4 entries
  after stores: sum 191, 8 entries
  after grow: sum 198
  backtracked: sum 32 (was 32), same state 1, last 3
  dropped 1
  again: sum 159
  pushed 8: 0 entries
  popped 10, pushed 2: 1 entries
  backtracked: pool 2987074 (was 2987074), same state 1
  pushed 1: 0 entries
  at the start: cells NULL
  releasing
  released object 3
