/* Runtime of the trail: a compartment transformed by `commode boundary -trail` logs its
   mutations here, so that they can be reverted.

   Checkpoints are taken and backtracked to only when no compartment function
   is running. A running compartment call can be interrupted: it then returns
   early, from its entry point, leaving the state of the compartment
   inconsistent until the next backtrack. */

#ifndef RETCON_TRAIL_H
#define RETCON_TRAIL_H

#include <stddef.h>
#include <stdio.h>

/* For the outside of the compartment */

typedef size_t retcon_checkpoint_t;

/* Take a checkpoint of the state of the compartment */
retcon_checkpoint_t retcon_trail_checkpoint(void);

/* Revert the state of the compartment to checkpoint [c], which stays valid; the
   checkpoints taken after it are released */
void retcon_trail_backtrack(retcon_checkpoint_t c);

/* Release checkpoint [c] and the ones taken after it */
void retcon_trail_release(retcon_checkpoint_t c);

/* Drop checkpoint [c] alone: a backtrack to the one before it undoes what
   followed [c] too. Its trail entries are merged into those of the one
   before, without the entries that it no longer needs. The checkpoints
   after it are renumbered: [c + 1] becomes [c] */
void retcon_trail_drop(retcon_checkpoint_t c);

/* Called when the trail drops checkpoints itself, to take a new one: the
   live checkpoints are limited by the generations of its stamps (see
   RETCON_TRAIL_GEN_BITS), and older ones are then packed, dropped as by
   retcon_trail_drop, once for each, in order (the first is kept) */
void retcon_trail_on_drop(void (*f)(retcon_checkpoint_t c));

/* Number of live checkpoints */
size_t retcon_trail_depth(void);

/* Ask the running compartment call to stop: it returns at its next poll. Can
   be called from a primitive, a signal handler or another thread. */
void retcon_trail_request_stop(void);

/* Whether the last compartment call was interrupted */
int retcon_trail_interrupted(void);

/* End the running compartment call, which returns from its entry point as when
   interrupted: for the calls of exit in the compartment, by its primitive.
   Exits with [status] when no compartment call is running. */
_Noreturn void retcon_trail_exit(int status);
/* Whether the last compartment call ended by retcon_trail_exit, and its status */
int retcon_trail_exited(int *status);

/* Resumption (commode boundary -resume FUNC:LABEL): the compartment yields at LABEL,
   its entry point returns with the compartment suspended; calling the entry
   point again, with any arguments, resumes it. A checkpoint taken while
   the compartment is suspended restores the suspension. */

/* Yield every [n] passes at the resume point (0: never) */
void retcon_trail_set_step_limit(long n);
/* Yield at the next pass; from a primitive or another thread */
void retcon_trail_request_yield(void);
/* Whether the compartment is suspended at its resume point */
int retcon_trail_is_suspended(void);

/* The stack the compartment runs on, a stack of the driver (as that of a
   coroutine, where a primitive can wait), for the fast path of its stores:
   by default, around the C stack at the first allocation */
void retcon_trail_set_stack(void *lo, size_t size);

/* The state of the outside of the compartment that depends on it, such as its
   files, is saved with each checkpoint and restored by the backtracks to
   it: [save] returns the saved state, given to [restore] and [release];
   [settled] is called when no checkpoint is live anymore */
struct retcon_trail_outside {
  void *(*save)(void);
  void (*restore)(void *saved);
  void (*release)(void *saved);
  void (*settled)(void);
};
/* Attach an outside, before the first checkpoint; [o] is not copied.
   Several can be attached (up to 4, each once): their states are saved
   and restored in the order of attachment */
void retcon_trail_attach(const struct retcon_trail_outside *o);

/* A hash of the memory of the compartment, to check backtracking */
unsigned long long retcon_trail_hash(void);
/* The regions of the compartment, then the live blocks of the arena, one per
   line: serial (for a block, 2^63 plus its offset in the arena), address,
   length and a hash of the contents */
void retcon_trail_dump(FILE *out);

/* The memory of the runtime: the arena, its maps, the trail, the
   snapshots */
void retcon_trail_stats(FILE *out);
/* Statistics: entries in the trail, and words logged since the start */
size_t retcon_trail_length(void);
/* The memory in use: the arena (the blocks of the compartment, with the
   history kept for backtracks; with RETCON_TRAIL_HEAP, those of the
   outside, the trail among them), and the trail otherwise. Releasing the
   checkpoints gives back the history. */
size_t retcon_trail_footprint(void);

/* What the memory holds: the arena up to its top, its footprint, the
   blocks freed kept for their size class (counted in the footprint), the
   history (the trail and the spill; with RETCON_TRAIL_HEAP, in the arena),
   the checkpoints live */
struct retcon_trail_memory { size_t arena, footprint, free_listed, history, depth; };
void retcon_trail_memory(struct retcon_trail_memory *s);
/* Under memory pressure: [fn] called when, a checkpoint live, the footprint
   passes [bytes] as the program allocates (0, NULL: never), outside the
   operations of the trail; it may release the checkpoints (the history),
   which makes what was freed since usable again */
void retcon_trail_set_pressure(size_t bytes, void (*fn)(void));
size_t retcon_trail_logged(void);
/* The history: the trail and the bytes it logged, what dropping
   checkpoints can shrink (a driver weighs its snapshots with it) */
size_t retcon_trail_history(void);

/* For the transformed compartment */

void *retcon_trail_store(void *p, size_t n);
/* Log the string at [p], with its terminating zero */
void *retcon_trail_store_string(void *p);
void *retcon_trail_store_in(void *p, size_t n, void *var, size_t size, unsigned *stamps);
void retcon_trail_region(void *p, size_t n);
void retcon_trail_region_stamped(void *p, size_t n, unsigned *stamps);
/* A variable copied at each checkpoint, whose stores are not logged */
void retcon_trail_region_snapshot(void *p, size_t n);
/* A variable whose value is dead between the compartment calls: its stores are
   not logged, and it is neither restored nor hashed */
void retcon_trail_region_transient(void *p, size_t n);
/* The planes of tags (runtime/retcon_tag.c, lib/trail/tag.ml): an array of
   tags for the elements of a block of the compartment, its base, starting with
   this header in the arena; the variable pointing at its tags is
   registered. The stores into a plane are not logged: when the trail logs
   words of the base, it logs the tags of their elements with them.
   A sparse plane (annotation [sparse VAR]) has, in place of its tags, a
   directory of chunks of the tags of [chunk] elements, allocated in the
   arena at the first store into one of them (retcon_trail_tag_set, its
   pointer in the directory logged: a backtrack drops a chunk made after
   the checkpoint, all of whose tags were zero before). */
struct retcon_trail_plane {
  size_t bytes;      /* of the tags, or of the directory */
  char *base;        /* the block of the elements */
  size_t base_bytes;
  unsigned elt, k;   /* the size of an element, its tags */
  unsigned chunk;    /* the elements of a chunk if sparse, else 0 */
  unsigned pad;
  unsigned tags[];
};
#ifndef RETCON_TRAIL_TAG_CHUNK
#define RETCON_TRAIL_TAG_CHUNK 64
#endif
void retcon_trail_plane_register(void *var);
/* The epoch of the stamps while a checkpoint is live, 0 otherwise */
extern unsigned int retcon_trail_live_epoch;
/* The generation of the stamps of the arena while a checkpoint is live, 0
   otherwise; their width, 8 or 16 bits, the same for the runtime and the
   transformed compartment, bounds the live checkpoints */
#ifndef RETCON_TRAIL_GEN_BITS
#define RETCON_TRAIL_GEN_BITS 8
#endif
#if RETCON_TRAIL_GEN_BITS == 8
typedef unsigned char retcon_trail_gen_t;
#elif RETCON_TRAIL_GEN_BITS == 16
typedef unsigned short retcon_trail_gen_t;
#else
#error "RETCON_TRAIL_GEN_BITS is 8 or 16"
#endif
extern retcon_trail_gen_t retcon_trail_live_gen;
/* Set when a stop is requested: the compartment then calls retcon_trail_poll */
extern _Atomic int retcon_trail_stopping;
void retcon_trail_poll(void);
/* The cache of an array variable (annotation [array VAR]): the block it
   points to, the stamps of its elements, and the epoch in which the
   block is new, not logged; refreshed by retcon_trail_store_elt */
struct retcon_trail_array {
  char *start, *end;
  unsigned int *stamps;
  unsigned int fresh;
  int registered;
  /* the index of its stack plus one, or 0 */
  int stack;
};
/* A stack (annotation [stack VAR TOP]): the elements of size [elt] of the
   array variable at [var], of cache [cache], are dead from the index at
   [top], an integer of [top_size] bytes, wherever a checkpoint can be
   taken */
void retcon_trail_stack(void *cache, void *var, void *top, size_t top_size, size_t elt);
/* A gap (annotation [gap VAR LO HI]): the elements of size [elt] of the
   array variable at [var] of indices strictly between the integers of
   [size] bytes at [lo] and [hi] are dead, the gap only shrinking */
void retcon_trail_gap(void *var, void *lo, void *hi, size_t size, size_t elt);
/* Log the elements of size [elt] that the [n] bytes at [p] overlap */
void *retcon_trail_store_elt(void *p, size_t n, void *cache, size_t elt);
/* A call to a primitive that cannot be undone (annotation [deferred
   PRIM]), through a thunk taking its arguments: made now if no checkpoint
   is live, otherwise when none is anymore, unless a backtrack cancels it */
typedef void (*retcon_trail_thunk)(size_t, size_t, size_t, size_t);
void retcon_trail_defer(retcon_trail_thunk f, size_t a0, size_t a1,
                        size_t a2, size_t a3);
/* An object of the outside [p], made by a primitive (annotation [undone
   PRIM DESTRUCTOR]): if a backtrack undoes its making, [f] destroys it,
   called with [p]. Returns [p]. */
void *retcon_trail_undone(void *p, retcon_trail_thunk f);
/* The block of the arena containing [p] is volatile until freed: copied
   whole at each checkpoint instead of logging its stores, which the compartment
   may leave unlogged (annotation [untracked]) */
void retcon_trail_volatile(void *p);
/* The block [p] leaves the compartment, given to a primitive: returns the
   pointer to pass it, a copy from the C library for a block of the arena */
void *retcon_trail_give(void *p);

#endif
