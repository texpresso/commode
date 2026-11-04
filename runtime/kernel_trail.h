/* Runtime of the trail: a kernel transformed by `boundary -trail` logs its
   mutations here, so that they can be reverted.

   Checkpoints are taken and backtracked to only when no kernel function
   is running. A running kernel call can be interrupted: it then returns
   early, from its entry point, leaving the state of the kernel
   inconsistent until the next backtrack. */

#ifndef KERNEL_TRAIL_H
#define KERNEL_TRAIL_H

#include <stddef.h>
#include <stdio.h>

/* For the outside of the kernel */

typedef size_t kernel_checkpoint_t;

/* Take a checkpoint of the state of the kernel */
kernel_checkpoint_t kernel_trail_checkpoint(void);

/* Revert the state of the kernel to checkpoint [c], which stays valid; the
   checkpoints taken after it are released */
void kernel_trail_backtrack(kernel_checkpoint_t c);

/* Release checkpoint [c] and the ones taken after it */
void kernel_trail_release(kernel_checkpoint_t c);

/* Drop checkpoint [c] alone: a backtrack to the one before it undoes what
   followed [c] too. Its trail entries are merged into those of the one
   before, without the entries that it no longer needs. The checkpoints
   after it are renumbered: [c + 1] becomes [c] */
void kernel_trail_drop(kernel_checkpoint_t c);

/* Called when the trail drops checkpoints itself, to take a new one: the
   live checkpoints are limited by the generations of its stamps (see
   KERNEL_TRAIL_GEN_BITS), and older ones are then packed, dropped as by
   kernel_trail_drop, once for each, in order (the first is kept) */
void kernel_trail_on_drop(void (*f)(kernel_checkpoint_t c));

/* Number of live checkpoints */
size_t kernel_trail_depth(void);

/* Ask the running kernel call to stop: it returns at its next poll. Can
   be called from a primitive, a signal handler or another thread. */
void kernel_trail_request_stop(void);

/* Whether the last kernel call was interrupted */
int kernel_trail_interrupted(void);

/* End the running kernel call, which returns from its entry point as when
   interrupted: for the calls of exit in the kernel, by its primitive.
   Exits with [status] when no kernel call is running. */
_Noreturn void kernel_trail_exit(int status);
/* Whether the last kernel call ended by kernel_trail_exit, and its status */
int kernel_trail_exited(int *status);

/* Resumption (boundary -resume FUNC:LABEL): the kernel yields at LABEL,
   its entry point returns with the kernel suspended; calling the entry
   point again, with any arguments, resumes it. A checkpoint taken while
   the kernel is suspended restores the suspension. */

/* Yield every [n] passes at the resume point (0: never) */
void kernel_trail_set_step_limit(long n);
/* Yield at the next pass; from a primitive or another thread */
void kernel_trail_request_yield(void);
/* Whether the kernel is suspended at its resume point */
int kernel_trail_is_suspended(void);

/* The state of the outside of the kernel that depends on it, such as its
   files, is saved with each checkpoint and restored by the backtracks to
   it: [save] returns the saved state, given to [restore] and [release];
   [settled] is called when no checkpoint is live anymore */
struct kernel_trail_outside {
  void *(*save)(void);
  void (*restore)(void *saved);
  void (*release)(void *saved);
  void (*settled)(void);
};
/* Attach an outside, before the first checkpoint; [o] is not copied.
   Several can be attached (up to 4, each once): their states are saved
   and restored in the order of attachment */
void kernel_trail_attach(const struct kernel_trail_outside *o);

/* A hash of the memory of the kernel, to check backtracking */
unsigned long long kernel_trail_hash(void);
/* The regions of the kernel, then the live blocks of the arena, one per
   line: serial (for a block, 2^63 plus its offset in the arena), address,
   length and a hash of the contents */
void kernel_trail_dump(FILE *out);

/* The memory of the runtime: the arena, its maps, the trail, the
   snapshots */
void kernel_trail_stats(FILE *out);
/* Statistics: entries in the trail, and words logged since the start */
size_t kernel_trail_length(void);
size_t kernel_trail_logged(void);

/* For the transformed kernel */

void *kernel_trail_store(void *p, size_t n);
/* Log the string at [p], with its terminating zero */
void *kernel_trail_store_string(void *p);
void *kernel_trail_store_in(void *p, size_t n, void *var, size_t size, unsigned *stamps);
void kernel_trail_region(void *p, size_t n);
void kernel_trail_region_stamped(void *p, size_t n, unsigned *stamps);
/* A variable copied at each checkpoint, whose stores are not logged */
void kernel_trail_region_snapshot(void *p, size_t n);
/* A variable whose value is dead between the kernel calls: its stores are
   not logged, and it is neither restored nor hashed */
void kernel_trail_region_transient(void *p, size_t n);
/* The planes of tags (runtime/kernel_tag.c, lib/trail/tag.ml): an array of
   tags for the elements of a block of the kernel, its base, starting with
   this header in the arena; the variable pointing at its tags is
   registered. The stores into a plane are not logged: when the trail logs
   words of the base, it logs the tags of their elements with them.
   A sparse plane (annotation [sparse VAR]) has, in place of its tags, a
   directory of chunks of the tags of [chunk] elements, allocated in the
   arena at the first store into one of them (kernel_trail_tag_set, its
   pointer in the directory logged: a backtrack drops a chunk made after
   the checkpoint, all of whose tags were zero before). */
struct kernel_trail_plane {
  size_t bytes;      /* of the tags, or of the directory */
  char *base;        /* the block of the elements */
  size_t base_bytes;
  unsigned elt, k;   /* the size of an element, its tags */
  unsigned chunk;    /* the elements of a chunk if sparse, else 0 */
  unsigned pad;
  unsigned tags[];
};
#ifndef KERNEL_TRAIL_TAG_CHUNK
#define KERNEL_TRAIL_TAG_CHUNK 64
#endif
void kernel_trail_plane_register(void *var);
/* The epoch of the stamps while a checkpoint is live, 0 otherwise */
extern unsigned int kernel_trail_live_epoch;
/* The generation of the stamps of the arena while a checkpoint is live, 0
   otherwise; their width, 8 or 16 bits, the same for the runtime and the
   transformed kernel, bounds the live checkpoints */
#ifndef KERNEL_TRAIL_GEN_BITS
#define KERNEL_TRAIL_GEN_BITS 8
#endif
#if KERNEL_TRAIL_GEN_BITS == 8
typedef unsigned char kernel_trail_gen_t;
#elif KERNEL_TRAIL_GEN_BITS == 16
typedef unsigned short kernel_trail_gen_t;
#else
#error "KERNEL_TRAIL_GEN_BITS is 8 or 16"
#endif
extern kernel_trail_gen_t kernel_trail_live_gen;
/* Set when a stop is requested: the kernel then calls kernel_trail_poll */
extern _Atomic int kernel_trail_stopping;
void kernel_trail_poll(void);
/* The cache of an array variable (annotation [array VAR]): the block it
   points to, the stamps of its elements, and the epoch in which the
   block is new, not logged; refreshed by kernel_trail_store_elt */
struct kernel_trail_array {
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
void kernel_trail_stack(void *cache, void *var, void *top, size_t top_size, size_t elt);
/* A gap (annotation [gap VAR LO HI]): the elements of size [elt] of the
   array variable at [var] of indices strictly between the integers of
   [size] bytes at [lo] and [hi] are dead, the gap only shrinking */
void kernel_trail_gap(void *var, void *lo, void *hi, size_t size, size_t elt);
/* Log the elements of size [elt] that the [n] bytes at [p] overlap */
void *kernel_trail_store_elt(void *p, size_t n, void *cache, size_t elt);
/* A call to a primitive that cannot be undone (annotation [deferred
   PRIM]), through a thunk taking its arguments: made now if no checkpoint
   is live, otherwise when none is anymore, unless a backtrack cancels it */
typedef void (*kernel_trail_thunk)(unsigned long, unsigned long, unsigned long, unsigned long);
void kernel_trail_defer(kernel_trail_thunk f, unsigned long a0, unsigned long a1,
                        unsigned long a2, unsigned long a3);
/* The block of the arena containing [p] is volatile until freed: copied
   whole at each checkpoint instead of logging its stores, which the kernel
   may leave unlogged (annotation [untracked]) */
void kernel_trail_volatile(void *p);
/* The block [p] leaves the kernel, given to a primitive: returns the
   pointer to pass it, a copy from the C library for a block of the arena */
void *kernel_trail_give(void *p);

#endif
