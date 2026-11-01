/* Runtime of the trail: a kernel transformed by `boundary -trail` logs its
   mutations here, so that they can be reverted.

   Checkpoints are taken and backtracked to only when no kernel function
   is running. A running kernel call can be interrupted: it then returns
   early, from its entry point, leaving the state of the kernel
   inconsistent until the next backtrack. */

#ifndef KERNEL_TRAIL_H
#define KERNEL_TRAIL_H

#include <stddef.h>

/* For the outside of the kernel */

typedef size_t kernel_checkpoint_t;

/* Take a checkpoint of the state of the kernel */
kernel_checkpoint_t kernel_trail_checkpoint(void);

/* Revert the state of the kernel to checkpoint [c], which stays valid; the
   checkpoints taken after it are released */
void kernel_trail_backtrack(kernel_checkpoint_t c);

/* Release checkpoint [c] and the ones taken after it */
void kernel_trail_release(kernel_checkpoint_t c);

/* Number of live checkpoints */
size_t kernel_trail_depth(void);

/* Ask the running kernel call to stop: it returns at its next poll. Can
   be called from a primitive, a signal handler or another thread. */
void kernel_trail_request_stop(void);

/* Whether the last kernel call was interrupted */
int kernel_trail_interrupted(void);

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
/* The epoch of the stamps while a checkpoint is live, 0 otherwise */
extern unsigned int kernel_trail_live_epoch;
/* Set when a stop is requested: the kernel then calls kernel_trail_poll */
extern _Atomic int kernel_trail_stopping;
void kernel_trail_poll(void);
/* The block [p] leaves the kernel, given to a primitive */
void *kernel_trail_give(void *p);

#endif
