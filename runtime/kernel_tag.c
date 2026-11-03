/* Runtime of the tags carried by a kernel (lib/trail/tag.ml): the planes
   of the tags of the fields of arrays, allocated in the arena of the trail
   (so that they are backtracked like the arrays; the trail logs their
   tags with the words of the arrays, see kernel_trail.h), and the hashes
   of check mode. */

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "kernel_trail.h"

void *kernel_trail_malloc(size_t n);
void kernel_trail_free(void *p);

/* The plane of the tags of [base], the block of [bytes] bytes just
   allocated, of elements of [elt] bytes with [k] tagged fields each, for
   the variable [var] that points at the tags of [old]: zero, or the tags
   of [old] if [keep] (a reallocation). Freed for no bytes. */
void *kernel_trail_tag_plane(void *var, void *old, void *base, size_t bytes, size_t elt,
                             size_t k, int keep)
{
  struct kernel_trail_plane *o = old
    ? (struct kernel_trail_plane *)((char *)old - offsetof(struct kernel_trail_plane, tags)) : NULL;
  void *r = NULL;
  kernel_trail_plane_register(var);
  if (bytes) {
    size_t n = (bytes + elt - 1) / elt * k * sizeof(unsigned);
    struct kernel_trail_plane *p = kernel_trail_malloc(sizeof *p + n);
    if (!p) {
      fprintf(stderr, "kernel_tag: out of memory for a plane of %zu bytes\n", n);
      abort();
    }
    p = kernel_trail_store(p, sizeof *p + n);
    p->bytes = n;
    p->base = base;
    p->base_bytes = bytes;
    p->elt = (unsigned)elt;
    p->k = (unsigned)k;
    size_t kept = 0;
    if (keep && o) {
      kept = o->bytes < n ? o->bytes : n;
      memcpy(p->tags, o->tags, kept);
    }
    memset((char *)p->tags + kept, 0, n - kept);
    r = p->tags;
  }
  if (o) kernel_trail_free(o);
  return r;
}

/* Check mode */

uint32_t kernel_trail_tag_hash(long long v)
{
  uint32_t x = (uint32_t)v;
  x ^= x >> 16; x *= 0x7feb352d;
  x ^= x >> 15; x *= 0x846ca68b;
  x ^= x >> 16;
  return x | 1;
}

static unsigned long long checks, unset, mismatches;
static int reporting;

/* the sites of the checks, by the address of their names */
struct site {
  const char *name;
  unsigned long long checks, mismatches;
};
#define SITES 4096
static struct site sites[SITES];

static int by_mismatches(const void *a, const void *b)
{
  const struct site *x = a, *y = b;
  return x->mismatches < y->mismatches ? 1 : x->mismatches > y->mismatches ? -1 : 0;
}

static void report(void)
{
  fprintf(stderr, "tags: %llu reads checked, %llu without tag, %llu mismatches\n",
          checks, unset, mismatches);
  qsort(sites, SITES, sizeof *sites, by_mismatches);
  for (int i = 0; i < SITES && i < 40 && sites[i].mismatches; i++)
    fprintf(stderr, "tags:   %llu of %llu at %s\n", sites[i].mismatches, sites[i].checks,
            sites[i].name);
}

long long kernel_trail_tag_check(long long v, uint32_t tag, const char *name)
{
  if (!reporting) {
    reporting = 1;
    atexit(report);
  }
  checks++;
  size_t h = ((uintptr_t)name >> 3) % SITES;
  while (sites[h].name && sites[h].name != name) h = (h + 1) % SITES;
  sites[h].name = name;
  sites[h].checks++;
  if (tag == 0)
    unset++;
  else if (tag != kernel_trail_tag_hash(v)) {
    mismatches++;
    sites[h].mismatches++;
    if (getenv("KERNEL_TAG_ABORT")) {
      fprintf(stderr, "tags: mismatch at %s, value %lld, tag %08x\n", name, v, tag);
      abort();
    }
  }
  return v;
}
