/* Runtime of the tags carried by a compartment (lib/trail/tag.ml): the planes
   of the tags of the fields of arrays, allocated in the arena of the trail
   (so that they are backtracked like the arrays; the trail logs their
   tags with the words of the arrays, see retcon_trail.h), and the hashes
   of check mode. */

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "retcon_trail.h"

void *retcon_trail_malloc(size_t n);
void retcon_trail_free(void *p);

static struct retcon_trail_plane *header(void *tags)
{
  return (struct retcon_trail_plane *)((char *)tags - offsetof(struct retcon_trail_plane, tags));
}

static void *alloc(size_t n)
{
  void *p = retcon_trail_malloc(n);
  if (!p) {
    fprintf(stderr, "retcon_tag: out of memory for %zu bytes of tags\n", n);
    abort();
  }
  return retcon_trail_store(p, n);
}

/* The plane of the tags of [base], the block of [bytes] bytes just
   allocated, of elements of [elt] bytes with [k] tagged fields each, for
   the variable [var] that points at the tags of [old]: zero, or the tags
   of [old] if [keep] (a reallocation); [sparse], by chunks. Freed for no
   bytes. */
void *retcon_trail_tag_plane(void *var, void *old, void *base, size_t bytes, size_t elt,
                             size_t k, int keep, int sparse)
{
  struct retcon_trail_plane *o = old ? header(old) : NULL;
  void *r = NULL;
  retcon_trail_plane_register(var);
  size_t kept = 0;
  if (bytes) {
    size_t elts = (bytes + elt - 1) / elt, chunk = sparse ? RETCON_TRAIL_TAG_CHUNK : 0;
    size_t n = sparse ? (elts + chunk - 1) / chunk * sizeof(unsigned *) : elts * k * sizeof(unsigned);
    struct retcon_trail_plane *p = alloc(sizeof *p + n);
    p->bytes = n;
    p->base = base;
    p->base_bytes = bytes;
    p->elt = (unsigned)elt;
    p->k = (unsigned)k;
    p->chunk = (unsigned)chunk;
    p->pad = 0;
    if (keep && o && o->chunk == chunk) {
      /* the chunks move to the new directory */
      kept = o->bytes < n ? o->bytes : n;
      memcpy(p->tags, o->tags, kept);
    }
    memset((char *)p->tags + kept, 0, n - kept);
    r = p->tags;
  }
  if (o) {
    if (o->chunk) {
      unsigned **dir = (unsigned **)o->tags;
      for (size_t c = kept / sizeof *dir; c < o->bytes / sizeof *dir; c++)
        if (dir[c]) retcon_trail_free(dir[c]);
    }
    retcon_trail_free(o);
  }
  return r;
}

/* The tag [i] (the element times the tags of an element, plus the field)
   of the sparse plane [tags]: read, and stored, its chunk made by the
   store of a tag other than zero */
unsigned retcon_trail_tag_get(unsigned *tags, long long i)
{
  struct retcon_trail_plane *h = header(tags);
  size_t per = (size_t)h->chunk * h->k;
  unsigned *c = ((unsigned **)tags)[(size_t)i / per];
  return c ? c[(size_t)i % per] : 0;
}

static size_t chunks;

unsigned retcon_trail_tag_set(unsigned *tags, long long i, unsigned v)
{
  struct retcon_trail_plane *h = header(tags);
  unsigned **dir = (unsigned **)tags;
  size_t per = (size_t)h->chunk * h->k, c = (size_t)i / per;
  if (!dir[c]) {
    if (!v) return v;
    unsigned *p = alloc(per * sizeof *p);
    memset(p, 0, per * sizeof *p);
    retcon_trail_store(&dir[c], sizeof *dir);
    dir[c] = p;
    if (getenv("RETCON_TAG_CHUNKS") && ++chunks % 64 == 0)
      fprintf(stderr, "retcon_tag: %zu chunks\n", chunks);
  }
  return dir[c][(size_t)i % per] = v;
}

/* Check mode */

uint32_t retcon_trail_tag_hash(long long v)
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

long long retcon_trail_tag_check(long long v, uint32_t tag, const char *name)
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
  else if (tag != retcon_trail_tag_hash(v)) {
    mismatches++;
    sites[h].mismatches++;
    if (getenv("RETCON_TAG_ABORT")) {
      fprintf(stderr, "tags: mismatch at %s, value %lld, tag %08x\n", name, v, tag);
      abort();
    }
  }
  return v;
}
