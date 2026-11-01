/* The original implementations of the primitives that the driver lacks */
#include <stdio.h>
#include <stdlib.h>
#include "io.h"
handle_t open_file(const char *name) { (void)name; return 0; }
int read_file(handle_t h, void *buf, unsigned long len) { (void)h; (void)buf; return len; }
int stat_file(const char *name, struct stat_info *st) { (void)name; st->size = 8; return 0; }
int distance(struct point p) { return p.x * p.x + p.y * p.y; }
void sort(void *base, unsigned long n, unsigned long size,
          int (*compare)(const void *, const void *)) { qsort(base, n, size, compare); }
void remove_all(void) {}
_Noreturn void die(const char *msg) { puts(msg); exit(1); }
