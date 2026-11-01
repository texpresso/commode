#include "io.h"
#include "engine.h"
int counter;
static int table[16];

static int compare(const void *a, const void *b) { return *(const int *)a - *(const int *)b; }

static int load(const char *name) {
  struct stat_info st;
  if (stat_file(name, &st)) die("no such file");
  handle_t h = open_file(name);
  return read_file(h, table, st.size);
}

int run(const char *name) {
  static int runs;
  runs++;
  int n = load(name);
  sort(table, 16, sizeof(int), compare);
  if (verbosity) log_message("%d %d\n", n, runs);
  struct point p = { 3, 4 };
  return distance(p) + counter;
}

/* not reachable from the entry points */
void unused(void) { remove_all(); }
