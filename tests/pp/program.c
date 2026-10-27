#include "include/guarded.h"
#define ARRAY_SIZE(a) (sizeof(a) / sizeof((a)[0]))
#define MAX(a, b) ((a) > (b) ? (a) : (b))
#define DECLARE_GETTER(type, name) type get_##name(const struct config *c) { return c->name; }
struct config { int width; long height; };
DECLARE_GETTER(int, width)
DECLARE_GETTER(long, height)
int table[] = { 1, 2, 3 };
long biggest(const struct config *c) {
  return MAX(get_width(c), get_height(c)) + ARRAY_SIZE(table);
}
