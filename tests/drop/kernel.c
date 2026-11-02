/* A heap of blocks that are rewritten, freed, allocated and cleared, for
   checkpoints dropped in the middle of the trail */
#include <stdlib.h>
#include <string.h>

static long *table[64];
static long words[32];

static long *block(int i, unsigned x)
{
  /* 64 to 512 bytes: the larger ones are not taken whole */
  long *p = malloc(64 * (1 + x % 8));
  for (int j = 0; j < 8; j++) p[j] = i * 100 + j;
  return p;
}

void init(void)
{
  for (int i = 0; i < 64; i++) table[i] = block(i, i);
}

void op(int k)
{
  unsigned x = k * 2654435761u;
  for (int n = 0; n < 200; n++) {
    x = x * 1103515245 + 12345;
    int i = (x >> 8) % 64;
    switch ((x >> 4) % 4) {
      case 0: free(table[i]); table[i] = block(i, x >> 16); break;
      case 1: table[i][(x >> 12) % 8] += k; break;
      case 2: words[(x >> 12) % 32] = x; break;
      case 3: memset(table[i], k, 64); break;
    }
  }
}
