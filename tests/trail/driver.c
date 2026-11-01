/* the outside: checkpoints, backtracks and interrupts the kernel */
#include <stdio.h>
#include "kernel.h"
#include "kernel_trail.h"

static int ticks;
void tick(void) { if (++ticks == 1000) kernel_trail_request_stop(); }
void fill(char *buf, unsigned long n, char c) { for (unsigned long i = 0; i < n; i++) buf[i] = c; }
int peek(char *buf) { return buf[0] == '-'; }

static void show(const char *when)
{
  printf("%s: total %d, name \"%s\", list", when, total, name);
  for (const struct node *n = list; n; n = n->next)
    printf(" %d%s", n->value, n->marked ? "*" : "");
  printf("\n");
}

int main(void)
{
  push(1); push(2); rename_to("before"); count();
  show("checkpoint");
  kernel_checkpoint_t c = kernel_trail_checkpoint();
  blank(); push(3); mark(); pop(); pop(); push(4); count();
  show("modified");
  printf("logged %zu words, trail of %zu entries\n", kernel_trail_logged(), kernel_trail_length());
  kernel_trail_backtrack(c);
  show("backtracked");
  printf("count() = %d\n", count());
  kernel_trail_backtrack(c);
  spin();
  printf("spin interrupted: %d after %d ticks\n", kernel_trail_interrupted(), ticks);
  kernel_trail_backtrack(c);
  show("backtracked");
  kernel_trail_release(c);
  printf("depth %zu, trail of %zu entries\n", kernel_trail_depth(), kernel_trail_length());
  return 0;
}
