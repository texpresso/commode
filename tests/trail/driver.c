/* the outside: checkpoints, backtracks and interrupts the compartment */
#include <stdio.h>
#include "compartment.h"
#include "retcon_trail.h"

static int ticks;
void tick(void) { if (++ticks == 1000) retcon_trail_request_stop(); }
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
  retcon_checkpoint_t c = retcon_trail_checkpoint();
  blank(); push(3); mark(); pop(); pop(); push(4); count();
  show("modified");
  printf("logged %zu words, trail of %zu entries\n", retcon_trail_logged(), retcon_trail_length());
  retcon_trail_backtrack(c);
  show("backtracked");
  printf("count() = %d\n", count());
  retcon_trail_backtrack(c);
  spin();
  printf("spin interrupted: %d after %d ticks\n", retcon_trail_interrupted(), ticks);
  retcon_trail_backtrack(c);
  show("backtracked");
  retcon_trail_release(c);
  printf("depth %zu, trail of %zu entries\n", retcon_trail_depth(), retcon_trail_length());
  return 0;
}
