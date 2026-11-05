#include <stdio.h>
#include "compartment.h"
#include "retcon_trail.h"

int main(void)
{
  retcon_trail_set_step_limit(2);
  int steps = 0, r = job(10);
  while (retcon_trail_is_suspended()) steps++, r = job(0);
  printf("job: %d, %d suspensions\n", r, steps);
  r = hooked(10);
  printf("hooked: %d, suspended %d\n", r, retcon_trail_is_suspended());
  steps = 0, r = job(110);
  while (retcon_trail_is_suspended()) steps++, r = job(0);
  printf("job: %d, %d suspensions\n", r, steps);
  return 0;
}
