/* loop yields at step when called by job; Lua-like callers reach it
   through a table of functions, and recursively */
static int loop(int n)
{
  int i = 0, sum = 0;
step:
  if (i < n) {
    sum += i;
    i++;
    goto step;
  }
  if (n > 100) return loop(n - 100);
  return sum;
}

static int via(int n) { return loop(n) + 1; }

int (*hooks[])(int) = { via };

int hooked(int n) { return hooks[0](n); }

int job(int n)
{
  int r = loop(n);
  return r;
}
