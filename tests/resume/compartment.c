/* A compartment that yields at the label step of loop, called by job */
int out[8];
int nout;

static void emit(int v) { out[nout++] = v; }

static int loop(int n)
{
  int i = 0, sum = 0;
step:
  if (i < n) {
    sum += i;
    if (i % 3 == 0)
      emit(sum);
    i++;
    goto step;
  }
  return sum;
}

int job(int n)
{
  int base = 100;
  int r = loop(n);
  return base + r;
}
