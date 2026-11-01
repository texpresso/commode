int f(int a, int b) {
  if (a)
    if (b) return 1;
    else return 2;
  else
    a = 3;
  goto label;
 label:;
  int c = a;
  for (int i = 0, j = 1; i < c; i++, j++) a += j;
  switch (a) { case 0: { int d = 1; return d; } default: break; }
  if ((a = b)) return a;
  return (a & 3) + (b << (c - 1)) && a || b;
}
