void r(int a, int b) {
  if (a) if (b) a = 1; else b = 2;
  if (a) { if (b) a = 1; } else b = 2;
  if (a) a = 1; else if (b) b = 2; else a = b;
  while (a) if (b) a--;
  for (int i = 0, j; i < 3; i++) { }
  for (;;) break;
  for (; a;) continue;
  switch (a) { case 1: case 2: b++; break; default: ; }
  l: a = 0;
  goto l;
  do a++; while (a < 3);
  do { a++; } while (a < 3);
  while (a);
}
