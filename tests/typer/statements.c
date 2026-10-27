// Statements and control flow.

int statements(int n, const char *s) {
  int total = 0;
  for (int i = 0; i < n; i++) {
    if (i % 2)
      continue;
    total += i;
  }
  for (;;)
    break;
  while (n > 0)
    n--;
  do {
    total++;
  } while (total < 10);
  switch (*s) {
    case 'a':
    case 'b':
      total = 1;
      break;
    case 'c': {
      int local = total;
      total = local * 2;
    }
    default:
      total = -1;
  }
  switch (n) case 1: total = 0;
  if (!s)
    goto out;
  else if (*s == 'x')
    return 2;
  total += __func__[0];
out:
  return total;
}

void nothing(void) {
  return;
}

void loop_scopes(void) {
  for (int i = 0; i < 3; i++)
    for (int i = 0; i < 2; i++)
      ;
  long i = 4;
  {
    struct local { int x; } l = { 1 };
    i += l.x;
  }
}
