/* a compartment copying the lines of in.txt to out.txt, one per step, with the
   time of the copy, and the count of lines in a header, rewritten at each
   step; notes go to the outside */
#include <stdio.h>
#include <time.h>

extern void note(const char *s);

static FILE *in, *out;
int copied;

void start(void)
{
  in = fopen("in.txt", "r");
  out = fopen("out.txt", "w");
  fprintf(out, "copied 00 lines\n");
  fprintf(out, "start at %ld\n", (long)time(NULL));
}

int step(void)
{
  char line[64];
  if (!fgets(line, sizeof line, in)) return 0;
  fprintf(out, "%d: %s", ++copied, line);
  long end = ftell(out);
  fseek(out, 7, SEEK_SET);
  fprintf(out, "%02d", copied);
  fseek(out, end, SEEK_SET);
  printf("copied %d\n", copied);
  note(line);
  return 1;
}

void finish(void)
{
  fclose(in);
  fclose(out);
}
