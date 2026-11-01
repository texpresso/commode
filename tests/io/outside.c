/* the outside: a primitive of the kernel, writing notes.txt */
#include <stdio.h>

static FILE *notes;

void note(const char *s)
{
  if (!notes) notes = fopen("notes.txt", "w");
  fputs(s, notes);
}
