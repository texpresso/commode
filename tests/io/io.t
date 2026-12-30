With -io, the stdio and clock calls of the compartment go to the restorable
I/O of the runtime; commode redirect-io does the same for the outside unit
outside.c, which implements the primitive note.

  $ commode boundary -cc-system-dirs gcc -entry start -entry step -entry finish -entry copied -report report.txt -header prims.h -defaults prims.c -interface compartment.h -trail entries.c -io -out-dir out compartment.c -outside outside.c
  $ grep '^Primitive' report.txt
  Primitive functions (1):
  Primitive variables, through accessors (0):
  Primitives that may write compartment buffers of unknown extent, not annotated (0):
  $ grep -v '^extern' out/compartment.c | grep -o 'retcon_io_[a-z]*' | sort -u
  retcon_io_fclose
  retcon_io_fgets
  retcon_io_fopen
  retcon_io_fprintf
  retcon_io_fseek
  retcon_io_ftell
  retcon_io_printf
  retcon_io_time
  $ commode redirect-io -cc-system-dirs gcc outside.c -o outside-io.c
  $ grep -v '^extern' outside-io.c | grep -o 'retcon_io_[a-z]*' | sort -u
  retcon_io_fopen
  retcon_io_fputs

The driver copies two lines, takes a checkpoint, copies two more, then
backtracks and copies the rest: the files and the terminal have each line
once. The files are written to disk, and the output of the compartment to
stdout goes through, once no checkpoint is live; the driver itself
prints directly.

  $ R=../../runtime
  $ for f in out/compartment.c entries.c prims.c outside-io.c $R/retcon_trail.c $R/retcon_io.c driver.c; do gcc -std=gnu11 -Wall -fno-stack-protector -I $R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc compartment.o entries.o prims.o outside-io.o retcon_trail.o retcon_io.o driver.o -o run && ./run
  backtracked: copied 2, same files 1
  out.txt on disk: 0
  copied 1
  copied 2
  copied 3
  copied 4
  copied 5
  released, out.txt on disk: 1
  $ cat out.txt notes.txt
  copied 05 lines
  start at 1700000000
  1: one
  2: two
  3: three
  4: four
  5: five
  one
  two
  three
  four
  five
