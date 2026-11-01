With -io, the stdio and clock calls of the kernel go to the restorable
I/O of the runtime; commode -io does the same for the outside unit
outside.c, which implements the primitive note.

  $ boundary -cc-system-dirs gcc -entry start -entry step -entry finish -entry copied -report report.txt -header prims.h -defaults prims.c -interface kernel.h -trail entries.c -io -out-dir out kernel.c -outside outside.c
  $ grep '^Primitive' report.txt
  Primitive functions (1):
  Primitive variables, through accessors (0):
  Primitives that may write kernel buffers of unknown extent, not annotated (0):
  $ grep -v '^extern' out/kernel.c | grep -o 'kernel_io_[a-z]*' | sort -u
  kernel_io_fclose
  kernel_io_fgets
  kernel_io_fopen
  kernel_io_fprintf
  kernel_io_fseek
  kernel_io_ftell
  kernel_io_printf
  kernel_io_time
  $ commode -cc-system-dirs gcc -io outside.c -o outside-io.c
  $ grep -v '^extern' outside-io.c | grep -o 'kernel_io_[a-z]*' | sort -u
  kernel_io_fopen
  kernel_io_fputs

The driver copies two lines, takes a checkpoint, copies two more, then
backtracks and copies the rest: the files and the terminal have each line
once. The files are written to disk, and the output of the kernel to
stdout goes through, once no checkpoint is live; the driver itself
prints directly.

  $ R=../../runtime
  $ for f in out/kernel.c entries.c prims.c outside-io.c $R/kernel_trail.c $R/kernel_io.c driver.c; do gcc -std=gnu11 -Wall -fno-stack-protector -I $R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc kernel.o entries.o prims.o outside-io.o kernel_trail.o kernel_io.o driver.o -o run && ./run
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
