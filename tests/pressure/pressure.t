Memory pressure: blocks written and freed while a checkpoint is live
make the history grow past the limit; with retcon_trail_set_pressure,
the hook releases the checkpoints as the program allocates (the driver
takes another), and the footprint stays near the limit.

  $ R=../../runtime
  $ gcc -std=gnu11 -Wall -Werror -I $R pressure.c $R/retcon_trail.c -o run && ./run && ./run limit
  without: peak over twice the limit 1
  with a limit: released 1, peak under twice the limit 1
