job calls loop, which yields at its label step, every 2 passes: job then
returns, and calling it again resumes loop. The locals of loop and job
that are live at the resume point become static variables.

  $ commode boundary -entry job -entry out -entry nout -report report.txt -header prims.h -defaults prims.c -interface compartment.h -trail entries.c -resume loop:step -out-dir out compartment.c
  $ tail -1 report.txt
  Resumable at loop:step, through job -> loop
  $ sed -n '/^int out/,$p' out/compartment.c
  int out[8];
  int nout;
  static void emit(int v)
  {
    *(int *)retcon_trail_log_in((void *)&out[(*(int *)retcon_trail_log_in((void *)&nout, 4UL, (void *)&nout, 4UL, retcon_trail_stamps__nout))++], 4UL, (void *)&out, 32UL, retcon_trail_stamps__out) = v;
  }
  static int loop__n;
  static int loop__i;
  static int loop__sum;
  static int loop__result;
  static int loop(int n)
  {
    if (retcon_trail_suspended)
    {
      retcon_trail_resumed();
      goto retcon_resume;
    }
    *(int *)retcon_trail_log_in((void *)&loop__n, 4UL, (void *)&loop__n, 4UL, retcon_trail_stamps__loop__n) = n;
    {
      *(int *)retcon_trail_log_in((void *)&loop__i, 4UL, (void *)&loop__i, 4UL, retcon_trail_stamps__loop__i) = 0;
      *(int *)retcon_trail_log_in((void *)&loop__sum, 4UL, (void *)&loop__sum, 4UL, retcon_trail_stamps__loop__sum) = 0;
      step:
      {
        if (--retcon_trail_countdown <= 0L && retcon_trail_should_yield())
        {
          retcon_trail_suspend();
          return loop__result;
        }
        retcon_resume:
        if (loop__i < loop__n)
        {
          *(int *)retcon_trail_log_in((void *)&loop__sum, 4UL, (void *)&loop__sum, 4UL, retcon_trail_stamps__loop__sum) += loop__i;
          if (loop__i % 3 == 0)
            emit(loop__sum);
          (*(int *)retcon_trail_log_in((void *)&loop__i, 4UL, (void *)&loop__i, 4UL, retcon_trail_stamps__loop__i))++;
          goto step;
        }
      }
      return loop__sum;
    }
  }
  static int job__n;
  static int job__base;
  static int job__r;
  static int job__result;
  int retcon_body_job(int n)
  {
    if (retcon_trail_suspended)
      goto retcon_resume;
    *(int *)retcon_trail_log_in((void *)&job__n, 4UL, (void *)&job__n, 4UL, retcon_trail_stamps__job__n) = n;
    {
      *(int *)retcon_trail_log_in((void *)&job__base, 4UL, (void *)&job__base, 4UL, retcon_trail_stamps__job__base) = 100;
      {
        retcon_resume:
        *(int *)retcon_trail_log_in((void *)&job__r, 4UL, (void *)&job__r, 4UL, retcon_trail_stamps__job__r) = loop(job__n);
        if (retcon_trail_suspended)
          return job__result;
      }
      return job__base + job__r;
    }
  }
  void retcon_trail_register_compartment(void)
  {
    retcon_trail_region_stamped((void *)&job__base, 4UL, retcon_trail_stamps__job__base);
    retcon_trail_region_stamped((void *)&job__n, 4UL, retcon_trail_stamps__job__n);
    retcon_trail_region_stamped((void *)&job__r, 4UL, retcon_trail_stamps__job__r);
    retcon_trail_region_stamped((void *)&job__result, 4UL, retcon_trail_stamps__job__result);
    retcon_trail_region_stamped((void *)&loop__i, 4UL, retcon_trail_stamps__loop__i);
    retcon_trail_region_stamped((void *)&loop__n, 4UL, retcon_trail_stamps__loop__n);
    retcon_trail_region_stamped((void *)&loop__result, 4UL, retcon_trail_stamps__loop__result);
    retcon_trail_region_stamped((void *)&loop__sum, 4UL, retcon_trail_stamps__loop__sum);
    retcon_trail_region_stamped((void *)&nout, 4UL, retcon_trail_stamps__nout);
    retcon_trail_region_stamped((void *)&out, 32UL, retcon_trail_stamps__out);
  }

The driver takes a checkpoint at the third suspension, runs job to the
end, backtracks to the checkpoint, where the compartment is suspended again
with the same state, and runs it to the end again. loop returns 0 + 1 +
... + 9 = 45, job 145.

  $ R=../../runtime
  $ for f in out/compartment.c entries.c prims.c $R/retcon_trail.c driver.c; do gcc -std=gnu11 -Wall -Werror -fno-stack-protector -I $R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc compartment.o entries.o prims.o retcon_trail.o driver.o -o run && ./run
  checkpoint: 0, out 0 6
  done: 145, out 0 6 21 45
  5 suspensions
  backtracked: suspended 1, same state 1
  done again: 145, out 0 6 21 45

The other callers of a function of the chain, here through its address
and recursively, call a copy without the resume points; the chain goes
through the caller that reaches an entry point.

  $ cd copies
  $ commode boundary -entry job -entry hooked -report report.txt -header prims.h -defaults prims.c -interface compartment.h -trail entries.c -resume loop:step -out-dir out compartment.c
  $ tail -2 report.txt
  Resumable at loop:step, through job -> loop
  Copies for the other callers: loop__plain
  $ grep -n 'loop' out/compartment.c | grep -v retcon_trail_log
  100:static unsigned int retcon_trail_stamps__loop__i[2];
  101:static unsigned int retcon_trail_stamps__loop__n[2];
  102:static unsigned int retcon_trail_stamps__loop__result[2];
  103:static unsigned int retcon_trail_stamps__loop__sum[2];
  109:static int loop__plain(int n);
  110:static int loop__n;
  111:static int loop__i;
  112:static int loop__sum;
  113:static int loop__result;
  114:static int loop(int n)
  130:        return loop__result;
  133:      if (loop__i < loop__n)
  140:    if (loop__n > 100)
  141:      return loop__plain(loop__n - 100);
  142:    return loop__sum;
  145:static int loop__plain(int n)
  157:    return loop__plain(n - 100);
  162:  return loop__plain(n) + 1;
  193:  retcon_trail_region_stamped((void *)&loop__i, 4UL, retcon_trail_stamps__loop__i);
  194:  retcon_trail_region_stamped((void *)&loop__n, 4UL, retcon_trail_stamps__loop__n);
  195:  retcon_trail_region_stamped((void *)&loop__result, 4UL, retcon_trail_stamps__loop__result);
  196:  retcon_trail_region_stamped((void *)&loop__sum, 4UL, retcon_trail_stamps__loop__sum);
  $ for f in out/compartment.c entries.c prims.c ../$R/retcon_trail.c driver.c; do gcc -std=gnu11 -Wall -Werror -fno-stack-protector -I ../$R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc compartment.o entries.o prims.o retcon_trail.o driver.o -o run && ./run
  job: 45, 5 suspensions
  hooked: 46, suspended 0
  job: 45, 56 suspensions
