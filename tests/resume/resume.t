job calls loop, which yields at its label step, every 2 passes: job then
returns, and calling it again resumes loop. The locals of loop and job
that are live at the resume point become static variables.

  $ boundary -entry job -entry out -entry nout -report report.txt -header prims.h -defaults prims.c -interface kernel.h -trail entries.c -resume loop:step -out-dir out kernel.c
  $ tail -1 report.txt
  Resumable at loop:step, through job -> loop
  $ sed -n '/^int out/,$p' out/kernel.c
  int out[8];
  int nout;
  static void emit(int v)
  {
    *(int *)kernel_trail_log_in((void *)&out[(*(int *)kernel_trail_log_in((void *)&nout, 4UL, (void *)&nout, 4UL, kernel_trail_stamps__nout))++], 4UL, (void *)&out, 32UL, kernel_trail_stamps__out) = v;
  }
  static int loop__n;
  static int loop__i;
  static int loop__sum;
  static int loop__result;
  static int loop(int n)
  {
    if (kernel_trail_suspended)
    {
      kernel_trail_resumed();
      goto kernel_resume;
    }
    *(int *)kernel_trail_log_in((void *)&loop__n, 4UL, (void *)&loop__n, 4UL, kernel_trail_stamps__loop__n) = n;
    {
      {
        *(int *)kernel_trail_log_in((void *)&loop__i, 4UL, (void *)&loop__i, 4UL, kernel_trail_stamps__loop__i) = 0;
        *(int *)kernel_trail_log_in((void *)&loop__sum, 4UL, (void *)&loop__sum, 4UL, kernel_trail_stamps__loop__sum) = 0;
      }
      step:
      {
        if (--kernel_trail_countdown <= 0L && kernel_trail_should_yield())
        {
          kernel_trail_suspend();
          return loop__result;
        }
        kernel_resume:
        if (loop__i < loop__n)
        {
          *(int *)kernel_trail_log_in((void *)&loop__sum, 4UL, (void *)&loop__sum, 4UL, kernel_trail_stamps__loop__sum) += loop__i;
          if (loop__i % 3 == 0)
            emit(loop__sum);
          (*(int *)kernel_trail_log_in((void *)&loop__i, 4UL, (void *)&loop__i, 4UL, kernel_trail_stamps__loop__i))++;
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
  int kernel_body_job(int n)
  {
    if (kernel_trail_suspended)
      goto kernel_resume;
    *(int *)kernel_trail_log_in((void *)&job__n, 4UL, (void *)&job__n, 4UL, kernel_trail_stamps__job__n) = n;
    {
      *(int *)kernel_trail_log_in((void *)&job__base, 4UL, (void *)&job__base, 4UL, kernel_trail_stamps__job__base) = 100;
      ;
      {
        kernel_resume:
        *(int *)kernel_trail_log_in((void *)&job__r, 4UL, (void *)&job__r, 4UL, kernel_trail_stamps__job__r) = loop(job__n);
        if (kernel_trail_suspended)
          return job__result;
      }
      return job__base + job__r;
    }
  }
  void kernel_trail_register_kernel(void)
  {
    kernel_trail_region_stamped((void *)&job__base, 4UL, kernel_trail_stamps__job__base);
    kernel_trail_region_stamped((void *)&job__n, 4UL, kernel_trail_stamps__job__n);
    kernel_trail_region_stamped((void *)&job__r, 4UL, kernel_trail_stamps__job__r);
    kernel_trail_region_stamped((void *)&job__result, 4UL, kernel_trail_stamps__job__result);
    kernel_trail_region_stamped((void *)&loop__i, 4UL, kernel_trail_stamps__loop__i);
    kernel_trail_region_stamped((void *)&loop__n, 4UL, kernel_trail_stamps__loop__n);
    kernel_trail_region_stamped((void *)&loop__result, 4UL, kernel_trail_stamps__loop__result);
    kernel_trail_region_stamped((void *)&loop__sum, 4UL, kernel_trail_stamps__loop__sum);
    kernel_trail_region_stamped((void *)&nout, 4UL, kernel_trail_stamps__nout);
    kernel_trail_region_stamped((void *)&out, 32UL, kernel_trail_stamps__out);
  }

The driver takes a checkpoint at the third suspension, runs job to the
end, backtracks to the checkpoint, where the kernel is suspended again
with the same state, and runs it to the end again. loop returns 0 + 1 +
... + 9 = 45, job 145.

  $ R=../../runtime
  $ for f in out/kernel.c entries.c prims.c $R/kernel_trail.c driver.c; do gcc -std=gnu11 -Wall -Werror -fno-stack-protector -I $R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc kernel.o entries.o prims.o kernel_trail.o driver.o -o run && ./run
  checkpoint: 0, out 0 6
  done: 145, out 0 6 21 45
  5 suspensions
  backtracked: suspended 1, same state 1
  done again: 145, out 0 6 21 45

The other callers of a function of the chain, here through its address
and recursively, call a copy without the resume points; the chain goes
through the caller that reaches an entry point.

  $ cd copies
  $ boundary -entry job -entry hooked -report report.txt -header prims.h -defaults prims.c -interface kernel.h -trail entries.c -resume loop:step -out-dir out kernel.c
  $ tail -2 report.txt
  Resumable at loop:step, through job -> loop
  Copies for the other callers: loop__plain
  $ grep -n 'loop' out/kernel.c | grep -v kernel_trail_log
  83:static unsigned int kernel_trail_stamps__loop__i[2];
  84:static unsigned int kernel_trail_stamps__loop__n[2];
  85:static unsigned int kernel_trail_stamps__loop__result[2];
  86:static unsigned int kernel_trail_stamps__loop__sum[2];
  92:static int loop__plain(int n);
  93:static int loop__n;
  94:static int loop__i;
  95:static int loop__sum;
  96:static int loop__result;
  97:static int loop(int n)
  115:        return loop__result;
  118:      if (loop__i < loop__n)
  125:    if (loop__n > 100)
  126:      return loop__plain(loop__n - 100);
  127:    return loop__sum;
  130:static int loop__plain(int n)
  142:    return loop__plain(n - 100);
  147:  return loop__plain(n) + 1;
  179:  kernel_trail_region_stamped((void *)&loop__i, 4UL, kernel_trail_stamps__loop__i);
  180:  kernel_trail_region_stamped((void *)&loop__n, 4UL, kernel_trail_stamps__loop__n);
  181:  kernel_trail_region_stamped((void *)&loop__result, 4UL, kernel_trail_stamps__loop__result);
  182:  kernel_trail_region_stamped((void *)&loop__sum, 4UL, kernel_trail_stamps__loop__sum);
  $ for f in out/kernel.c entries.c prims.c ../$R/kernel_trail.c driver.c; do gcc -std=gnu11 -Wall -Werror -fno-stack-protector -I ../$R -I . -c $f -o $(basename $f .c).o || exit 1; done
  $ gcc kernel.o entries.o prims.o kernel_trail.o driver.o -o run && ./run
  job: 45, 5 suspensions
  hooked: 46, suspended 0
  job: 45, 56 suspensions
