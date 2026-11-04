/* Restorable I/O: the calls of a kernel (boundary -io) and of the units of
   its outside (commode -io) to the stdio functions and to the clock are
   redirected to these replacements, whose state is saved with the
   checkpoints of the trail and restored by the backtracks.

   Files are read into memory when they are opened, and written to
   memory. Opening a path for writing creates a new file, so that the
   previous one stays intact for the checkpoints that still name it.
   Opening a path for reading gives the file last written there, or the
   contents of the file on disk. The saved state is small: the positions
   of the handles, whether they are open, the sizes of the written files
   and which file each path names. Written files are mostly appended to:
   the bytes that a write after a seek back overwrites are kept in an
   undo log while a checkpoint is live.

   The written files are committed to disk when no checkpoint is live
   anymore, and at exit; while no checkpoint is live, the output to stdout
   goes through. Streams that do not come from kernel_io_fopen, such as
   stderr or those given by fdopen, are not virtualized: the calls go to
   stdio. */

#ifndef KERNEL_IO_H
#define KERNEL_IO_H

#include <stdio.h>
#include <stdarg.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <time.h>

/* For the outside of the kernel */

/* Fix the time given by the clock, for reproducible runs (NULL: the time
   of the system) */
void kernel_io_set_clock(const struct timeval *tv);

/* Write the files written since the last commit to disk */
int kernel_io_commit(void);

/* A hash of the state of the files and handles, independent of addresses,
   and a description of it */
unsigned long long kernel_io_hash(void);
void kernel_io_dump(FILE *out);

/* Whether [path] names a file written by the kernel, which may not be on
   disk yet: for the lookups of files outside the kernel */
int kernel_io_written(const char *path);

/* The contents of the file of [fd], the descriptor of a virtual handle,
   and the position of the handle; 0 for the other descriptors */
int kernel_io_fd_data(int fd, const unsigned char **data, size_t *size, size_t *pos);

/* The virtual handle of [fd], or NULL */
FILE *kernel_io_fd_handle(int fd);

/* Called by the registration of the kernel state */
void kernel_io_attach(void);

/* The replacements */

FILE *kernel_io_fopen(const char *path, const char *mode);
int kernel_io_setvbuf(FILE *f, char *buf, int mode, size_t n);
void kernel_io_flockfile(FILE *f);
void kernel_io_funlockfile(FILE *f);
FILE *kernel_io_freopen(const char *path, const char *mode, FILE *f);
int kernel_io_fclose(FILE *f);
size_t kernel_io_fread(void *data, size_t size, size_t n, FILE *f);
size_t kernel_io_fwrite(const void *data, size_t size, size_t n, FILE *f);
int kernel_io_fgetc(FILE *f);
int kernel_io_getc(FILE *f);
int kernel_io_ungetc(int c, FILE *f);
char *kernel_io_fgets(char *s, int n, FILE *f);
int kernel_io_fputc(int c, FILE *f);
int kernel_io_putc(int c, FILE *f);
int kernel_io_putchar(int c);
int kernel_io_fputs(const char *s, FILE *f);
int kernel_io_puts(const char *s);
int kernel_io_vfprintf(FILE *f, const char *fmt, va_list ap);
int kernel_io_fprintf(FILE *f, const char *fmt, ...);
int kernel_io_vprintf(const char *fmt, va_list ap);
int kernel_io_printf(const char *fmt, ...);
int kernel_io_fflush(FILE *f);
int kernel_io_fseek(FILE *f, long offset, int whence);
int kernel_io_fseeko(FILE *f, off_t offset, int whence);
long kernel_io_ftell(FILE *f);
off_t kernel_io_ftello(FILE *f);
void kernel_io_rewind(FILE *f);
int kernel_io_feof(FILE *f);
int kernel_io_ferror(FILE *f);
void kernel_io_clearerr(FILE *f);
int kernel_io_fileno(FILE *f);
int kernel_io_fstat(int fd, struct stat *st);

int kernel_io_gettimeofday(struct timeval *tv, void *tz);
time_t kernel_io_time(time_t *t);
int kernel_io_clock_gettime(clockid_t clock, struct timespec *ts);

#endif
