/* Restorable I/O: see retcon_io.h */

/* for struct stat64 */
#define _LARGEFILE64_SOURCE

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>
#include <errno.h>
#include "retcon_trail.h"
#include "retcon_io.h"

/* The names of the system: the offsets of its files have 64 bits (off_t has
   32 on Windows, as long) */
#ifdef _WIN32
# define system_fseek64 _fseeki64
# define system_ftell64 _ftelli64
# define flockfile _lock_file
# define funlockfile _unlock_file
#else
# define system_fseek64 fseeko
# define system_ftell64 ftello
#endif

static void fail(const char *msg, const char *arg)
{
  fprintf(stderr, "retcon_io: %s%s\n", msg, arg ? arg : "");
  abort();
}

static void *xrealloc(void *p, size_t n)
{
  p = realloc(p, n ? n : 1);
  if (!p) fail("out of memory", NULL);
  return p;
}

static char *xstrdup(const char *s)
{
  char *d = strdup(s);
  if (!d) fail("out of memory", NULL);
  return d;
}

/* The contents of a file: read from disk, which never changes, or written,
   at the position of its handle: overwritten bytes are kept in the undo
   log while a checkpoint is live */
struct node {
  char *path;
  unsigned char *data;
  size_t size, cap;
  /* the number of overwrites, for the hash, and whether there were some
     since the last commit */
  size_t overwrites;
  int dirty;
  time_t mtime;
  /* for the hash: of the path for the files of the disk, the creation
     index for the written ones */
  uint64_t id;
};

#define MAGIC 0x6f696c656e72656bull
/* the descriptors of the handles, for fstat */
#define FD_BASE (1 << 29)

/* A virtual stream: a FILE * of the compartment points to one of these */
struct handle {
  uint64_t magic;
  struct node *node;
  size_t pos;
  int open, writable, eof;
  int index;
};

struct binding {
  const char *path;
  struct node *node;
};

/* The files read from disk, never released */
static struct node **disk;
static size_t disk_count;

/* The written files, the first one is the terminal */
static struct node **nodes;
static size_t node_count;

static struct handle **handles;
static size_t handle_count;
static struct handle terminal;

/* The written file named by each path */
static struct binding *bindings;
static size_t binding_count;

/* What was committed: the size of the terminal, and the node and size of
   each path */
static size_t terminal_committed;
static struct binding *committed;
static size_t *committed_sizes;
static size_t committed_count;

static uint64_t hash_string(const char *s)
{
  uint64_t h = 1469598103934665603ull;
  for (; *s; s++) h = (h ^ (unsigned char)*s) * 1099511628211ull;
  return h;
}

static struct node *new_written(const char *path)
{
  struct node *n = calloc(1, sizeof *n);
  if (!n) fail("out of memory", NULL);
  n->path = path ? xstrdup(path) : NULL;
  n->mtime = time(NULL);
  n->id = node_count;
  nodes = xrealloc(nodes, (node_count + 1) * sizeof *nodes);
  nodes[node_count++] = n;
  return n;
}

static void commit_at_exit(void) { retcon_io_commit(); }

static void init(void)
{
  if (node_count > 0) return;
  terminal = (struct handle){ MAGIC, new_written(NULL), 0, 1, 1, 0, -1 };
  atexit(commit_at_exit);
}

static struct handle *new_handle(struct node *n, int writable)
{
  struct handle *h = malloc(sizeof *h);
  if (!h) fail("out of memory", NULL);
  *h = (struct handle){ MAGIC, n, 0, 1, writable, 0, (int)handle_count };
  handles = xrealloc(handles, (handle_count + 1) * sizeof *handles);
  handles[handle_count++] = h;
  return h;
}

/* The virtual stream of [f], or NULL for a stream of stdio */
static struct handle *virtual(FILE *f)
{
  if (f == stdout) {
    init();
    return &terminal;
  }
  struct handle *h = (struct handle *)f;
  return h && h->magic == MAGIC ? h : NULL;
}

/* Paths are compared without their leading ./ */
static const char *relative(const char *p)
{
  while (p[0] == '.' && p[1] == '/')
    for (p += 2; *p == '/'; p++) ;
  return p;
}

static int same_path(const char *a, const char *b)
{
  return strcmp(relative(a), relative(b)) == 0;
}

static struct binding *binding_of(const char *path)
{
  for (size_t i = 0; i < binding_count; i++)
    if (same_path(bindings[i].path, path)) return &bindings[i];
  return NULL;
}

int retcon_io_written(const char *path)
{
  return binding_of(path) != NULL;
}

/* The contents of [path]: written, or read from disk */
static struct node *contents(const char *path)
{
  struct binding *b = binding_of(path);
  if (b) return b->node;
  for (size_t i = 0; i < disk_count; i++)
    if (same_path(disk[i]->path, path)) return disk[i];
  FILE *f = fopen(path, "rb");
  if (!f) return NULL;
  struct stat st;
  if (fstat(fileno(f), &st) != 0 || S_ISDIR(st.st_mode)) {
    fclose(f);
    errno = EISDIR;
    return NULL;
  }
  struct node *n = calloc(1, sizeof *n);
  if (!n) fail("out of memory", NULL);
  n->mtime = st.st_mtime;
  n->cap = S_ISREG(st.st_mode) ? st.st_size : 0;
  n->data = xrealloc(NULL, n->cap);
  for (;;) {
    if (n->size == n->cap) {
      n->cap = 2 * n->cap + 4096;
      n->data = xrealloc(n->data, n->cap);
    }
    size_t r = fread(n->data + n->size, 1, n->cap - n->size, f);
    if (r == 0) break;
    n->size += r;
  }
  fclose(f);
  n->path = xstrdup(path);
  n->id = hash_string(path);
  disk = xrealloc(disk, (disk_count + 1) * sizeof *disk);
  disk[disk_count++] = n;
  return n;
}

/* Bind [path] to a new written file */
static struct node *create(const char *path)
{
  struct node *n = new_written(path);
  struct binding *b = binding_of(path);
  if (!b) {
    bindings = xrealloc(bindings, (binding_count + 1) * sizeof *bindings);
    b = &bindings[binding_count++];
  }
  b->path = n->path;
  b->node = n;
  return n;
}

/* The bytes overwritten while a checkpoint is live, restored by the
   backtracks */
struct undo {
  struct node *node;
  size_t offset, len;
  unsigned char *old;
};
static struct undo *undos;
static size_t undo_count;

static void append(struct node *n, const void *data, size_t len)
{
  if (n->size + len > n->cap) {
    n->cap = n->size + len > 2 * n->cap ? n->size + len : 2 * n->cap;
    n->data = xrealloc(n->data, n->cap);
  }
  memcpy(n->data + n->size, data, len);
  n->size += len;
}

/* Write at the position of [h] */
static void put(struct handle *h, const void *data, size_t len)
{
  struct node *n = h->node;
  if (h == &terminal || h->pos == n->size) {
    append(n, data, len);
    h->pos = n->size;
    return;
  }
  size_t over = n->size - h->pos < len ? n->size - h->pos : len;
  if (retcon_trail_depth() > 0) {
    unsigned char *old = xrealloc(NULL, over);
    memcpy(old, n->data + h->pos, over);
    undos = xrealloc(undos, (undo_count + 1) * sizeof *undos);
    undos[undo_count++] = (struct undo){ n, h->pos, over, old };
  }
  memcpy(n->data + h->pos, data, over);
  n->overwrites++;
  n->dirty = 1;
  h->pos += over;
  if (over < len) {
    append(n, (const char *)data + over, len - over);
    h->pos = n->size;
  }
}

/* Streams */

FILE *retcon_io_fopen(const char *path, const char *mode)
{
  init();
  int plus = strchr(mode, '+') != NULL;
  if (plus) fail("unsupported mode of fopen: ", mode);
  if (mode[0] == 'r') {
    struct node *n = contents(path);
    return n ? (FILE *)new_handle(n, 0) : NULL;
  }
  if (mode[0] == 'w')
    return (FILE *)new_handle(create(path), 1);
  if (mode[0] == 'a') {
    struct node *old = contents(path);
    struct node *n = create(path);
    if (old) append(n, old->data, old->size);
    struct handle *h = new_handle(n, 1);
    h->pos = n->size;
    return (FILE *)h;
  }
  fail("unsupported mode of fopen: ", mode);
  return NULL;
}

int retcon_io_fd_data(int fd, const unsigned char **data, size_t *size, size_t *pos)
{
  if (fd < FD_BASE || (size_t)(fd - FD_BASE) >= handle_count) return 0;
  struct handle *h = handles[fd - FD_BASE];
  *data = h->node->data;
  *size = h->node->size;
  *pos = h->pos;
  return 1;
}

FILE *retcon_io_fd_handle(int fd)
{
  if (fd < FD_BASE || (size_t)(fd - FD_BASE) >= handle_count) return NULL;
  return (FILE *)handles[fd - FD_BASE];
}

/* Virtual handles have no buffer */
int retcon_io_setvbuf(FILE *f, char *buf, int mode, size_t n)
{
  return virtual(f) ? 0 : setvbuf(f, buf, mode, n);
}

/* The compartment runs in one thread */
void retcon_io_flockfile(FILE *f) { if (!virtual(f)) flockfile(f); }
void retcon_io_funlockfile(FILE *f) { if (!virtual(f)) funlockfile(f); }

/* The stream of a virtual handle is closed and a new one returned */
FILE *retcon_io_freopen(const char *path, const char *mode, FILE *f)
{
  struct handle *h = virtual(f);
  if (!h) return freopen(path, mode, f);
  if (!path) fail("unsupported freopen without a path", NULL);
  if (h == &terminal) fail("unsupported freopen of the terminal", NULL);
  retcon_io_fclose(f);
  return retcon_io_fopen(path, mode);
}

int retcon_io_fclose(FILE *f)
{
  struct handle *h = virtual(f);
  if (!h) return fclose(f);
  if (h == &terminal) return 0;
  if (!h->open) fail("closing a closed stream", NULL);
  h->open = 0;
  return 0;
}

size_t retcon_io_fread(void *data, size_t size, size_t n, FILE *f)
{
  retcon_trail_store(data, size * n);
  struct handle *h = virtual(f);
  if (!h) return fread(data, size, n, f);
  if (size == 0 || n == 0) return 0;
  size_t left = h->pos < h->node->size ? h->node->size - h->pos : 0;
  size_t count = left / size < n ? left / size : n;
  if (count < n) h->eof = 1;
  memcpy(data, h->node->data + h->pos, count * size);
  h->pos += count * size;
  /* a partial element is read too, as by stdio */
  if (count < n && left % size) {
    memcpy((char *)data + count * size, h->node->data + h->pos, left % size);
    h->pos += left % size;
  }
  return count;
}

size_t retcon_io_fwrite(const void *data, size_t size, size_t n, FILE *f)
{
  struct handle *h = virtual(f);
  if (!h) return fwrite(data, size, n, f);
  if (!h->writable || !h->open) fail("writing to a stream not open for writing", NULL);
  put(h, data, size * n);
  if (h == &terminal && retcon_trail_depth() == 0) {
    /* no checkpoint can revert it */
    fwrite(terminal.node->data + terminal_committed, 1,
           terminal.node->size - terminal_committed, stdout);
    terminal_committed = terminal.node->size;
  }
  return n;
}

int retcon_io_fgetc(FILE *f)
{
  struct handle *h = virtual(f);
  if (!h) return fgetc(f);
  if (h->writable) return EOF;
  if (h->pos >= h->node->size) {
    h->eof = 1;
    return EOF;
  }
  return h->node->data[h->pos++];
}

int retcon_io_getc(FILE *f) { return retcon_io_fgetc(f); }

int retcon_io_ungetc(int c, FILE *f)
{
  struct handle *h = virtual(f);
  if (!h) return ungetc(c, f);
  /* only the last character read can be pushed back */
  if (c == EOF || h->pos == 0 || h->node->data[h->pos - 1] != (unsigned char)c)
    return EOF;
  h->pos--;
  h->eof = 0;
  return c;
}

char *retcon_io_fgets(char *s, int n, FILE *f)
{
  retcon_trail_store(s, n > 0 ? n : 0);
  struct handle *h = virtual(f);
  if (!h) return fgets(s, n, f);
  int k = 0;
  while (k < n - 1) {
    int c = retcon_io_fgetc(f);
    if (c == EOF) break;
    s[k++] = c;
    if (c == '\n') break;
  }
  if (k == 0 && n > 1) return NULL;
  s[k] = 0;
  return s;
}

int retcon_io_fputc(int c, FILE *f)
{
  if (!virtual(f)) return fputc(c, f);
  unsigned char b = c;
  retcon_io_fwrite(&b, 1, 1, f);
  return b;
}

int retcon_io_putc(int c, FILE *f) { return retcon_io_fputc(c, f); }
int retcon_io_putchar(int c) { return retcon_io_fputc(c, stdout); }

int retcon_io_fputs(const char *s, FILE *f)
{
  if (!virtual(f)) return fputs(s, f);
  retcon_io_fwrite(s, 1, strlen(s), f);
  return 0;
}

int retcon_io_puts(const char *s)
{
  retcon_io_fputs(s, stdout);
  return retcon_io_fputc('\n', stdout);
}

int retcon_io_vfprintf(FILE *f, const char *fmt, va_list ap)
{
  if (!virtual(f)) return vfprintf(f, fmt, ap);
  char buf[1024];
  va_list aq;
  va_copy(aq, ap);
  int n = vsnprintf(buf, sizeof buf, fmt, ap);
  if (n >= (int)sizeof buf) {
    char *p = malloc(n + 1);
    if (!p) fail("out of memory", NULL);
    vsnprintf(p, n + 1, fmt, aq);
    retcon_io_fwrite(p, 1, n, f);
    free(p);
  } else if (n > 0)
    retcon_io_fwrite(buf, 1, n, f);
  va_end(aq);
  return n;
}

int retcon_io_fprintf(FILE *f, const char *fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
  int n = retcon_io_vfprintf(f, fmt, ap);
  va_end(ap);
  return n;
}

int retcon_io_vprintf(const char *fmt, va_list ap) { return retcon_io_vfprintf(stdout, fmt, ap); }

int retcon_io_printf(const char *fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
  int n = retcon_io_vfprintf(stdout, fmt, ap);
  va_end(ap);
  return n;
}

int retcon_io_fflush(FILE *f)
{
  struct handle *h = f ? virtual(f) : NULL;
  if (!h) return fflush(f);
  if (h == &terminal && retcon_trail_depth() == 0) {
    fwrite(terminal.node->data + terminal_committed, 1,
           terminal.node->size - terminal_committed, stdout);
    terminal_committed = terminal.node->size;
    return fflush(stdout);
  }
  return 0;
}


int retcon_io_fseeko64(FILE *f, int64_t offset, int whence)
{
  struct handle *h = virtual(f);
  if (!h) return system_fseek64(f, offset, whence);
  if (h == &terminal) {
    errno = ESPIPE;
    return -1;
  }
  int64_t base = whence == SEEK_SET ? 0 : whence == SEEK_CUR ? (int64_t)h->pos : (int64_t)h->node->size;
  /* written files have no holes */
  if (base + offset < 0 || (h->writable && base + offset > (int64_t)h->node->size)) {
    errno = EINVAL;
    return -1;
  }
  h->pos = base + offset;
  h->eof = 0;
  return 0;
}

int retcon_io_fseeko(FILE *f, off_t offset, int whence) { return retcon_io_fseeko64(f, offset, whence); }
int retcon_io_fseek(FILE *f, long offset, int whence) { return retcon_io_fseeko64(f, offset, whence); }

int64_t retcon_io_ftello64(FILE *f)
{
  struct handle *h = virtual(f);
  if (!h) return system_ftell64(f);
  return h == &terminal ? (int64_t)h->node->size : (int64_t)h->pos;
}

off_t retcon_io_ftello(FILE *f) { return retcon_io_ftello64(f); }
long retcon_io_ftell(FILE *f) { return retcon_io_ftello64(f); }
void retcon_io_rewind(FILE *f) { if (!virtual(f)) rewind(f); else retcon_io_fseeko(f, 0, SEEK_SET); }

int retcon_io_feof(FILE *f)
{
  struct handle *h = virtual(f);
  return h ? h->eof : feof(f);
}

int retcon_io_ferror(FILE *f) { return virtual(f) ? 0 : ferror(f); }

void retcon_io_clearerr(FILE *f)
{
  struct handle *h = virtual(f);
  if (h) h->eof = 0; else clearerr(f);
}

int retcon_io_fileno(FILE *f)
{
  struct handle *h = virtual(f);
  if (!h) return fileno(f);
  return h == &terminal ? fileno(stdout) : FD_BASE + h->index;
}

int retcon_io_fstat(int fd, struct stat *st)
{
  retcon_trail_store(st, sizeof *st);
  if (fd < FD_BASE) return fstat(fd, st);
  if ((size_t)(fd - FD_BASE) >= handle_count) {
    errno = EBADF;
    return -1;
  }
  struct node *n = handles[fd - FD_BASE]->node;
  memset(st, 0, sizeof *st);
  st->st_mode = S_IFREG | 0644;
  st->st_size = n->size;
  st->st_mtime = n->mtime;
  st->st_nlink = 1;
  return 0;
}

int retcon_io_fstat64(int fd, struct stat64 *st)
{
  retcon_trail_store(st, sizeof *st);
  if (fd < FD_BASE) return fstat64(fd, st);
  struct stat s;
  int r = retcon_io_fstat(fd, &s);
  if (r != 0) return r;
  memset(st, 0, sizeof *st);
  st->st_mode = s.st_mode;
  st->st_size = s.st_size;
  st->st_mtime = s.st_mtime;
  st->st_nlink = s.st_nlink;
  return 0;
}

/* The clock */

static int clock_fixed;
static struct timeval clock_value;

void retcon_io_set_clock(const struct timeval *tv)
{
  clock_fixed = tv != NULL;
  if (tv) clock_value = *tv;
}

int retcon_io_gettimeofday(struct timeval *tv, void *tz)
{
  retcon_trail_store(tv, sizeof *tv);
  if (!clock_fixed) return gettimeofday(tv, tz);
  *tv = clock_value;
  return 0;
}

time_t retcon_io_time(time_t *t)
{
  if (t) retcon_trail_store(t, sizeof *t);
  time_t r = clock_fixed ? clock_value.tv_sec : time(NULL);
  if (t) *t = r;
  return r;
}

int retcon_io_clock_gettime(clockid_t clock, struct timespec *ts)
{
  retcon_trail_store(ts, sizeof *ts);
  if (!clock_fixed || clock != CLOCK_REALTIME) return clock_gettime(clock, ts);
  ts->tv_sec = clock_value.tv_sec;
  ts->tv_nsec = clock_value.tv_usec * 1000;
  return 0;
}

/* Commit */

int retcon_io_commit(void)
{
  init();
  int status = 0;
  if (committed_count < binding_count) {
    committed = xrealloc(committed, binding_count * sizeof *committed);
    committed_sizes = xrealloc(committed_sizes, binding_count * sizeof *committed_sizes);
  }
  for (size_t i = 0; i < binding_count; i++) {
    struct node *n = bindings[i].node;
    if (i < committed_count && committed[i].node == n && committed_sizes[i] == n->size
        && !n->dirty)
      continue;
    n->dirty = 0;
    FILE *f = fopen(n->path, "wb");
    if (!f || fwrite(n->data, 1, n->size, f) != n->size) status = -1;
    if (f && fclose(f) != 0) status = -1;
    committed[i] = bindings[i];
    committed_sizes[i] = n->size;
  }
  committed_count = binding_count;
  fwrite(terminal.node->data + terminal_committed, 1,
         terminal.node->size - terminal_committed, stdout);
  terminal_committed = terminal.node->size;
  fflush(stdout);
  return status;
}

/* Inspection */

unsigned long long retcon_io_hash(void)
{
  init();
  uint64_t h = 1469598103934665603ull;
#define MIX(x) (h = ((h ^ (uint64_t)(x)) * 1099511628211ull), h ^= h >> 29)
  for (size_t i = 0; i < node_count; i++) {
    MIX(nodes[i]->size);
    MIX(nodes[i]->overwrites);
  }
  for (size_t i = 0; i < handle_count; i++) {
    MIX(handles[i]->node->id);
    MIX(handles[i]->pos);
    MIX(handles[i]->open | handles[i]->eof << 1);
  }
  for (size_t i = 0; i < binding_count; i++) {
    MIX(hash_string(bindings[i].path));
    MIX(bindings[i].node->id);
  }
#undef MIX
  return h;
}

void retcon_io_dump(FILE *out)
{
  init();
  for (size_t i = 0; i < node_count; i++)
    fprintf(out, "file %zu: %s, %zu bytes\n", i, nodes[i]->path ? nodes[i]->path : "(terminal)",
            nodes[i]->size);
  for (size_t i = 0; i < handle_count; i++)
    fprintf(out, "handle %zu: %s, at %zu%s%s\n", i, handles[i]->node->path,
            handles[i]->pos, handles[i]->open ? "" : ", closed", handles[i]->eof ? ", at eof" : "");
}

/* Checkpoints */

struct saved {
  size_t node_count, handle_count, binding_count, undo_count;
  size_t *sizes;
  struct { size_t pos; int open, eof; } *handles;
  struct binding *bindings;
};

static void *save(void)
{
  init();
  struct saved *s = malloc(sizeof *s);
  if (!s) fail("out of memory", NULL);
  s->node_count = node_count;
  s->handle_count = handle_count;
  s->binding_count = binding_count;
  s->undo_count = undo_count;
  s->sizes = xrealloc(NULL, node_count * sizeof *s->sizes);
  for (size_t i = 0; i < node_count; i++) s->sizes[i] = nodes[i]->size;
  s->handles = xrealloc(NULL, handle_count * sizeof *s->handles);
  for (size_t i = 0; i < handle_count; i++) {
    s->handles[i].pos = handles[i]->pos;
    s->handles[i].open = handles[i]->open;
    s->handles[i].eof = handles[i]->eof;
  }
  s->bindings = xrealloc(NULL, binding_count * sizeof *s->bindings);
  memcpy(s->bindings, bindings, binding_count * sizeof *bindings);
  return s;
}

static void restore(void *p)
{
  struct saved *s = p;
  while (undo_count > s->undo_count) {
    struct undo *u = &undos[--undo_count];
    memcpy(u->node->data + u->offset, u->old, u->len);
    u->node->overwrites--;
    u->node->dirty = 1;
    free(u->old);
  }
  for (size_t i = s->handle_count; i < handle_count; i++) {
    handles[i]->magic = 0;
    free(handles[i]);
  }
  handle_count = s->handle_count;
  for (size_t i = 0; i < handle_count; i++) {
    handles[i]->pos = s->handles[i].pos;
    handles[i]->open = s->handles[i].open;
    handles[i]->eof = s->handles[i].eof;
  }
  for (size_t i = s->node_count; i < node_count; i++) {
    free(nodes[i]->path);
    free(nodes[i]->data);
    free(nodes[i]);
  }
  node_count = s->node_count;
  for (size_t i = 0; i < node_count; i++) nodes[i]->size = s->sizes[i];
  binding_count = s->binding_count;
  memcpy(bindings, s->bindings, binding_count * sizeof *bindings);
  /* the committed nodes are never released: no checkpoint was live */
}

static void release(void *p)
{
  struct saved *s = p;
  free(s->sizes);
  free(s->handles);
  free(s->bindings);
  free(s);
}

static void settled(void)
{
  for (size_t i = 0; i < undo_count; i++) free(undos[i].old);
  undo_count = 0;
  retcon_io_commit();
}

void retcon_io_attach(void)
{
  static const struct retcon_trail_outside outside = { save, restore, release, settled };
  init();
  retcon_trail_attach(&outside);
}
