/* What the compartment needs from the outside world */
struct handle;
struct point { int x, y; };
struct stat_info { long size; int mode; };
typedef struct handle *handle_t;
handle_t open_file(const char *name);
int read_file(handle_t h, void *buf, unsigned long len);
int stat_file(const char *name, struct stat_info *st);
void log_message(const char *fmt, ...);
int distance(struct point p);
void sort(void *base, unsigned long n, unsigned long size,
          int (*compare)(const void *, const void *));
extern int verbosity;
_Noreturn void die(const char *msg);
void remove_all(void);
