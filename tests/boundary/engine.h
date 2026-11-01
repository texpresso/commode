/* A header of the kernel, that the driver includes too */
extern int counter;
int run(const char *name);
void bump(void);
/* a helper: it reads kernel state */
static inline int doubled(void) { return 2 * counter; }
/* not a helper: it does not use the kernel */
static inline int square(int x) { return x * x; }
