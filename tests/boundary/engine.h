/* A header of the compartment, that the driver includes too */
extern int counter;
int run(const char *name);
void bump(void);
/* a helper: it reads compartment state */
static inline int doubled(void) { return 2 * counter; }
/* not a helper: it does not use the compartment */
static inline int square(int x) { return x * x; }
