/* outside of the kernel: uses it and defines some of its primitives */
int run(const char *name);
void bump(void);
extern int counter;
int verbosity = 1;
void log_message(const char *fmt, ...) { (void)fmt; }
int main(void) { counter = 10; bump(); return run("x") + counter; }
