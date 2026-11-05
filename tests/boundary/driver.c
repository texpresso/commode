/* outside of the compartment: uses it and defines some of its primitives */
#include "engine.h"
int verbosity = 1;
void log_message(const char *fmt, ...) { (void)fmt; }
int main(void) { counter = 10; bump(); return run("x") + doubled(); }
