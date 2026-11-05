/* the driver, ported to the interface of the compartment */
#include "compartment.h"
int verbosity = 1;
void log_message(const char *fmt, ...) { (void)fmt; }
int main(void) { compartment_set_counter(10); bump(); return run("x") + doubled(); }
