#include "io.h"
extern int counter;
void bump(void) { counter++; log_message("bump"); }
