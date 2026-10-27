#include "include/guarded.h"
#include "include/guarded.h"
#include "include/once.h"
#include "include/once.h"
#include <level.h>
#define HEADER(name) #name
#include HEADER(include/once.h)
#define ANGLED <guarded.h>
#include ANGLED
int done;
