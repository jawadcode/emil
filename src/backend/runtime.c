#include <stdio.h>

/* These wrappers are required because C is a dumb language and a bunch of libc
   implementations define stdin and stdout to be macros */

FILE *emil_runtime__stdin  = NULL;
FILE *emil_runtime__stdout = NULL;

void emil_runtime__init(void) {
    emil_runtime__stdin  = stdin;
    emil_runtime__stdout = stdout;
}
