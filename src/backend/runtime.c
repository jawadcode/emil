#include <stdio.h>

/* These wrappers are required because stdin/stdout/stderr are mandated by the
 * C standard to be macros, glibc *does* also have `extern FILE*` symbols for
 * all 3, but we should try to be portable here.
 */

FILE *emil_runtime__stdin  = NULL;
FILE *emil_runtime__stdout = NULL;
FILE *emil_runtime__stderr = NULL;

void emil_runtime__init(void) {
    emil_runtime__stdin  = stdin;
    emil_runtime__stdout = stdout;
    emil_runtime__stderr = stderr;
}
