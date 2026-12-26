#include "runtime.h"

int main(void) {
    emil_runtime__init();
    emil_runtime__write_int(emil_runtime__stdout, 1234100);
    return 0;
}
