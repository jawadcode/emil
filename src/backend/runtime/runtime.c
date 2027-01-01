#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "ftoa.h"

/* These variables are required because stdin/stdout/stderr are mandated by the
 * C standard to be macros, glibc *does* also have `extern FILE*` symbols for
 * all three, but we should try to be as portable as possible.
 */

FILE *emil_runtime__stdin  = NULL;
FILE *emil_runtime__stdout = NULL;
FILE *emil_runtime__stderr = NULL;

void emil_runtime__init(void) {
    emil_runtime__stdin  = stdin;
    emil_runtime__stdout = stdout;
    emil_runtime__stderr = stderr;
}

// Super naive
void emil_runtime__write_int(FILE *stream, int64_t number) {
    if (number < 0) fputc('-', stream);

    // Max 10^m such that <= n
    int64_t div = 1;
    while (number / div >= 10) div *= 10;
    do {
        uint64_t digit = number / div;
        fputc('0' + digit, stream);
        number %= div;
        div /= 10;
    } while (div != 0);
}

void emil_runtime__write_real(FILE *stream, double number) {
    // TODO: Modify ftoa.c to use fwrite directly rather than memcpying to an intermediary string
    // buffer
    char digits[64];
    short1(digits, number);
    fwrite(digits, sizeof(char), strlen(digits), stream);
}

void emil_runtime__write_bool(FILE *stream, bool b) { fputs(b ? "true" : "false", stream); }

void emil_runtime__write_char(FILE *stream, uint8_t chr) { fputc(chr, stream); }

void emil_runtime__write_string(FILE *stream, const uint8_t *data, const size_t len) {
    fwrite(data, sizeof(uint8_t), len, stream);
}

void emil_runtime__write_newline(FILE *stream) { fputc('\n', stream); }
