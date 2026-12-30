#ifndef EMIL_RUNTIME_H
#define EMIL_RUNTIME_H

#include <stdint.h>
#include <stdio.h>

extern FILE *emil_runtime__stdin;
extern FILE *emil_runtime__stdout;
extern FILE *emil_runtime__stderr;

void emil_runtime__init(void);

void emil_runtime__write_int(FILE *stream, int64_t number);

void emil_runtime__write_real(FILE *stream, double number);

void emil_runtime__write_string(FILE *stream, const uint8_t *data, const size_t len);

void emil_runtime__write_newline(FILE *stream);

#endif /* EMIL_RUNTIME_H */
