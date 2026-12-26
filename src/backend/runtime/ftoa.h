#ifndef RSC_FPFMT_USCALEC_FTOA_H
#define RSC_FPFMT_USCALEC_FTOA_H

#include <stdint.h>

void Format(char *dst, uint64_t d, int p, int nd);

void short1(char *dst, double f);

double Parse(uint64_t d, int p);

#endif /* RSC_FPFMT_USCALEC_FTOA_H */
