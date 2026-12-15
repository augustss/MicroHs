#include <stdint.h>
#include "mhsffi.h"

int fc_threads(void);
int fc_init(void);
int fc_other_cb(void);
double fc_values(intptr_t i, uintptr_t w, int64_t i64, uint64_t w64, double d, float f, int *p);
int fc_block_cb(int n);
int fc_ping(int n);
int fc_par(int i);
int fc_apply_sp(uintptr_t sp);
int fc_errno_cb(int e_to_hs, int e_from_hs);
int fc_deadlock_cb(void);
int fc_ext_pthread(int n);
int fc_unsafe_cb(int n);
