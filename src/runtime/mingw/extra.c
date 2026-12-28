#include <malloc.h>

static inline size_t mhs_malloc_size(void *p) { return _msize(p); }
#define MALLOC_SIZE mhs_malloc_size
