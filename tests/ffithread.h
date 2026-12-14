#include <stdint.h>
int ft_threads(void);
int ft_init(void);
int ft_other(void);
int ft_wait(int);
void ft_release(int);
void ft_release_later(int);
int ft_inside(void);
double ft_sum(intptr_t, uintptr_t, int64_t, uint64_t, double, float);
float ft_half(float);
void *ft_next(void *);
void ft_store(int *, int);
int ft_fail(int);
int ft_errno(int);
int ft_twice(int);
/* A function pointer is passed as a FunPtr, which in C is a void (*)(void). */
typedef void (*ft_fun)(void);
int ft_apply(ft_fun, int);
ft_fun ft_pick(int);
