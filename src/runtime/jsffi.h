/*
 * The JavaScript FFI of the emscripten target: what eval.c uses of jsffi.c.
 * Included by eval.c near the top; jsffi.c itself is included further down,
 * since it needs the evaluator's internals.
 */
/* JavaScript values referenced by JSVal handles are only released by the GC
 * finalizers, so a GC is forced after this many new handles even if the heap
 * is not full (a large heap could otherwise keep them alive for a long time).
 * Only eng_gc_check tests this; the GCCHECK in the core of evali does not.  That is
 * fine: JSVals are only made outside the core (by foreign calls and in evalprimop),
 * and the next eng_gc_check there forces the GC. */
#define JSVAL_GC_LIMIT 100000

/* The slice of a callback: it is not preempted, see run_callback(). */
#define CALLBACK_SLICE 1000000000

/* NODEPTR is defined further down in eval.c; it is union NodePtr. */
struct engine;
struct mthread;
union NodePtr;
static void js_init(void);
static int js_enter_main(int argc, char **argv, const uint8_t *comb, int comblen);
static int js_suspend(struct engine *eng);
static void report_callback_exn(struct engine *eng, union NodePtr exn);
static union NodePtr js_await(struct engine *eng, int kind, int prom);
static void js_ffe_eval(struct engine *eng);
static void js_throwto(struct engine *eng, struct mthread *mt, union NodePtr exn);
static void js_yield(struct engine *eng);
static void js_main_done(struct engine *eng);
