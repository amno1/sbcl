/* Load libm when it is first needed, not at every start.
 *
 * The runtime doesn't link libm, because loading it makes every process slower
 * to start. Until one of the functions below is called, its linkage table entry
 * points to a stub here. The first call loads libm and points the entries at
 * the real functions. Looking up any other name which isn't found also loads
 * libm, so the rest of its functions link as before.
 */
#define _GNU_SOURCE /* for RTLD_DEFAULT */
#include <dlfcn.h>
#include <pthread.h>
#include <string.h>

#include "genesis/sbcl.h"
#include "runtime.h"
#include "interr.h"
#include "interrupt.h"
#include "libm-lazy.h"

/* The libm functions which SBCL itself refers to, by their signature. */
#define LIBM_FUNCTIONS(UNARY, BINARY, UNARY_FLOAT)                          \
    UNARY(acos) UNARY(acosh) UNARY(asin) UNARY(asinh) UNARY(atan)           \
    UNARY(atanh) UNARY(ceil) UNARY(cos) UNARY(cosh) UNARY(exp)              \
    UNARY(floor) UNARY(log) UNARY(log10) UNARY(log1p) UNARY(log2)           \
    UNARY(sin) UNARY(sinh) UNARY(tan) UNARY(tanh) UNARY(trunc)              \
    BINARY(atan2) BINARY(hypot) BINARY(pow)                                 \
    UNARY_FLOAT(ceilf) UNARY_FLOAT(floorf) UNARY_FLOAT(truncf)

#define INDEX(name) LIBM_##name,
enum { LIBM_FUNCTIONS(INDEX, INDEX, INDEX) LIBM_COUNT };

static void* real_function(int which);

#define UNARY(name)                                                 \
    static double lazy_##name(double x) {                           \
        return ((double (*)(double))real_function(LIBM_##name))(x); \
    }
#define BINARY(name)                                                \
    static double lazy_##name(double x, double y) {                 \
        return ((double (*)(double, double))                        \
                real_function(LIBM_##name))(x, y);                  \
    }
#define UNARY_FLOAT(name)                                           \
    static float lazy_##name(float x) {                             \
        return ((float (*)(float))real_function(LIBM_##name))(x);   \
    }
LIBM_FUNCTIONS(UNARY, BINARY, UNARY_FLOAT)

#define ENTRY(name) { #name, (void*)lazy_##name },
static const struct { char* name; void* stub; } functions[LIBM_COUNT] = {
    LIBM_FUNCTIONS(ENTRY, ENTRY, ENTRY)
};

static void* found[LIBM_COUNT];
static pthread_once_t loaded = PTHREAD_ONCE_INIT;

/* Point the linkage table entries which hold a stub straight into libm. This
 * does nothing while libm isn't loaded. */
void libm_redirect_entries(void)
{
    int index, i;
    for (index = 0; index < alien_linkage_table_n_prelinked; ++index)
        for (i = 0; i < LIBM_COUNT; ++i)
            if (found[i])
                arch_redirect_linkage_table_entry(index, functions[i].stub,
                                                  found[i]);
}

static void load(void)
{
    int i;
    sigset_t old;
    /* A handler which calls into libm mustn't run while it is being loaded. */
    block_deferrable_signals(&old);
    /* This can fail where the C library has these functions itself. */
    dlopen("libm.so.6", RTLD_NOW | RTLD_GLOBAL);
    for (i = 0; i < LIBM_COUNT; ++i)
        found[i] = dlsym(RTLD_DEFAULT, functions[i].name);
    libm_redirect_entries();
    thread_sigmask(SIG_SETMASK, &old, 0);
}

void libm_load(void)
{
    pthread_once(&loaded, load);
}

static void* real_function(int which)
{
    libm_load();
    if (!found[which]) lose("Can't find %s", functions[which].name);
    return found[which];
}

/* The stub for NAME, or zero if it isn't one of the functions above. */
void* libm_stub(char* name)
{
    int i;
    for (i = 0; i < LIBM_COUNT; ++i)
        if (!strcmp(name, functions[i].name)) return functions[i].stub;
    return 0;
}

/* The address for NAME, which a lookup didn't find, or zero. */
void* libm_address(char* name)
{
    void* stub = libm_stub(name);
    if (stub) return stub;
    libm_load();
    return dlsym(RTLD_DEFAULT, name);
}
