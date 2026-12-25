/* Fail the unpooled-block duplicate inside capnp_message_assign.
   duplicate_unpooled_bytes allocates the loose array with Fortran
   ALLOCATE. That request is malloc of ASSIGN_FAIL_NBYTES on gfortran,
   flang, and LFortran 0.71. calloc and realloc are hooked as well, so a
   runtime that zeros or resizes through those entries fails the same
   request. Other sizes pass through. assign_fail_armed is the probe's
   runtime check that this object is actually loaded.
   With ASSIGN_FAIL_AT=n set, the n-th malloc, calloc, or realloc made
   between assign_fail_arm(1) and assign_fail_arm(0) fails as well.
   assign_fail_hit reports whether that request was reached. */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>

enum { ASSIGN_FAIL_NBYTES = 123456789 };

static int armed, seen, hit, fail_at;

int assign_fail_armed(void)
{
    return 1;
}

int assign_fail_arm(int on)
{
    const char *e;
    if (on) {
        e = getenv("ASSIGN_FAIL_AT");
        fail_at = e ? atoi(e) : 0;
        seen = 0;
        hit = 0;
    }
    armed = on;
    return 1;
}

int assign_fail_hit(void)
{
    return hit;
}

static int fail_count(void)
{
    if (!armed || fail_at <= 0)
        return 0;
    if (++seen != fail_at)
        return 0;
    hit = 1;
    return 1;
}

static int fail_size(size_t n)
{
    return n == (size_t)ASSIGN_FAIL_NBYTES;
}

static int fail_product(size_t a, size_t b)
{
    if (a != 0 && b > SIZE_MAX / a)
        return 0;
    return fail_size(a * b);
}

void *malloc(size_t n)
{
    static void *(*real_malloc)(size_t) = 0;
    if (fail_count() || fail_size(n))
        return 0;
    if (!real_malloc)
        real_malloc = (void *(*)(size_t))dlsym(RTLD_NEXT, "malloc");
    return real_malloc(n);
}

void *calloc(size_t a, size_t b)
{
    static void *(*real_calloc)(size_t, size_t) = 0;
    if (fail_count() || fail_product(a, b))
        return 0;
    if (!real_calloc)
        real_calloc = (void *(*)(size_t, size_t))dlsym(RTLD_NEXT, "calloc");
    return real_calloc(a, b);
}

void *realloc(void *p, size_t n)
{
    static void *(*real_realloc)(void *, size_t) = 0;
    if (fail_count() || fail_size(n))
        return 0;
    if (!real_realloc)
        real_realloc = (void *(*)(void *, size_t))dlsym(RTLD_NEXT, "realloc");
    return real_realloc(p, n);
}
