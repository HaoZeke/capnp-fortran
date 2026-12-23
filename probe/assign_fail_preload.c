/* Fail the unpooled-block duplicate inside capnp_message_assign.
   capnp_bytes_realloc calls realloc. A request of ASSIGN_FAIL_NBYTES
   returns NULL so the copy fails after the descriptor copy and before
   every later unpooled segment has been duplicated. Other sizes pass
   through. assign_fail_armed is the probe's runtime check that this
   object is actually loaded. */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <stddef.h>
#include <stdint.h>

enum { ASSIGN_FAIL_NBYTES = 123456789 };

int assign_fail_armed(void)
{
    return 1;
}

void *realloc(void *p, size_t n)
{
    static void *(*real_realloc)(void *, size_t) = 0;
    if (n == (size_t)ASSIGN_FAIL_NBYTES)
        return 0;
    if (!real_realloc)
        real_realloc = (void *(*)(void *, size_t))dlsym(RTLD_NEXT, "realloc");
    return real_realloc(p, n);
}
