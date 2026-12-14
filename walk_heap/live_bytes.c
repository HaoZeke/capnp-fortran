#if defined(__clang__)
#  if defined(__has_feature)
#    if __has_feature(address_sanitizer)
#      define CAPNP_ASAN_BUILD 1
#    endif
#  endif
#endif
#if defined(__SANITIZE_ADDRESS__)
#  define CAPNP_ASAN_BUILD 1
#endif

/* Requested bytes passed to the allocator, minus requested bytes passed
   to the deallocator. An address sanitizer compiled into this file, or
   already loaded in the process, owns malloc. capnp_live_bytes then
   reads that sanitizer's allocated-byte counter. */
#include <limits.h>
#include <stddef.h>
#include <stdint.h>

#if defined(CAPNP_ASAN_BUILD)

size_t __sanitizer_get_current_allocated_bytes(void);

int64_t capnp_live_bytes(void)
{
    return (int64_t)__sanitizer_get_current_allocated_bytes();
}

#elif !defined(__GLIBC__)

/* The counter forwards to glibc's __libc_* entry points. Without them
   it never moves, and walk_heap exits 77. */
int64_t capnp_live_bytes(void)
{
    return 0;
}

#else

#include <stdatomic.h>

extern void *__libc_malloc(size_t);
extern void __libc_free(void *);
extern void *__libc_calloc(size_t, size_t);
extern void *__libc_realloc(void *, size_t);

void *__interceptor_malloc(size_t) __attribute__((weak));
void __interceptor_free(void *) __attribute__((weak));
void *__interceptor_calloc(size_t, size_t) __attribute__((weak));
void *__interceptor_realloc(void *, size_t) __attribute__((weak));
size_t __sanitizer_get_current_allocated_bytes(void) __attribute__((weak));

struct slot {
    uintptr_t key;
    size_t n;
};

/* Threads take this flag with a C11 atomic test-and-set. */
static atomic_flag spinning = ATOMIC_FLAG_INIT;
static __thread int resolving;
static __thread int booting;
static int64_t live;
static struct slot *tab;
static size_t cap;
static size_t used;
static size_t marks;
static char boot[262144];
static _Atomic size_t boot_used;

static void lock(void)
{
    while (atomic_flag_test_and_set(&spinning)) {
    }
}

static void unlock(void)
{
    atomic_flag_clear(&spinning);
}

static int from_boot(const void *p)
{
    const char *c = p;

    return c >= boot && c < boot + sizeof boot;
}

static void *boot_alloc(size_t n)
{
    size_t cur;
    size_t off;
    size_t nxt;

    cur = atomic_load_explicit(&boot_used, memory_order_relaxed);
    for (;;) {
        off = (cur + 15u) & ~(size_t)15u;
        if (n > sizeof boot || off > sizeof boot - n) {
            return 0;
        }
        nxt = off + n;
        if (atomic_compare_exchange_weak_explicit(
                &boot_used, &cur, nxt,
                memory_order_relaxed, memory_order_relaxed)) {
            return boot + off;
        }
    }
}

/* A boot block does not record its size. Copy n bytes, or up to the end
   of the boot buffer when that is closer. */
static void boot_copy(void *to, const void *from, size_t n)
{
    size_t room = (size_t)(boot + sizeof boot - (const char *)from);

    __builtin_memmove(to, from, n < room ? n : room);
}

static size_t mix(uintptr_t key)
{
    key >>= 4;
    key *= 11400714819323198485ull;
    return (size_t)key;
}

static int sanitizer_owns(void)
{
    return __sanitizer_get_current_allocated_bytes != 0
        && __interceptor_malloc != 0 && __interceptor_free != 0
        && __interceptor_calloc != 0 && __interceptor_realloc != 0;
}

static void grow(void)
{
    size_t ncap;
    struct slot *fresh;
    size_t i;

    ncap = cap == 0 ? 1024 : cap * 2;
    fresh = __libc_calloc(ncap, sizeof *fresh);
    if (!fresh) {
        return;
    }
    for (i = 0; i < cap; i++) {
        uintptr_t key = tab[i].key;
        size_t n;
        size_t j;
        size_t steps;

        if (key == 0 || key == 1) {
            continue;
        }
        n = tab[i].n;
        j = mix(key) & (ncap - 1);
        for (steps = 0; steps < ncap; steps++) {
            if (fresh[j].key == 0) {
                fresh[j].key = key;
                fresh[j].n = n;
                break;
            }
            j = (j + 1) & (ncap - 1);
        }
    }
    if (tab) {
        __libc_free(tab);
    }
    tab = fresh;
    cap = ncap;
    marks = used;
}

static void track(void *p, size_t n)
{
    uintptr_t key;
    size_t i;
    size_t steps;
    size_t tomb;

    if (!p) {
        return;
    }
    if (cap == 0 || marks * 2 >= cap) {
        grow();
    }
    if (cap == 0) {
        return;
    }
    key = (uintptr_t)p;
    i = mix(key) & (cap - 1);
    tomb = cap;
    for (steps = 0; steps < cap; steps++) {
        uintptr_t k = tab[i].key;

        if (k == key) {
            live -= (int64_t)tab[i].n;
            tab[i].n = n;
            live += (int64_t)n;
            return;
        }
        if (k == 0) {
            if (tomb != cap) {
                i = tomb;
            } else {
                marks++;
            }
            tab[i].key = key;
            tab[i].n = n;
            live += (int64_t)n;
            used++;
            return;
        }
        if (k == 1 && tomb == cap) {
            tomb = i;
        }
        i = (i + 1) & (cap - 1);
    }
    if (tomb == cap) {
        return;
    }
    tab[tomb].key = key;
    tab[tomb].n = n;
    live += (int64_t)n;
    used++;
}

static int untrack(void *p, size_t *was)
{
    uintptr_t key;
    size_t i;
    size_t steps;

    if (!p || cap == 0) {
        return 0;
    }
    key = (uintptr_t)p;
    i = mix(key) & (cap - 1);
    for (steps = 0; steps < cap; steps++) {
        uintptr_t k = tab[i].key;

        if (k == 0) {
            return 0;
        }
        if (k == key) {
            *was = tab[i].n;
            live -= (int64_t)tab[i].n;
            tab[i].key = 1;
            tab[i].n = 0;
            if (used > 0) {
                used--;
            }
            return 1;
        }
        i = (i + 1) & (cap - 1);
    }
    return 0;
}

/* Resolve libc and build the table before main. A malloc that libc makes
   while those symbols settle is served from the boot buffer. */
__attribute__((constructor)) static void live_ready(void)
{
    void *p;

    booting = 1;
    if (sanitizer_owns()) {
        booting = 0;
        return;
    }
    p = __libc_malloc(16);
    if (p) {
        __libc_free(p);
    }
    p = __libc_calloc(1, 16);
    if (p) {
        __libc_free(p);
    }
    p = __libc_realloc(0, 16);
    if (p) {
        __libc_free(p);
    }
    if (cap == 0) {
        grow();
    }
    booting = 0;
}

void *malloc(size_t n)
{
    void *p;

    if (resolving) {
        return boot_alloc(n);
    }
    if (booting) {
        return boot_alloc(n);
    }
    booting = 1;
    if (sanitizer_owns()) {
        booting = 0;
        resolving = 1;
        p = __interceptor_malloc(n);
        resolving = 0;
        return p;
    }
    p = __libc_malloc(n);
    if (p) {
        lock();
        track(p, n);
        unlock();
    }
    booting = 0;
    return p;
}

void free(void *p)
{
    size_t was;

    if (!p || resolving || from_boot(p)) {
        return;
    }
    if (booting) {
        __libc_free(p);
        return;
    }
    if (sanitizer_owns()) {
        resolving = 1;
        __interceptor_free(p);
        resolving = 0;
        return;
    }
    lock();
    untrack(p, &was);
    unlock();
    __libc_free(p);
}

void *calloc(size_t a, size_t b)
{
    void *p;
    size_t n;

    if (resolving || booting) {
        if (a != 0 && b > SIZE_MAX / a) {
            return 0;
        }
        p = boot_alloc(a * b);
        if (p && a != 0 && b != 0) {
            __builtin_memset(p, 0, a * b);
        }
        return p;
    }
    booting = 1;
    if (sanitizer_owns()) {
        booting = 0;
        resolving = 1;
        p = __interceptor_calloc(a, b);
        resolving = 0;
        return p;
    }
    if (a != 0 && b > SIZE_MAX / a) {
        booting = 0;
        return __libc_calloc(a, b);
    }
    n = a * b;
    p = __libc_calloc(a, b);
    if (p) {
        lock();
        track(p, n);
        unlock();
    }
    booting = 0;
    return p;
}

void *realloc(void *p, size_t n)
{
    void *q;
    size_t was;
    int held;

    if (resolving || booting) {
        q = boot_alloc(n);
        if (q && from_boot(p)) {
            boot_copy(q, p, n);
        }
        return q;
    }
    if (from_boot(p)) {
        q = malloc(n);
        if (q) {
            boot_copy(q, p, n);
        }
        return q;
    }
    booting = 1;
    if (sanitizer_owns()) {
        booting = 0;
        resolving = 1;
        q = __interceptor_realloc(p, n);
        resolving = 0;
        return q;
    }
    /* Untrack p before libc releases it. Once released, another thread
       can receive the same address and track it. */
    was = 0;
    lock();
    held = untrack(p, &was);
    unlock();
    q = __libc_realloc(p, n);
    if (!q) {
        if (held && n != 0) {
            lock();
            track(p, was);
            unlock();
        }
        booting = 0;
        return 0;
    }
    lock();
    track(q, n);
    unlock();
    booting = 0;
    return q;
}

int64_t capnp_live_bytes(void)
{
    int64_t n;

    if (sanitizer_owns()) {
        return (int64_t)__sanitizer_get_current_allocated_bytes();
    }
    lock();
    n = live;
    unlock();
    return n;
}

#endif
