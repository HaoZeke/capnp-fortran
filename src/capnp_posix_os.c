/* Host values for the flags a non-blocking connect has to recognise.
   The numeric values are not the same on every Unix. */
/* MSG_NOSIGNAL is a glibc GNU extension. Feature-test it before any include
   so the send() path below can request EPIPE instead of SIGPIPE. */
#define _GNU_SOURCE
#include <errno.h>
#include <stddef.h>
#include <string.h>
#include <stdlib.h>
#include <stdint.h>
#include <sys/resource.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <sys/socket.h>

int capnp_posix_o_nonblock(void) { return O_NONBLOCK; }

int capnp_posix_eintr(void) { return EINTR; }

int capnp_posix_einprogress(void) { return EINPROGRESS; }

/* send() that reports a closed peer as EPIPE instead of raising SIGPIPE,
   which would end the process. */
long capnp_posix_send(int fd, const void *buf, size_t n)
{
#ifdef MSG_NOSIGNAL
    return (long)send(fd, buf, n, MSG_NOSIGNAL);
#else
#ifdef SO_NOSIGPIPE
    int one = 1;
    (void)setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &one, sizeof one);
#endif
    return (long)send(fd, buf, n, 0);
#endif
}

/* Turn off Nagle's algorithm on a TCP socket. RPC sends small messages and
   waits for small answers; with Nagle and the peer's delayed
   acknowledgement each round trip can stall for tens of milliseconds. */
int capnp_posix_tcp_nodelay(int fd)
{
    int one = 1;
    return setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &one, sizeof one);
}

/* errno is thread-local. glibc and musl use __errno_location; Apple,
   FreeBSD, and DragonFly use __error; OpenBSD and NetBSD use __errno. */
int *capnp_posix_errno_loc(void)
{
#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__DragonFly__)
    return __error();
#elif defined(__OpenBSD__) || defined(__NetBSD__)
    return __errno();
#else
    return __errno_location();
#endif
}

/* Byte buffer allocation that reports failure to the caller. A Fortran
   ALLOCATE can end the process when the request does not fit, even when
   STAT= is present, so the packed unpacker grows through this instead. */
void *capnp_bytes_realloc(void *p, int64_t n)
{
    if (n < 0)
        return NULL;
    if (n == 0)
        n = 1;
    if ((uint64_t)n > (uint64_t)SIZE_MAX)
        return NULL;
    return realloc(p, (size_t)n);
}

void capnp_bytes_free(void *p)
{
    free(p);
}

/* Raise the soft stack limit to the hard limit. A recursive encode that
   fits in 8192 KiB on gfortran can run out of stack on LFortran. */
int capnp_raise_stack_limit(void)
{
    struct rlimit rl;
    if (getrlimit(RLIMIT_STACK, &rl) != 0)
        return 1;
    rl.rlim_cur = rl.rlim_max;
    if (setrlimit(RLIMIT_STACK, &rl) != 0)
        return 1;
    return 0;
}

/* A zero that is not a compile-time constant. An empty allocate of a
   derived-type component whose length is the literal 0 can lose its
   STAT test on LFortran. The caller passes this value as the length. */
int capnp_empty_count(void)
{
    volatile int z = 0;
    return z;
}

/* Swap one segment descriptor with another without copying the bytes its
   allocatable loose component owns. The source receives the destination's
   descriptor, so releasing the old descriptor table does not free those bytes. */
/* Swap n bytes that begin a_off bytes into a and b_off bytes into b.
   Those bytes are the descriptor of a rank-1 allocatable byte array. */
void capnp_desc_span(void *a, int64_t a_off, void *b, int64_t b_off, int64_t n)
{
    unsigned char *da = (unsigned char *)a + a_off;
    unsigned char *db = (unsigned char *)b + b_off;
    int64_t i;
    if (n <= 0 || a_off < 0 || b_off < 0)
        return;
    for (i = 0; i < n; i++) {
        unsigned char t = da[i];
        da[i] = db[i];
        db[i] = t;
    }
}

/* Copy n bytes from src into dst. */
void capnp_image_copy(void *dst, const void *src, int64_t n)
{
    if (n <= 0)
        return;
    memcpy(dst, src, (size_t)n);
}

/* Offset of the first byte that differs between before and after.
   *span receives the number of bytes from that first difference through
   the last difference. Returns -1 when the images are equal. */
int64_t capnp_image_diff(const void *before, const void *after, int64_t n, int64_t *span)
{
    const unsigned char *a = before;
    const unsigned char *b = after;
    int64_t i, lo = -1, hi = -1;
    *span = 0;
    if (n <= 0)
        return -1;
    for (i = 0; i < n; i++) {
        if (a[i] != b[i]) {
            if (lo < 0)
                lo = i;
            hi = i;
        }
    }
    if (lo < 0)
        return -1;
    *span = hi - lo + 1;
    return lo;
}

/* A null pointer-sized slot is a missing heap descriptor.
   LFortran 0.71 allocates that descriptor with an unchecked malloc the
   next time the allocatable is allocated, and that malloc ends the
   process. Seed one empty descriptor so the allocatable allocate only
   requests the bytes. Other compilers keep the descriptor inline and
   pass a wider slot, which this leaves untouched.
   Returns 1 when the descriptor itself cannot be allocated. */
int capnp_seed_slot(void *slot, int64_t slot_n)
{
    unsigned char *bytes = slot;
    unsigned char *desc;
    int64_t i;
    if (slot == NULL || slot_n != (int64_t)sizeof(void *))
        return 0;
    for (i = 0; i < slot_n; i++) {
        if (bytes[i] != 0)
            return 0;
    }
    desc = malloc(64);
    if (desc == NULL)
        return 1;
    memset(desc, 0, 64);
    desc[0x14] = 1;
    memcpy(slot, &desc, sizeof(void *));
    return 0;
}

void capnp_desc_move(void *dst, void *src, int64_t n)
{
    unsigned char *d = dst;
    unsigned char *s = src;
    int64_t i;
    if (n <= 0)
        return;
    for (i = 0; i < n; i++) {
        unsigned char b = d[i];
        d[i] = s[i];
        s[i] = b;
    }
}
