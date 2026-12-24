/* Host values for the flags a non-blocking connect has to recognise.
   The numeric values are not the same on every Unix. */
/* MSG_NOSIGNAL is a glibc GNU extension. Feature-test it before any include
   so the send() path below can request EPIPE instead of SIGPIPE. */
#define _GNU_SOURCE
#include <errno.h>
#include <stddef.h>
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
