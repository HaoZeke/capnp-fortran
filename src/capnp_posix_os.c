/* Host values for the flags a non-blocking connect has to recognise.
   The numeric values are not the same on every Unix. */
/* MSG_NOSIGNAL is a glibc GNU extension. Feature-test it before any include
   so the send() path below can request EPIPE instead of SIGPIPE. */
#define _GNU_SOURCE
#include <errno.h>
#include <stddef.h>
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
