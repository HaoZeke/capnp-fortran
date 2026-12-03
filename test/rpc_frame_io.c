/* Send one Cap'n Proto frame and read the reply on a second thread.
   The test's main thread is blocked inside the server read until the
   whole request has arrived, so a frame larger than the socket buffer
   has to be written from here while that read runs. The reply is read
   here for the same reason: the server's write blocks once the buffer
   fills. */
#include <errno.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>

enum { RPC_FRAME_MAX_REPLY = 80 * 1024 * 1024 };

struct rpc_frame_job {
    int fd;
    const uint8_t *req;
    size_t req_len;
    uint8_t *rep;
    size_t rep_len;
    int err;
    int started;
    pthread_t thr;
};

static int send_all(int fd, const uint8_t *p, size_t n)
{
    while (n > 0) {
        ssize_t k = send(fd, p, n, MSG_NOSIGNAL);
        if (k < 0) {
            if (errno == EINTR) continue;
            return -1;
        }
        if (k == 0) return -1;
        p += (size_t)k;
        n -= (size_t)k;
    }
    return 0;
}

static int recv_all(int fd, uint8_t *p, size_t n)
{
    size_t got = 0;
    while (got < n) {
        ssize_t k = recv(fd, p + got, n - got, 0);
        if (k < 0) {
            if (errno == EINTR) continue;
            return -1;
        }
        if (k == 0) return -1;
        got += (size_t)k;
    }
    return 0;
}

/* One framed message: the segment count, the word counts, the pad to
   a word, then each segment. A reply past RPC_FRAME_MAX_REPLY is an
   error so a hostile peer cannot make the test allocate without bound. */
static int read_frame(int fd, uint8_t **out, size_t *out_len)
{
    uint8_t raw[4];
    uint32_t nminus, nsegs, i;
    uint64_t header, words, total;
    uint8_t *buf;
    if (recv_all(fd, raw, 4) != 0) return -1;
    memcpy(&nminus, raw, 4);
    if (nminus == 0xffffffffu) return -1;
    nsegs = nminus + 1u;
    header = (1ull + (uint64_t)nsegs) * 4ull;
    header = (header + 7ull) / 8ull * 8ull;
    if (header / 8ull > 8388608ull) return -1;
    words = 0;
    buf = malloc((size_t)header);
    if (buf == NULL) return -1;
    memcpy(buf, raw, 4);
    if (header > 4 && recv_all(fd, buf + 4, (size_t)header - 4) != 0) {
        free(buf);
        return -1;
    }
    for (i = 0; i < nsegs; i++) {
        uint32_t sz = 0;
        memcpy(&sz, buf + 4 + (size_t)i * 4u, 4);
        words += sz;
    }
    total = header + words * 8ull;
    if (total > RPC_FRAME_MAX_REPLY) {
        free(buf);
        return -1;
    }
    uint8_t *grown = realloc(buf, (size_t)total);
    if (grown == NULL) {
        free(buf);
        return -1;
    }
    buf = grown;
    if (words > 0 && recv_all(fd, buf + header, (size_t)(words * 8ull)) != 0) {
        free(buf);
        return -1;
    }
    *out = buf;
    *out_len = (size_t)total;
    return 0;
}

static void *xfer_main(void *arg)
{
    struct rpc_frame_job *job = arg;
    job->rep = NULL;
    job->rep_len = 0;
    job->err = 0;
    if (send_all(job->fd, job->req, job->req_len) != 0) {
        job->err = 1;
        return NULL;
    }
    if (read_frame(job->fd, &job->rep, &job->rep_len) != 0) {
        job->err = 2;
        free(job->rep);
        job->rep = NULL;
        job->rep_len = 0;
    }
    return NULL;
}

struct rpc_frame_job *rpc_frame_job_new(int fd, const uint8_t *req, size_t req_len)
{
    struct rpc_frame_job *job = calloc(1, sizeof *job);
    if (job == NULL) return NULL;
    job->fd = fd;
    job->req = req;
    job->req_len = req_len;
    return job;
}

int rpc_frame_start(struct rpc_frame_job *job)
{
    int rc;
    if (job == NULL) return -1;
    rc = pthread_create(&job->thr, NULL, xfer_main, job);
    if (rc != 0) return rc;
    job->started = 1;
    return 0;
}

int rpc_frame_finish(struct rpc_frame_job *job)
{
    if (job == NULL || !job->started) return -1;
    return pthread_join(job->thr, NULL);
}

uint8_t *rpc_frame_reply_ptr(struct rpc_frame_job *job)
{
    return job == NULL ? NULL : job->rep;
}

size_t rpc_frame_reply_len(struct rpc_frame_job *job)
{
    return job == NULL ? 0 : job->rep_len;
}

int rpc_frame_reply_err(struct rpc_frame_job *job)
{
    return job == NULL ? -1 : job->err;
}

void rpc_frame_job_free(struct rpc_frame_job *job)
{
    if (job == NULL) return;
    free(job->rep);
    free(job);
}
