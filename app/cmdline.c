#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* One command-line argument, read from /proc/self/cmdline on Linux.
   get_command_argument truncates long arguments on some compilers.
   The index is the Fortran one: 0 is the program name, 1 is argv[1].

   capnp_cmdline_len stores the byte length and returns 0 when the
   argument exists, 1 when it does not, and -1 when the command line
   cannot be read. capnp_cmdline_copy copies that many bytes into out,
   at most cap bytes, and returns the same codes. */

#if defined(__linux__)

static int load_cmdline(unsigned char **buf, size_t *n)
{
    FILE *f;
    unsigned char *p = NULL;
    size_t cap = 0;
    size_t len = 0;

    f = fopen("/proc/self/cmdline", "rb");
    if (f == NULL)
        return -1;
    for (;;) {
        size_t got;
        size_t room;

        if (len == cap) {
            size_t ncap = cap == 0 ? 4096 : cap * 2;
            unsigned char *q = (unsigned char *)realloc(p, ncap);

            if (q == NULL) {
                free(p);
                fclose(f);
                return -1;
            }
            p = q;
            cap = ncap;
        }
        room = cap - len;
        got = fread(p + len, 1, room, f);
        len += got;
        if (got < room)
            break;
    }
    if (ferror(f)) {
        free(p);
        fclose(f);
        return -1;
    }
    fclose(f);
    if (p == NULL) {
        p = (unsigned char *)malloc(1);
        if (p == NULL)
            return -1;
    }
    *buf = p;
    *n = len;
    return 0;
}

/* Locate argument want. On success *at and *alen describe its bytes in
   buf. The caller owns buf. */
static int pick_arg(int want, unsigned char **buf, size_t *at, size_t *alen)
{
    unsigned char *p = NULL;
    size_t n = 0;
    size_t i = 0;
    int idx = 0;

    if (want < 0)
        return 1;
    if (load_cmdline(&p, &n) != 0)
        return -1;
    while (i < n) {
        size_t j = i;

        while (j < n && p[j] != '\0')
            j++;
        if (idx == want) {
            *buf = p;
            *at = i;
            *alen = j - i;
            return 0;
        }
        idx++;
        if (j >= n)
            break;
        i = j + 1;
    }
    free(p);
    return 1;
}

int capnp_cmdline_len(int want, size_t *nbytes)
{
    unsigned char *buf = NULL;
    size_t at = 0;
    size_t alen = 0;
    int st;

    st = pick_arg(want, &buf, &at, &alen);
    if (st == 0) {
        *nbytes = alen;
        free(buf);
    }
    return st;
}

int capnp_cmdline_copy(int want, char *out, size_t cap)
{
    unsigned char *buf = NULL;
    size_t at = 0;
    size_t alen = 0;
    size_t n;
    int st;

    st = pick_arg(want, &buf, &at, &alen);
    if (st == 0) {
        n = alen < cap ? alen : cap;
        if (n > 0 && out != NULL)
            memcpy(out, buf + at, n);
        free(buf);
    }
    return st;
}

#else

int capnp_cmdline_len(int want, size_t *nbytes)
{
    (void)want;
    (void)nbytes;
    return -1;
}

int capnp_cmdline_copy(int want, char *out, size_t cap)
{
    (void)want;
    (void)out;
    (void)cap;
    return -1;
}

#endif
