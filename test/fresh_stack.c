#define _GNU_SOURCE
#include <stddef.h>
#include <sys/mman.h>
#include <ucontext.h>
#include <unistd.h>

/* fresh_fn is 1 slot. A second call would replace it. */
static void (*fresh_fn)(void);

static void fresh_tramp(void)
{
    fresh_fn();
}

/* bytes is the usable stack. 1 guard page sits below it.
   setrlimit does not shrink a mapping that is already larger, so a
   lowered RLIMIT_STACK still leaves that mapping in place. */
int capnp_test_call_on_stack(size_t bytes, void (*fn)(void))
{
    long page;
    size_t map_bytes;
    void *mem;
    ucontext_t here, there;

    if (fn == 0 || bytes < 4096) return -1;
    page = sysconf(_SC_PAGESIZE);
    if (page < 1) return -1;
    map_bytes = bytes + (size_t) page;
    mem = mmap(0, map_bytes, PROT_READ | PROT_WRITE,
               MAP_PRIVATE | MAP_ANONYMOUS | MAP_STACK, -1, 0);
    if (mem == MAP_FAILED) return -1;
    if (mprotect(mem, (size_t) page, PROT_NONE) != 0) {
        munmap(mem, map_bytes);
        return -1;
    }
    if (getcontext(&there) != 0) {
        munmap(mem, map_bytes);
        return -1;
    }
    there.uc_stack.ss_sp = (char *) mem + page;
    there.uc_stack.ss_size = bytes;
    there.uc_link = &here;
    fresh_fn = fn;
    makecontext(&there, fresh_tramp, 0);
    if (swapcontext(&here, &there) != 0) {
        munmap(mem, map_bytes);
        return -1;
    }
    munmap(mem, map_bytes);
    return 0;
}
