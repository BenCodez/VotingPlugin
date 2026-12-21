// Linux test JVMs only. Share a seconds offset without touching monotonic
// scheduling, file timestamps, or the runner's clock.
#define _GNU_SOURCE
#include <dlfcn.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdlib.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>

static int (*system_clock)(clockid_t, struct timespec *);
static const int64_t *offset;

__attribute__((constructor))
static void init_calendar(void) {
    system_clock = dlsym(RTLD_NEXT, "clock_gettime");
    const char *path = getenv("VP_CALENDAR_OFFSET");
    if (!path) return;
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd == -1) abort();
    void *mapping = mmap(NULL, sizeof(*offset), PROT_READ, MAP_SHARED, fd, 0);
    close(fd);
    if (mapping == MAP_FAILED) abort();
    offset = mapping;
}

int clock_gettime(clockid_t id, struct timespec *ts) {
    int result = system_clock ? system_clock(id, ts) : syscall(SYS_clock_gettime, id, ts);
    if (!result && id == CLOCK_REALTIME && offset)
        ts->tv_sec += __atomic_load_n(offset, __ATOMIC_RELAXED);
    return result;
}
