#ifndef GENERIX_HAL_POLL_H
#define GENERIX_HAL_POLL_H

#include <poll.h>
#include <stdint.h>
#include <stdlib.h>

/* Keep pollfd layout and platform constants out of the Lisp ABI. Only the
 * compositor owns the wake fd. Borrowed descriptors are never drained here. */
static inline int hal_poll_io(int wake_fd, int timeout_ms, const int32_t *pairs,
                              uint32_t count, int *wake_ready) {
    struct pollfd local[65];
    size_t n = (size_t)count + 1;
    struct pollfd *fds = count < 65 ? local : calloc(n, sizeof(*fds));
    if (!fds) return -1;
    fds[0] = (struct pollfd){ .fd = wake_fd, .events = POLLIN };
    for (size_t i = 0; i < count; i++) {
        fds[i+1] = (struct pollfd){ .fd = pairs[2*i],
            .events = POLLIN | (pairs[2*i+1] ? POLLOUT : 0) };
    }
    int rc = poll(fds, n, timeout_ms);
    *wake_ready = rc > 0 && (fds[0].revents & POLLIN);
    if (fds != local) free(fds);
    return rc > 0 ? 1 : rc;
}
#endif
