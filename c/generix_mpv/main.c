/*
 * c/generix_mpv/main.c — Entry point and zero-busy-wait poll() event loop for
 * the standalone generix-mpv GXBR v2 companion video daemon.
 *
 * Usage:
 *   generix-mpv --control-sock /run/user/1000/generix/tube-mpv.sock \
 *               [--gxbr-sock /run/user/1000/generix/kms-bridge.sock] \
 *               [--token NONCE] [--width 854] [--height 480] \
 *               [--shm] [--headless] [--no-audio] [--debug]
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_mpv.h"

#include <errno.h>
#include <execinfo.h>
#include <locale.h>
#include <poll.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <time.h>
#include <unistd.h>

static volatile sig_atomic_t g_term_requested = 0;

uint64_t gmpv_monotonic_ms(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000ULL + (uint64_t)(ts.tv_nsec / 1000000L);
}

const char *gmpv_render_mode_kw(gmpv_render_mode_t mode) {
    switch (mode) {
        case GMPV_RENDER_DMABUF:   return ":dmabuf";
        case GMPV_RENDER_SHM:      return ":shm";
        case GMPV_RENDER_HEADLESS: return ":headless";
        default:                   return ":none";
    }
}

static void write_str_fd(int fd, const char *s) {
    if (!s) return;
    size_t n = strlen(s);
    while (n > 0) {
        ssize_t w = write(fd, s, n);
        if (w <= 0) break;
        s += (size_t)w;
        n -= (size_t)w;
    }
}

static void write_dec_fd(int fd, int v) {
    char buf[16];
    int i = 15;
    buf[i] = '\0';
    unsigned int u = (v < 0) ? (unsigned int)(-v) : (unsigned int)v;
    if (u == 0) buf[--i] = '0';
    while (u > 0 && i > 0) {
        buf[--i] = (char)('0' + (u % 10u));
        u /= 10u;
    }
    if (v < 0 && i > 0) buf[--i] = '-';
    write_str_fd(fd, &buf[i]);
}

static void on_crash_signal(int sig, siginfo_t *info, void *ucontext) {
    (void)info;
    (void)ucontext;
    write_str_fd(STDERR_FILENO, "\n=== generix-mpv CRASH signal=");
    write_dec_fd(STDERR_FILENO, sig);
    write_str_fd(STDERR_FILENO, " ===\n");
    void *frames[32];
    int n = backtrace(frames, 32);
    if (n > 0) backtrace_symbols_fd(frames, n, STDERR_FILENO);
    write_str_fd(STDERR_FILENO, "=== end generix-mpv backtrace ===\n");
    raise(sig);
}

static void on_term_signal(int sig) {
    (void)sig;
    g_term_requested = 1;
}

static void install_signals(void) {
    signal(SIGPIPE, SIG_IGN);

    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_sigaction = on_crash_signal;
    sa.sa_flags = SA_SIGINFO | SA_RESETHAND;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGSEGV, &sa, NULL);
    sigaction(SIGBUS,  &sa, NULL);
    sigaction(SIGABRT, &sa, NULL);
    sigaction(SIGFPE,  &sa, NULL);
    sigaction(SIGILL,  &sa, NULL);

    struct sigaction ta;
    memset(&ta, 0, sizeof(ta));
    ta.sa_handler = on_term_signal;
    sigemptyset(&ta.sa_mask);
    sigaction(SIGTERM, &ta, NULL);
    sigaction(SIGINT,  &ta, NULL);
}

static void drain_efd(int fd) {
    uint64_t val = 0;
    while (read(fd, &val, sizeof(val)) > 0) {
        /* drained */
    }
}

static void print_usage(const char *prog) {
    fprintf(stderr,
            "Usage: %s --control-sock PATH [--gxbr-sock PATH] [--token NONCE]\n"
            "          [--width W] [--height H] [--shm] [--headless] [--no-audio] [--debug]\n",
            prog);
}

int main(int argc, char **argv) {
    /* libmpv mandates LC_NUMERIC="C" before mpv_create(). */
    setlocale(LC_NUMERIC, "C");
    install_signals();

    gmpv_daemon_t d;
    memset(&d, 0, sizeof(d));
    d.running = true;
    d.ctrl_listen_fd = -1;
    d.ctrl_client_fd = -1;
    d.gxbr_fd = -1;
    d.shm_fd = -1;
    d.mpv_wakeup_efd = -1;
    d.render_wakeup_efd = -1;
    d.width = GMPV_DEFAULT_W;
    d.height = GMPV_DEFAULT_H;
    d.visible = true;
    d.bridge_id = 1u;

    const char *ctrl_sock = NULL;
    const char *gxbr_sock = NULL;
    const char *token = "local";

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--control-sock") == 0 && i + 1 < argc) {
            ctrl_sock = argv[++i];
        } else if (strcmp(argv[i], "--gxbr-sock") == 0 && i + 1 < argc) {
            gxbr_sock = argv[++i];
        } else if (strcmp(argv[i], "--token") == 0 && i + 1 < argc) {
            token = argv[++i];
        } else if (strcmp(argv[i], "--width") == 0 && i + 1 < argc) {
            d.width = (uint32_t)strtoul(argv[++i], NULL, 10);
        } else if (strcmp(argv[i], "--height") == 0 && i + 1 < argc) {
            d.height = (uint32_t)strtoul(argv[++i], NULL, 10);
        } else if (strcmp(argv[i], "--shm") == 0) {
            d.force_shm = true;
        } else if (strcmp(argv[i], "--headless") == 0) {
            d.headless_mode = true;
        } else if (strcmp(argv[i], "--no-audio") == 0) {
            d.no_audio = true;
        } else if (strcmp(argv[i], "--debug") == 0) {
            d.debug = true;
        } else if (strcmp(argv[i], "--help") == 0 || strcmp(argv[i], "-h") == 0) {
            print_usage(argv[0]);
            return 0;
        }
    }

    if (!ctrl_sock || !ctrl_sock[0]) {
        print_usage(argv[0]);
        return 2;
    }

    snprintf(d.surface_token, sizeof(d.surface_token), "%.127s", token);
    snprintf(d.surface_tag, sizeof(d.surface_tag), "generix-mpv:%s:%u",
             d.surface_token, d.bridge_id);
    if (gxbr_sock && gxbr_sock[0]) {
        snprintf(d.gxbr_sock_path, sizeof(d.gxbr_sock_path), "%.255s", gxbr_sock);
    }

    d.mpv_wakeup_efd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    d.render_wakeup_efd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (d.mpv_wakeup_efd < 0 || d.render_wakeup_efd < 0) {
        fprintf(stderr, "generix-mpv: eventfd failed: %s\n", strerror(errno));
        return 1;
    }

    if (!gmpv_surface_init(&d)) {
        fprintf(stderr, "generix-mpv: surface init failed\n");
        return 1;
    }

    if (!gmpv_engine_init(&d)) {
        gmpv_surface_shutdown(&d);
        return 1;
    }

    if (!gmpv_ctrl_start(&d, ctrl_sock)) {
        fprintf(stderr, "generix-mpv: failed to bind control socket %s\n", ctrl_sock);
        gmpv_engine_shutdown(&d);
        gmpv_surface_shutdown(&d);
        return 1;
    }

    fprintf(stderr, "generix-mpv: ready (ver=%s mode=%s tag=%s sock=%s)\n",
            d.mpv_version, gmpv_render_mode_kw(d.render_mode),
            d.surface_tag, ctrl_sock);
    fflush(stderr);

    while (d.running && !g_term_requested) {
        struct pollfd pfds[5];
        int nfds = 0;

        int idx_listen = -1, idx_client = -1, idx_gxbr = -1, idx_mpv = -1, idx_render = -1;

        if (d.ctrl_listen_fd >= 0) {
            idx_listen = nfds;
            pfds[nfds].fd = d.ctrl_listen_fd;
            pfds[nfds].events = POLLIN;
            pfds[nfds].revents = 0;
            nfds++;
        }
        if (d.ctrl_client_fd >= 0) {
            idx_client = nfds;
            pfds[nfds].fd = d.ctrl_client_fd;
            pfds[nfds].events = POLLIN;
            pfds[nfds].revents = 0;
            nfds++;
        }
        if (d.gxbr_fd >= 0) {
            idx_gxbr = nfds;
            pfds[nfds].fd = d.gxbr_fd;
            pfds[nfds].events = POLLIN;
            pfds[nfds].revents = 0;
            nfds++;
        }
        idx_mpv = nfds;
        pfds[nfds].fd = d.mpv_wakeup_efd;
        pfds[nfds].events = POLLIN;
        pfds[nfds].revents = 0;
        nfds++;

        idx_render = nfds;
        pfds[nfds].fd = d.render_wakeup_efd;
        pfds[nfds].events = POLLIN;
        pfds[nfds].revents = 0;
        nfds++;

        /* Sleep completely (-1) when idle/paused; short timeout only if a dirty state
         * update is waiting for the 120ms throttle window. */
        int timeout_ms = d.state_dirty ? 120 : -1;
        int pr = poll(pfds, (nfds_t)nfds, timeout_ms);
        if (pr < 0) {
            if (errno == EINTR) continue;
            break;
        }

        if (idx_listen >= 0 && (pfds[idx_listen].revents & POLLIN)) {
            gmpv_ctrl_accept(&d);
        }
        if (idx_client >= 0 && (pfds[idx_client].revents & (POLLIN | POLLHUP | POLLERR))) {
            gmpv_ctrl_on_readable(&d);
        }
        if (idx_gxbr >= 0 && (pfds[idx_gxbr].revents & (POLLIN | POLLHUP | POLLERR))) {
            gmpv_surface_on_gxbr_readable(&d);
        }
        if (idx_mpv >= 0 && (pfds[idx_mpv].revents & POLLIN)) {
            drain_efd(d.mpv_wakeup_efd);
            gmpv_engine_drain_events(&d);
        }
        if (idx_render >= 0 && (pfds[idx_render].revents & POLLIN)) {
            drain_efd(d.render_wakeup_efd);
            if (d.mpv_rc) {
                uint64_t flags = mpv_render_context_update(d.mpv_rc);
                if (flags & MPV_RENDER_UPDATE_FRAME) {
                    gmpv_surface_render_frame(&d);
                }
            }
        }
        if (d.state_dirty) {
            gmpv_ctrl_send_state(&d, false);
        }
    }

    gmpv_ctrl_stop(&d);
    gmpv_engine_shutdown(&d);
    gmpv_surface_shutdown(&d);
    if (d.mpv_wakeup_efd >= 0) close(d.mpv_wakeup_efd);
    if (d.render_wakeup_efd >= 0) close(d.render_wakeup_efd);
    return 0;
}
