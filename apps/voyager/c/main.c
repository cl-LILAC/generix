/*
 * main.c — Entry point for the standalone voyager-wpe companion daemon.
 *
 * Usage:
 *   voyager-wpe --control-sock /run/user/1000/generix/voyager.sock \
 *               [--display-mode auto|gxbr|wayland|headless] \
 *               [--gxbr-sock /run/user/1000/generix/kms-bridge.sock] \
 *               [--data-dir ~/.local/state/generix/voyager] \
 *               [--reform] [--mem-limit-mb 384]
 */

#include "voyager_wpe.h"

#include <execinfo.h>
#include <glib-unix.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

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

static void write_hex_fd(int fd, uintptr_t v) {
    static const char hex[] = "0123456789abcdef";
    char buf[2 + sizeof(uintptr_t) * 2 + 1];
    buf[0] = '0';
    buf[1] = 'x';
    int len = (int)(sizeof(uintptr_t) * 2);
    for (int i = 0; i < len; i++) {
        buf[2 + len - 1 - i] = hex[v & 0xFu];
        v >>= 4;
    }
    buf[2 + len] = '\0';
    write_str_fd(fd, buf);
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
    (void)ucontext;
    write_str_fd(STDERR_FILENO, "\n=== voyager-wpe CRASH signal=");
    write_dec_fd(STDERR_FILENO, sig);
    write_str_fd(STDERR_FILENO, " addr=");
    write_hex_fd(STDERR_FILENO, info ? (uintptr_t)info->si_addr : 0u);
    write_str_fd(STDERR_FILENO, " ===\n");
    void *frames[32];
    int n = backtrace(frames, 32);
    if (n > 0) backtrace_symbols_fd(frames, n, STDERR_FILENO);
    write_str_fd(STDERR_FILENO, "=== end voyager-wpe backtrace ===\n");
    raise(sig);
}

static void install_crash_handlers(void) {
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
}

static gboolean on_term_signal(gpointer user_data) {
    VoyagerDaemon *d = (VoyagerDaemon *)user_data;
    if (d && d->loop) g_main_loop_quit(d->loop);
    return G_SOURCE_REMOVE;
}

static void print_usage(const char *prog) {
    fprintf(stderr,
            "Usage: %s --control-sock PATH [--display-mode auto|gxbr|wayland|headless]\n"
            "          [--gxbr-sock PATH] [--wayland-display NAME]\n"
            "          [--data-dir PATH] [--token NONCE] [--reform] [--mem-limit-mb N]\n",
            prog);
}

int main(int argc, char **argv) {
    signal(SIGPIPE, SIG_IGN);
    install_crash_handlers();

    VoyagerDaemon d;
    memset(&d, 0, sizeof(d));
    d.ctrl_listen_fd = -1;
    d.ctrl_client_fd = -1;
    d.gxbr_fd = -1;

    const char *ctrl_sock = NULL;
    const char *mode_str = "auto";
    const char *gxbr_sock = NULL;
    const char *wl_display = NULL;
    const char *data_dir = NULL;
    const char *token = NULL;

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--control-sock") == 0 && i + 1 < argc) {
            ctrl_sock = argv[++i];
        } else if (strcmp(argv[i], "--display-mode") == 0 && i + 1 < argc) {
            mode_str = argv[++i];
        } else if (strcmp(argv[i], "--gxbr-sock") == 0 && i + 1 < argc) {
            gxbr_sock = argv[++i];
        } else if (strcmp(argv[i], "--wayland-display") == 0 && i + 1 < argc) {
            wl_display = argv[++i];
        } else if (strcmp(argv[i], "--data-dir") == 0 && i + 1 < argc) {
            data_dir = argv[++i];
        } else if (strcmp(argv[i], "--token") == 0 && i + 1 < argc) {
            token = argv[++i];
        } else if (strcmp(argv[i], "--reform") == 0) {
            d.reform_mode = TRUE;
        } else if (strcmp(argv[i], "--shm") == 0) {
            d.force_shm = TRUE;
        } else if (strcmp(argv[i], "--mem-limit-mb") == 0 && i + 1 < argc) {
            d.mem_limit_mb = (uint32_t)strtoul(argv[++i], NULL, 10);
        } else if (strcmp(argv[i], "--help") == 0 || strcmp(argv[i], "-h") == 0) {
            print_usage(argv[0]);
            return 0;
        }
    }

    if (!ctrl_sock || !ctrl_sock[0]) {
        print_usage(argv[0]);
        return 2;
    }

    if (data_dir && data_dir[0]) {
        g_strlcpy(d.base_data_dir, data_dir, sizeof(d.base_data_dir));
    } else {
        const char *home = g_get_home_dir();
        snprintf(d.base_data_dir, sizeof(d.base_data_dir),
                 "%s/.local/state/generix/voyager", home ? home : "/tmp");
    }
    g_mkdir_with_parents(d.base_data_dir, 0700);

    if (token && token[0]) {
        g_strlcpy(d.surface_token, token, sizeof(d.surface_token));
    } else {
        g_strlcpy(d.surface_token, "local", sizeof(d.surface_token));
    }

    /* Select surface backend cleanly without entangling engine_wpe.c */
    const char *target = NULL;
    if (strcmp(mode_str, "gxbr") == 0) {
        d.surface_mode = VOYAGER_SURFACE_GXBR;
        d.surface_ops = &voyager_surface_gxbr_ops;
        target = gxbr_sock;
    } else if (strcmp(mode_str, "wayland") == 0) {
        d.surface_mode = VOYAGER_SURFACE_WAYLAND;
        d.surface_ops = &voyager_surface_wayland_ops;
        target = wl_display;
    } else if (strcmp(mode_str, "headless") == 0) {
        d.surface_mode = VOYAGER_SURFACE_HEADLESS;
        d.surface_ops = &voyager_surface_headless_ops;
    } else {
        /* auto: prefer GXBR when --gxbr-sock is given, else Wayland, else headless */
        if (gxbr_sock && gxbr_sock[0]) {
            d.surface_mode = VOYAGER_SURFACE_GXBR;
            d.surface_ops = &voyager_surface_gxbr_ops;
            target = gxbr_sock;
        } else if (getenv("WAYLAND_DISPLAY") || (wl_display && wl_display[0])) {
            d.surface_mode = VOYAGER_SURFACE_WAYLAND;
            d.surface_ops = &voyager_surface_wayland_ops;
            target = wl_display;
        } else {
            d.surface_mode = VOYAGER_SURFACE_HEADLESS;
            d.surface_ops = &voyager_surface_headless_ops;
        }
    }

    GError *err = NULL;
    if (!d.surface_ops->init(&d, target, &err)) {
        fprintf(stderr, "voyager-wpe: %s display init failed (%s); falling back to headless\n",
                d.surface_ops->name, err ? err->message : "unknown");
        g_clear_error(&err);
        d.surface_mode = VOYAGER_SURFACE_HEADLESS;
        d.surface_ops = &voyager_surface_headless_ops;
        if (!d.surface_ops->init(&d, NULL, &err)) {
            fprintf(stderr, "voyager-wpe: headless display init failed: %s\n",
                    err ? err->message : "unknown");
            g_clear_error(&err);
            return 1;
        }
    }

    if (!voyager_engine_init(&d)) {
        fprintf(stderr, "voyager-wpe: engine init failed\n");
        return 1;
    }

    if (!voyager_ctrl_start(&d, ctrl_sock)) {
        fprintf(stderr, "voyager-wpe: failed to bind control socket %s\n", ctrl_sock);
        voyager_engine_shutdown(&d);
        if (d.surface_ops->shutdown) d.surface_ops->shutdown(&d);
        return 1;
    }

    d.loop = g_main_loop_new(NULL, FALSE);
    g_unix_signal_add(SIGTERM, on_term_signal, &d);
    g_unix_signal_add(SIGINT, on_term_signal, &d);

    fprintf(stderr, "voyager-wpe: ready (webkit=%u.%u.%u mode=%s reform=%d sock=%s)\n",
            webkit_get_major_version(), webkit_get_minor_version(), webkit_get_micro_version(),
            d.surface_ops->name, (int)d.reform_mode, ctrl_sock);
    fflush(stderr);

    g_main_loop_run(d.loop);

    voyager_ctrl_stop(&d);
    voyager_engine_shutdown(&d);
    if (d.surface_ops && d.surface_ops->shutdown) d.surface_ops->shutdown(&d);
    g_main_loop_unref(d.loop);
    return 0;
}
