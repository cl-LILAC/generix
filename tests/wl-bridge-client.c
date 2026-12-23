/*
 * tests/wl-bridge-client.c — Real libwayland-client xdg-shell test client for
 * verifying Phase C (build/generix-wl-bridge -> build/libhal_kms.so).
 *
 * Connects to WAYLAND_DISPLAY, creates an xdg_toplevel, paints a distinct
 * architectural teal/gold grid into wl_shm at the exact configured size,
 * logs configure/pointer/key/close events to stdout, and flips its accent
 * palette to emerald green on pointer click so visual screenshots prove live
 * end-to-end input + surface round-trips.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include <errno.h>
#include <fcntl.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>

#include "xdg-shell-client-protocol.h"

struct client_state {
    struct wl_display    *display;
    struct wl_registry   *registry;
    struct wl_compositor *compositor;
    struct wl_shm        *shm;
    struct xdg_wm_base   *wm_base;
    struct wl_seat       *seat;
    struct wl_pointer    *pointer;
    struct wl_keyboard   *keyboard;

    struct wl_surface    *surface;
    struct xdg_surface   *xdg_surface;
    struct xdg_toplevel  *xdg_toplevel;

    int32_t width;
    int32_t height;
    bool    configured;
    bool    clicked;
    bool    running;
};

static void paint_and_commit(struct client_state *st) {
    int32_t w = st->width > 0 ? st->width : 480;
    int32_t h = st->height > 0 ? st->height : 360;
    int32_t stride = w * 4;
    size_t size = (size_t)stride * (size_t)h;

    int fd = memfd_create("wl-bridge-client-shm", MFD_CLOEXEC);
    if (fd < 0) return;
    if (ftruncate(fd, (off_t)size) != 0) {
        close(fd);
        return;
    }
    uint32_t *px = (uint32_t *)mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (px == MAP_FAILED) {
        close(fd);
        return;
    }

    /* ARGB8888 little-endian = 0xAARRGGBB */
    uint32_t bg     = st->clicked ? 0xFF144B32u : 0xFF163A4Au;
    uint32_t grid   = st->clicked ? 0xFF22724Du : 0xFF23566Bu;
    uint32_t accent = st->clicked ? 0xFF4EE896u : 0xFFE8B44Cu;
    uint32_t band   = st->clicked ? 0xFF1E8E58u : 0xFF1F6F78u;

    for (int32_t y = 0; y < h; y++) {
        for (int32_t x = 0; x < w; x++) {
            uint32_t col = bg;
            if (y < 42) {
                col = band;
            } else if ((x % 32) == 0 || (y % 32) == 0) {
                col = grid;
            }
            if (x < 6 || y < 6 || x >= w - 6 || y >= h - 6) {
                col = accent;
            }
            /* Bright center badge so automated pixel verification + visual review pop */
            int32_t cx = w / 2, cy = h / 2;
            if (abs(x - cx) < 70 && abs(y - cy) < 36) {
                col = (abs(x - cx) < 64 && abs(y - cy) < 30) ? accent : 0xFF0E1A22u;
            }
            px[y * w + x] = col;
        }
    }

    struct wl_shm_pool *pool = wl_shm_create_pool(st->shm, fd, (int32_t)size);
    struct wl_buffer *buf = wl_shm_pool_create_buffer(
        pool, 0, w, h, stride, WL_SHM_FORMAT_ARGB8888);
    wl_shm_pool_destroy(pool);
    munmap(px, size);
    close(fd);

    wl_surface_attach(st->surface, buf, 0, 0);
    wl_surface_damage_buffer(st->surface, 0, 0, w, h);
    wl_surface_commit(st->surface);
    wl_display_flush(st->display);
}

static void on_wm_base_ping(void *data, struct xdg_wm_base *wm_base, uint32_t serial) {
    (void)data;
    xdg_wm_base_pong(wm_base, serial);
}
static const struct xdg_wm_base_listener k_wm_base_listener = { .ping = on_wm_base_ping };

static void on_xdg_surface_configure(void *data, struct xdg_surface *xs, uint32_t serial) {
    struct client_state *st = (struct client_state *)data;
    xdg_surface_ack_configure(xs, serial);
    st->configured = true;
    printf("EVENT:CONFIGURED %d %d\n", st->width, st->height);
    fflush(stdout);
    paint_and_commit(st);
}
static const struct xdg_surface_listener k_xdg_surface_listener = {
    .configure = on_xdg_surface_configure,
};

static void on_toplevel_configure(void *data, struct xdg_toplevel *tl,
                                  int32_t w, int32_t h, struct wl_array *states) {
    (void)tl; (void)states;
    struct client_state *st = (struct client_state *)data;
    if (w > 0) st->width = w;
    if (h > 0) st->height = h;
}
static void on_toplevel_close(void *data, struct xdg_toplevel *tl) {
    (void)tl;
    struct client_state *st = (struct client_state *)data;
    printf("EVENT:CLOSED\n");
    fflush(stdout);
    st->running = false;
}
static const struct xdg_toplevel_listener k_toplevel_listener = {
    .configure = on_toplevel_configure,
    .close     = on_toplevel_close,
};

static void on_ptr_enter(void *data, struct wl_pointer *p, uint32_t serial,
                         struct wl_surface *s, wl_fixed_t sx, wl_fixed_t sy) {
    (void)data; (void)p; (void)serial; (void)s;
    printf("EVENT:POINTER_ENTER %.1f %.1f\n", wl_fixed_to_double(sx), wl_fixed_to_double(sy));
    fflush(stdout);
}
static void on_ptr_leave(void *data, struct wl_pointer *p, uint32_t serial, struct wl_surface *s) {
    (void)data; (void)p; (void)serial; (void)s;
}
static void on_ptr_motion(void *data, struct wl_pointer *p, uint32_t t, wl_fixed_t sx, wl_fixed_t sy) {
    (void)data; (void)p; (void)t; (void)sx; (void)sy;
}
static void on_ptr_button(void *data, struct wl_pointer *p, uint32_t serial,
                          uint32_t t, uint32_t button, uint32_t state) {
    (void)p; (void)serial; (void)t;
    struct client_state *st = (struct client_state *)data;
    printf("EVENT:POINTER_BUTTON %u %u\n", button, state);
    fflush(stdout);
    if (state == WL_POINTER_BUTTON_STATE_PRESSED) {
        st->clicked = !st->clicked;
        paint_and_commit(st);
    }
}
static void on_ptr_axis(void *data, struct wl_pointer *p, uint32_t t, uint32_t axis, wl_fixed_t val) {
    (void)data; (void)p; (void)t; (void)axis; (void)val;
}
static void on_ptr_frame(void *data, struct wl_pointer *p) { (void)data; (void)p; }
static void on_ptr_axis_source(void *data, struct wl_pointer *p, uint32_t s) { (void)data; (void)p; (void)s; }
static void on_ptr_axis_stop(void *data, struct wl_pointer *p, uint32_t t, uint32_t a) { (void)data; (void)p; (void)t; (void)a; }
static void on_ptr_axis_discrete(void *data, struct wl_pointer *p, uint32_t a, int32_t d) { (void)data; (void)p; (void)a; (void)d; }

static const struct wl_pointer_listener k_ptr_listener = {
    .enter = on_ptr_enter,
    .leave = on_ptr_leave,
    .motion = on_ptr_motion,
    .button = on_ptr_button,
    .axis = on_ptr_axis,
    .frame = on_ptr_frame,
    .axis_source = on_ptr_axis_source,
    .axis_stop = on_ptr_axis_stop,
    .axis_discrete = on_ptr_axis_discrete,
};

static void on_kb_keymap(void *data, struct wl_keyboard *k, uint32_t fmt, int32_t fd, uint32_t sz) {
    (void)data; (void)k; (void)fmt; (void)sz;
    if (fd >= 0) close(fd);
}
static void on_kb_enter(void *data, struct wl_keyboard *k, uint32_t serial,
                        struct wl_surface *s, struct wl_array *keys) {
    (void)data; (void)k; (void)serial; (void)s; (void)keys;
    printf("EVENT:KEY_ENTER\n");
    fflush(stdout);
}
static void on_kb_leave(void *data, struct wl_keyboard *k, uint32_t serial, struct wl_surface *s) {
    (void)data; (void)k; (void)serial; (void)s;
}
static void on_kb_key(void *data, struct wl_keyboard *k, uint32_t serial,
                      uint32_t t, uint32_t key, uint32_t state) {
    (void)data; (void)k; (void)serial; (void)t;
    printf("EVENT:KEY %u %u\n", key, state);
    fflush(stdout);
}
static void on_kb_mods(void *data, struct wl_keyboard *k, uint32_t serial,
                       uint32_t dep, uint32_t lat, uint32_t lock, uint32_t grp) {
    (void)data; (void)k; (void)serial; (void)dep; (void)lat; (void)lock; (void)grp;
}
static void on_kb_repeat(void *data, struct wl_keyboard *k, int32_t rate, int32_t delay) {
    (void)data; (void)k; (void)rate; (void)delay;
}

static const struct wl_keyboard_listener k_kb_listener = {
    .keymap = on_kb_keymap,
    .enter = on_kb_enter,
    .leave = on_kb_leave,
    .key = on_kb_key,
    .modifiers = on_kb_mods,
    .repeat_info = on_kb_repeat,
};

static void on_seat_caps(void *data, struct wl_seat *seat, uint32_t caps) {
    struct client_state *st = (struct client_state *)data;
    if ((caps & WL_SEAT_CAPABILITY_POINTER) && !st->pointer) {
        st->pointer = wl_seat_get_pointer(seat);
        wl_pointer_add_listener(st->pointer, &k_ptr_listener, st);
    }
    if ((caps & WL_SEAT_CAPABILITY_KEYBOARD) && !st->keyboard) {
        st->keyboard = wl_seat_get_keyboard(seat);
        wl_keyboard_add_listener(st->keyboard, &k_kb_listener, st);
    }
}
static void on_seat_name(void *data, struct wl_seat *seat, const char *name) {
    (void)data; (void)seat; (void)name;
}
static const struct wl_seat_listener k_seat_listener = {
    .capabilities = on_seat_caps,
    .name = on_seat_name,
};

static void on_reg_global(void *data, struct wl_registry *reg, uint32_t name,
                          const char *iface, uint32_t ver) {
    (void)ver;
    struct client_state *st = (struct client_state *)data;
    if (strcmp(iface, wl_compositor_interface.name) == 0) {
        st->compositor = wl_registry_bind(reg, name, &wl_compositor_interface, 4);
    } else if (strcmp(iface, wl_shm_interface.name) == 0) {
        st->shm = wl_registry_bind(reg, name, &wl_shm_interface, 1);
    } else if (strcmp(iface, xdg_wm_base_interface.name) == 0) {
        st->wm_base = wl_registry_bind(reg, name, &xdg_wm_base_interface, 2);
        xdg_wm_base_add_listener(st->wm_base, &k_wm_base_listener, st);
    } else if (strcmp(iface, wl_seat_interface.name) == 0) {
        st->seat = wl_registry_bind(reg, name, &wl_seat_interface, 5);
        wl_seat_add_listener(st->seat, &k_seat_listener, st);
    }
}
static void on_reg_remove(void *data, struct wl_registry *reg, uint32_t name) {
    (void)data; (void)reg; (void)name;
}
static const struct wl_registry_listener k_reg_listener = {
    .global = on_reg_global,
    .global_remove = on_reg_remove,
};

int main(int argc, char **argv) {
    const char *title = (argc > 1 && argv[1][0]) ? argv[1] : "Phase C Bridged Wayland Client";
    struct client_state st;
    memset(&st, 0, sizeof(st));
    st.width = 480;
    st.height = 360;
    st.running = true;

    st.display = wl_display_connect(NULL);
    if (!st.display) {
        fprintf(stderr, "wl_display_connect failed\n");
        return 1;
    }
    st.registry = wl_display_get_registry(st.display);
    wl_registry_add_listener(st.registry, &k_reg_listener, &st);
    wl_display_roundtrip(st.display);
    wl_display_roundtrip(st.display);

    if (!st.compositor || !st.shm || !st.wm_base) {
        fprintf(stderr, "Missing required Wayland globals\n");
        return 1;
    }

    st.surface = wl_compositor_create_surface(st.compositor);
    st.xdg_surface = xdg_wm_base_get_xdg_surface(st.wm_base, st.surface);
    xdg_surface_add_listener(st.xdg_surface, &k_xdg_surface_listener, &st);
    st.xdg_toplevel = xdg_surface_get_toplevel(st.xdg_surface);
    xdg_toplevel_add_listener(st.xdg_toplevel, &k_toplevel_listener, &st);
    xdg_toplevel_set_app_id(st.xdg_toplevel, "generix.phase-c-client");
    xdg_toplevel_set_title(st.xdg_toplevel, title);
    wl_surface_commit(st.surface);
    wl_display_flush(st.display);

    while (st.running && wl_display_dispatch(st.display) != -1) {
        /* event loop */
    }
    wl_display_disconnect(st.display);
    return 0;
}
