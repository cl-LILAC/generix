/*
 * tests/wl-bridge-client.c — Real libwayland-client xdg-shell test client for
 * verifying Phase C (build/generix-wl-bridge -> build/libhal_kms.so).
 *
 * Connects to WAYLAND_DISPLAY, creates an xdg_toplevel, paints a distinct
 * architectural teal/gold grid into wl_shm at the exact configured size,
 * logs configure/pointer/key/close events to stdout, and flips its accent
 * palette to emerald green on pointer click so visual screenshots prove live
 * end-to-end input + surface round-trips.
 *
 * With --ssd it also asks for server-side decorations through
 * xdg-decoration, the way a terminal emulator does, so a compositor that
 * frames such windows frames this one. Without the flag it stays a plain
 * xdg-shell client, which compositors treat as drawing its own decorations.
 * Tests use it as a foreign window that needs no installed program and no GPU.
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
#include "xdg-decoration-client-protocol.h"

struct client_state {
    struct wl_display             *display;
    struct wl_registry            *registry;
    struct wl_compositor          *compositor;
    struct wl_subcompositor       *subcompositor;
    struct wl_shm                 *shm;
    struct xdg_wm_base            *wm_base;
    struct wl_seat                *seat;
    struct wl_pointer             *pointer;
    struct wl_keyboard            *keyboard;
    struct wl_data_device_manager *ddm;
    struct wl_data_device         *data_device;
    struct wl_data_source         *clip_source;

    struct wl_surface    *surface;
    struct xdg_surface   *xdg_surface;
    struct xdg_toplevel  *xdg_toplevel;

    struct zxdg_decoration_manager_v1  *decor_mgr;
    struct zxdg_toplevel_decoration_v1 *decoration;
    bool                                ssd_mode;

    struct wl_surface    *sub_surface;
    struct wl_subsurface *subsurface;
    bool                  csd_subsurface_mode;
    bool                  pointer_on_sub;
    uint32_t              last_serial;

    struct wl_surface    *popup_surface;
    struct xdg_surface   *popup_xdg_surface;
    struct xdg_popup     *xdg_popup;
    bool                  popup_mapped;
    bool                  pointer_on_popup;

    int32_t width;
    int32_t height;
    bool    configured;
    bool    clicked;
    bool    running;
};

static void paint_subsurface(struct client_state *st) {
    if (!st->sub_surface) return;
    int32_t sw = 120, sh = 80;
    int32_t stride = sw * 4;
    size_t size = (size_t)stride * (size_t)sh;
    int fd = memfd_create("wl-bridge-sub-shm", MFD_CLOEXEC);
    if (fd < 0) return;
    if (ftruncate(fd, (off_t)size) != 0) { close(fd); return; }
    uint32_t *px = (uint32_t *)mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (px == MAP_FAILED) { close(fd); return; }
    for (int32_t y = 0; y < sh; y++) {
        for (int32_t x = 0; x < sw; x++) {
            px[y * sw + x] = 0xFFFF7820u; /* vivid orange subsurface */
        }
    }
    struct wl_shm_pool *pool = wl_shm_create_pool(st->shm, fd, (int32_t)size);
    struct wl_buffer *buf = wl_shm_pool_create_buffer(
        pool, 0, sw, sh, stride, WL_SHM_FORMAT_ARGB8888);
    wl_shm_pool_destroy(pool);
    munmap(px, size);
    close(fd);
    wl_surface_attach(st->sub_surface, buf, 0, 0);
    wl_surface_damage_buffer(st->sub_surface, 0, 0, sw, sh);
    wl_surface_commit(st->sub_surface);
}

static void paint_and_commit(struct client_state *st) {
    int32_t w = st->width > 0 ? st->width : 480;
    int32_t h = st->height > 0 ? st->height : 360;
    int32_t pad = st->csd_subsurface_mode ? 26 : 0;
    int32_t bw = w + 2 * pad;
    int32_t bh = h + 2 * pad;
    int32_t stride = bw * 4;
    size_t size = (size_t)stride * (size_t)bh;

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

    for (int32_t by = 0; by < bh; by++) {
        for (int32_t bx = 0; bx < bw; bx++) {
            int32_t x = bx - pad;
            int32_t y = by - pad;
            if (x < 0 || y < 0 || x >= w || y >= h) {
                px[by * bw + bx] = 0x00000000u; /* transparent CSD shadow margin */
                continue;
            }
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
            px[by * bw + bx] = col;
        }
    }

    struct wl_shm_pool *pool = wl_shm_create_pool(st->shm, fd, (int32_t)size);
    struct wl_buffer *buf = wl_shm_pool_create_buffer(
        pool, 0, bw, bh, stride, WL_SHM_FORMAT_ARGB8888);
    wl_shm_pool_destroy(pool);
    munmap(px, size);
    close(fd);

    if (st->csd_subsurface_mode) {
        xdg_surface_set_window_geometry(st->xdg_surface, pad, pad, w, h);
        if (st->subsurface) {
            wl_subsurface_set_position(st->subsurface, pad + 40, pad + 40);
            paint_subsurface(st);
        }
    }
    wl_surface_attach(st->surface, buf, 0, 0);
    wl_surface_damage_buffer(st->surface, 0, 0, bw, bh);
    wl_surface_commit(st->surface);
    wl_display_flush(st->display);
}

static void paint_popup(struct client_state *st) {
    if (!st->popup_surface) return;
    int32_t w = 180, h = 110;
    int32_t stride = w * 4;
    size_t size = (size_t)stride * (size_t)h;
    int fd = memfd_create("wl-bridge-popup-shm", MFD_CLOEXEC);
    if (fd < 0) return;
    if (ftruncate(fd, (off_t)size) != 0) { close(fd); return; }
    uint32_t *px = (uint32_t *)mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (px == MAP_FAILED) { close(fd); return; }
    for (int32_t y = 0; y < h; y++) {
        for (int32_t x = 0; x < w; x++) {
            uint32_t col = 0xFFE630A8u; /* vivid magenta menu body */
            if (x < 4 || y < 4 || x >= w - 4 || y >= h - 4) {
                col = 0xFFFFFFFFu; /* crisp white frame */
            } else if (x >= 30 && x < w - 30 && y >= 25 && y < h - 25) {
                col = 0xFF30E8E8u; /* bright cyan center highlight */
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
    wl_surface_attach(st->popup_surface, buf, 0, 0);
    wl_surface_damage_buffer(st->popup_surface, 0, 0, w, h);
    wl_surface_commit(st->popup_surface);
    wl_display_flush(st->display);
}

static void destroy_popup(struct client_state *st) {
    if (st->xdg_popup) { xdg_popup_destroy(st->xdg_popup); st->xdg_popup = NULL; }
    if (st->popup_xdg_surface) { xdg_surface_destroy(st->popup_xdg_surface); st->popup_xdg_surface = NULL; }
    if (st->popup_surface) { wl_surface_destroy(st->popup_surface); st->popup_surface = NULL; }
    st->popup_mapped = false;
    st->pointer_on_popup = false;
    wl_display_flush(st->display);
    printf("EVENT:POPUP_UNMAPPED\n");
    fflush(stdout);
}

static void on_popup_xdg_configure(void *data, struct xdg_surface *xs, uint32_t serial) {
    struct client_state *st = (struct client_state *)data;
    xdg_surface_ack_configure(xs, serial);
    st->popup_mapped = true;
    paint_popup(st);
    printf("EVENT:POPUP_MAPPED\n");
    fflush(stdout);
}
static const struct xdg_surface_listener k_popup_xdg_listener = {
    .configure = on_popup_xdg_configure,
};

static void on_popup_configure(void *data, struct xdg_popup *p,
                               int32_t x, int32_t y, int32_t w, int32_t h) {
    (void)data; (void)p; (void)x; (void)y; (void)w; (void)h;
}
static void on_popup_done(void *data, struct xdg_popup *p) {
    (void)p;
    destroy_popup((struct client_state *)data);
}
static const struct xdg_popup_listener k_popup_listener = {
    .configure = on_popup_configure,
    .popup_done = on_popup_done,
};

static void open_popup(struct client_state *st) {
    if (st->popup_surface || !st->wm_base || !st->xdg_surface) return;
    struct xdg_positioner *pos = xdg_wm_base_create_positioner(st->wm_base);
    xdg_positioner_set_size(pos, 180, 110);
    xdg_positioner_set_anchor_rect(pos, 40, 40, 10, 10);
    xdg_positioner_set_anchor(pos, XDG_POSITIONER_ANCHOR_TOP_LEFT);
    xdg_positioner_set_gravity(pos, XDG_POSITIONER_GRAVITY_BOTTOM_RIGHT);

    st->popup_surface = wl_compositor_create_surface(st->compositor);
    st->popup_xdg_surface = xdg_wm_base_get_xdg_surface(st->wm_base, st->popup_surface);
    xdg_surface_add_listener(st->popup_xdg_surface, &k_popup_xdg_listener, st);
    st->xdg_popup = xdg_surface_get_popup(st->popup_xdg_surface, st->xdg_surface, pos);
    xdg_popup_add_listener(st->xdg_popup, &k_popup_listener, st);
    xdg_positioner_destroy(pos);

    wl_surface_commit(st->popup_surface);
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
    (void)p;
    struct client_state *st = (struct client_state *)data;
    st->last_serial = serial;
    st->pointer_on_popup = (st->popup_surface != NULL && s == st->popup_surface);
    st->pointer_on_sub   = (st->sub_surface != NULL && s == st->sub_surface);
    printf("EVENT:POINTER_ENTER %s %.1f %.1f\n",
           st->pointer_on_popup ? "POPUP" : (st->pointer_on_sub ? "SUBSURFACE" : "TOPLEVEL"),
           wl_fixed_to_double(sx), wl_fixed_to_double(sy));
    fflush(stdout);
}
static void on_ptr_leave(void *data, struct wl_pointer *p, uint32_t serial, struct wl_surface *s) {
    (void)p; (void)serial;
    struct client_state *st = (struct client_state *)data;
    if (s == st->popup_surface) st->pointer_on_popup = false;
    if (s == st->sub_surface)   st->pointer_on_sub = false;
}
static void on_ptr_motion(void *data, struct wl_pointer *p, uint32_t t, wl_fixed_t sx, wl_fixed_t sy) {
    (void)data; (void)p; (void)t; (void)sx; (void)sy;
}
static void on_ptr_button(void *data, struct wl_pointer *p, uint32_t serial,
                          uint32_t t, uint32_t button, uint32_t state) {
    (void)p; (void)t;
    struct client_state *st = (struct client_state *)data;
    st->last_serial = serial;
    printf("EVENT:POINTER_BUTTON %u %u\n", button, state);
    fflush(stdout);
    if (state == WL_POINTER_BUTTON_STATE_PRESSED) {
        if (st->pointer_on_popup) {
            printf("EVENT:POPUP_CLICKED\n");
            fflush(stdout);
            destroy_popup(st);
        } else if (st->pointer_on_sub) {
            printf("EVENT:SUBSURFACE_CLICKED\n");
            fflush(stdout);
        } else if (button == 273u) { /* BTN_RIGHT: open xdg_popup context menu */
            open_popup(st);
        } else {
            st->clicked = !st->clicked;
            paint_and_commit(st);
        }
    }
}
static void on_ptr_axis(void *data, struct wl_pointer *p, uint32_t t, uint32_t axis, wl_fixed_t val) {
    (void)data; (void)p; (void)t;
    printf("EVENT:POINTER_AXIS %u %.1f\n", axis, wl_fixed_to_double(val));
    fflush(stdout);
}
static void on_ptr_frame(void *data, struct wl_pointer *p) { (void)data; (void)p; }
static void on_ptr_axis_source(void *data, struct wl_pointer *p, uint32_t s) { (void)data; (void)p; (void)s; }
static void on_ptr_axis_stop(void *data, struct wl_pointer *p, uint32_t t, uint32_t a) {
    (void)data; (void)p; (void)t;
    printf("EVENT:POINTER_AXIS_STOP %u\n", a);
    fflush(stdout);
}
static void on_ptr_axis_discrete(void *data, struct wl_pointer *p, uint32_t a, int32_t d) {
    (void)data; (void)p;
    printf("EVENT:POINTER_AXIS_DISCRETE %u %d\n", a, d);
    fflush(stdout);
}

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
static void on_ds_target(void *data, struct wl_data_source *s, const char *mime) {
    (void)data; (void)s; (void)mime;
}
static void on_ds_send(void *data, struct wl_data_source *s, const char *mime, int32_t fd) {
    (void)data; (void)s; (void)mime;
    const char *txt = "bridge-external-clip-ok";
    ssize_t unused = write(fd, txt, strlen(txt));
    (void)unused;
    close(fd);
}
static void on_ds_cancelled(void *data, struct wl_data_source *s) {
    struct client_state *st = (struct client_state *)data;
    if (st->clip_source == s) st->clip_source = NULL;
    wl_data_source_destroy(s);
}
static const struct wl_data_source_listener k_ds_listener = {
    .target = on_ds_target,
    .send = on_ds_send,
    .cancelled = on_ds_cancelled,
};

static void publish_client_clipboard(struct client_state *st, uint32_t serial) {
    if (!st->ddm || !st->data_device) return;
    if (st->clip_source) {
        wl_data_source_destroy(st->clip_source);
        st->clip_source = NULL;
    }
    st->clip_source = wl_data_device_manager_create_data_source(st->ddm);
    wl_data_source_add_listener(st->clip_source, &k_ds_listener, st);
    wl_data_source_offer(st->clip_source, "text/plain;charset=utf-8");
    wl_data_device_set_selection(st->data_device, st->clip_source, serial);
    wl_display_flush(st->display);
}

static void on_kb_key(void *data, struct wl_keyboard *k, uint32_t serial,
                      uint32_t t, uint32_t key, uint32_t state) {
    (void)k; (void)t;
    struct client_state *st = (struct client_state *)data;
    st->last_serial = serial;
    printf("EVENT:KEY %u %u\n", key, state);
    fflush(stdout);
    if (key == 46u && state == WL_KEYBOARD_KEY_STATE_PRESSED) { /* KEY_C: publish clipboard text */
        publish_client_clipboard(st, serial);
    }
}
static void on_kb_mods(void *data, struct wl_keyboard *k, uint32_t serial,
                       uint32_t dep, uint32_t lat, uint32_t lock, uint32_t grp) {
    (void)data; (void)k; (void)serial; (void)dep; (void)lat; (void)lock; (void)grp;
}
static void on_kb_repeat(void *data, struct wl_keyboard *k, int32_t rate, int32_t delay) {
    (void)data; (void)k;
    printf("EVENT:REPEAT_INFO %d %d\n", rate, delay);
    fflush(stdout);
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

static void on_offer_mime(void *data, struct wl_data_offer *offer, const char *mime) {
    (void)data;
    if (!mime) return;
    if (strcmp(mime, "image/png") == 0) {
        printf("EVENT:CLIP_OFFER %s\n", mime);
        fflush(stdout);
        int fds[2];
        if (pipe2(fds, O_CLOEXEC) == 0) {
            wl_data_offer_receive(offer, mime, fds[1]);
            close(fds[1]);
            /* flush happens in caller / next roundtrip; store fd via global? Read inline after flush */
            struct client_state *st = (struct client_state *)data;
            wl_display_flush(st->display);
            uint8_t buf[64];
            ssize_t n = read(fds[0], buf, sizeof(buf));
            close(fds[0]);
            if (n >= 4) {
                printf("EVENT:CLIP_BYTES %zd %02x%02x%02x%02x\n",
                       n, buf[0], buf[1], buf[2], buf[3]);
                fflush(stdout);
            }
        }
    }
}
static const struct wl_data_offer_listener k_offer_listener = {
    .offer = on_offer_mime,
};

static void on_dd_offer(void *data, struct wl_data_device *dd, struct wl_data_offer *offer) {
    (void)dd;
    wl_data_offer_add_listener(offer, &k_offer_listener, data);
}
static void on_dd_enter(void *data, struct wl_data_device *dd, uint32_t s,
                        struct wl_surface *surf, wl_fixed_t x, wl_fixed_t y, struct wl_data_offer *o) {
    (void)data; (void)dd; (void)s; (void)surf; (void)x; (void)y; (void)o;
}
static void on_dd_leave(void *data, struct wl_data_device *dd) { (void)data; (void)dd; }
static void on_dd_motion(void *data, struct wl_data_device *dd, uint32_t t, wl_fixed_t x, wl_fixed_t y) {
    (void)data; (void)dd; (void)t; (void)x; (void)y;
}
static void on_dd_drop(void *data, struct wl_data_device *dd) { (void)data; (void)dd; }
static void on_dd_selection(void *data, struct wl_data_device *dd, struct wl_data_offer *offer) {
    (void)data; (void)dd; (void)offer;
}
static const struct wl_data_device_listener k_dd_listener = {
    .data_offer = on_dd_offer,
    .enter = on_dd_enter,
    .leave = on_dd_leave,
    .motion = on_dd_motion,
    .drop = on_dd_drop,
    .selection = on_dd_selection,
};

static void on_decoration_configure(void *data, struct zxdg_toplevel_decoration_v1 *decor,
                                    uint32_t mode) {
    (void)data; (void)decor;
    printf("EVENT:DECORATION mode=%s\n",
           mode == ZXDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE ? "server-side" : "client-side");
    fflush(stdout);
}
static const struct zxdg_toplevel_decoration_v1_listener k_decoration_listener = {
    .configure = on_decoration_configure,
};

static void on_reg_global(void *data, struct wl_registry *reg, uint32_t name,
                          const char *iface, uint32_t ver) {
    (void)ver;
    struct client_state *st = (struct client_state *)data;
    if (strcmp(iface, "wp_fractional_scale_manager_v1") == 0 ||
        strcmp(iface, "zwp_primary_selection_device_manager_v1") == 0 ||
        strcmp(iface, "wp_cursor_shape_manager_v1") == 0 ||
        strcmp(iface, "zxdg_output_manager_v1") == 0) {
        printf("EVENT:GLOBAL %s\n", iface);
        fflush(stdout);
    }
    if (strcmp(iface, wl_compositor_interface.name) == 0) {
        st->compositor = wl_registry_bind(reg, name, &wl_compositor_interface, 4);
    } else if (strcmp(iface, wl_subcompositor_interface.name) == 0) {
        st->subcompositor = wl_registry_bind(reg, name, &wl_subcompositor_interface, 1);
    } else if (strcmp(iface, wl_shm_interface.name) == 0) {
        st->shm = wl_registry_bind(reg, name, &wl_shm_interface, 1);
    } else if (strcmp(iface, xdg_wm_base_interface.name) == 0) {
        st->wm_base = wl_registry_bind(reg, name, &xdg_wm_base_interface, 2);
        xdg_wm_base_add_listener(st->wm_base, &k_wm_base_listener, st);
    } else if (strcmp(iface, wl_seat_interface.name) == 0) {
        st->seat = wl_registry_bind(reg, name, &wl_seat_interface, 5);
        wl_seat_add_listener(st->seat, &k_seat_listener, st);
    } else if (strcmp(iface, wl_data_device_manager_interface.name) == 0) {
        st->ddm = wl_registry_bind(reg, name, &wl_data_device_manager_interface, 3);
    } else if (st->ssd_mode && strcmp(iface, zxdg_decoration_manager_v1_interface.name) == 0) {
        st->decor_mgr = wl_registry_bind(reg, name, &zxdg_decoration_manager_v1_interface, 1);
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
    const char *title = "Phase C Bridged Wayland Client";
    struct client_state st;
    memset(&st, 0, sizeof(st));
    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--csd-subsurface") == 0) {
            st.csd_subsurface_mode = true;
        } else if (strcmp(argv[i], "--ssd") == 0) {
            st.ssd_mode = true;
        } else if (argv[i][0] != '\0') {
            title = argv[i];
        }
    }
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
    if (st.ddm && st.seat) {
        st.data_device = wl_data_device_manager_get_data_device(st.ddm, st.seat);
        wl_data_device_add_listener(st.data_device, &k_dd_listener, &st);
    }

    st.surface = wl_compositor_create_surface(st.compositor);
    if (st.csd_subsurface_mode && st.subcompositor) {
        st.sub_surface = wl_compositor_create_surface(st.compositor);
        st.subsurface = wl_subcompositor_get_subsurface(
            st.subcompositor, st.sub_surface, st.surface);
        wl_subsurface_set_desync(st.subsurface);
    }
    st.xdg_surface = xdg_wm_base_get_xdg_surface(st.wm_base, st.surface);
    xdg_surface_add_listener(st.xdg_surface, &k_xdg_surface_listener, &st);
    st.xdg_toplevel = xdg_surface_get_toplevel(st.xdg_surface);
    xdg_toplevel_add_listener(st.xdg_toplevel, &k_toplevel_listener, &st);
    xdg_toplevel_set_app_id(st.xdg_toplevel, "generix.phase-c-client");
    xdg_toplevel_set_title(st.xdg_toplevel, title);
    if (st.ssd_mode) {
        if (!st.decor_mgr) {
            fprintf(stderr, "--ssd: the compositor does not offer xdg-decoration\n");
            return 1;
        }
        /* Must precede the first commit, so the first configure already carries the mode. */
        st.decoration = zxdg_decoration_manager_v1_get_toplevel_decoration(st.decor_mgr, st.xdg_toplevel);
        zxdg_toplevel_decoration_v1_add_listener(st.decoration, &k_decoration_listener, &st);
        zxdg_toplevel_decoration_v1_set_mode(st.decoration, ZXDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE);
    }
    wl_surface_commit(st.surface);
    wl_display_flush(st.display);

    while (st.running && wl_display_dispatch(st.display) != -1) {
        /* event loop */
    }
    wl_display_disconnect(st.display);
    return 0;
}
