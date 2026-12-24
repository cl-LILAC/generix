/*
 * c/generix_stream_wl_sink.c — Wayland xdg-shell + wl_shm fallback receiver
 * for generix-stream (works on libhal_wlroots.so and standard Wayland WMs).
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_stream_wl_sink.h"
#include "xdg-shell-client-protocol.h"

#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>
#include <xkbcommon/xkbcommon.h>

#define GX_WL_MAX_SURFACES 64u

struct gx_wl_surface {
    bool                 in_use;
    uint32_t             bridge_id;
    struct gx_wl_sink   *sink;

    struct wl_surface   *wl_surf;
    struct xdg_surface  *xdg_surf;
    struct xdg_toplevel *xdg_tl;
    bool                 configured;

    int                  shm_fd;
    uint8_t             *shm_map;
    size_t               shm_cap;
    struct wl_shm_pool  *shm_pool;
    struct wl_buffer    *wl_buf;
    uint32_t             buf_w;
    uint32_t             buf_h;
    uint32_t             buf_stride;
};

struct gx_wl_sink {
    struct wl_display    *display;
    struct wl_registry   *registry;
    struct wl_compositor *compositor;
    struct wl_shm        *shm;
    struct xdg_wm_base   *wm_base;
    struct wl_seat       *seat;
    struct wl_keyboard   *keyboard;
    struct wl_pointer    *pointer;

    struct xkb_context   *xkb_ctx;
    struct xkb_keymap    *xkb_keymap;
    struct xkb_state     *xkb_state;
    uint32_t              mods;

    uint32_t              focused_bid;
    uint32_t              hovered_bid;

    char                  host_label[64];
    gx_wl_sink_cbs_t      cbs;
    void                 *user_data;

    struct gx_wl_surface  surfaces[GX_WL_MAX_SURFACES];
};

static void emit_k2b(gx_wl_sink_t *s, uint16_t kind, uint32_t bid,
                     const void *payload, uint32_t len) {
    if (s && s->cbs.on_k2b_msg) {
        s->cbs.on_k2b_msg(s->user_data, kind, bid, payload, len);
    }
}

static struct gx_wl_surface *find_by_bid(gx_wl_sink_t *s, uint32_t bid) {
    for (uint32_t i = 0; i < GX_WL_MAX_SURFACES; i++) {
        if (s->surfaces[i].in_use && s->surfaces[i].bridge_id == bid) {
            return &s->surfaces[i];
        }
    }
    return NULL;
}

static struct gx_wl_surface *find_by_wl_surface(gx_wl_sink_t *s, struct wl_surface *ws) {
    if (!ws) return NULL;
    for (uint32_t i = 0; i < GX_WL_MAX_SURFACES; i++) {
        if (s->surfaces[i].in_use && s->surfaces[i].wl_surf == ws) {
            return &s->surfaces[i];
        }
    }
    return NULL;
}

static void format_wl_title(char *out, size_t cap, const char *host_label, const char *title) {
    const char *t = (title && title[0]) ? title : "Remote Window";
    if (host_label && host_label[0]) {
        char prefix[72];
        int plen = snprintf(prefix, sizeof(prefix), "[%.63s] ", host_label);
        if (plen > 0 && strncmp(t, prefix, (size_t)plen) != 0 && cap > (size_t)plen + 1u) {
            size_t rem = cap - (size_t)plen - 1u;
            size_t tlen = strlen(t);
            if (tlen > rem) tlen = rem;
            memcpy(out, prefix, (size_t)plen);
            memcpy(out + plen, t, tlen);
            out[plen + tlen] = '\0';
            return;
        }
    }
    snprintf(out, cap, "%s", t);
}

/* --------------------------------------------------------------------------
 * xdg_wm_base / xdg_surface / xdg_toplevel listeners
 * -------------------------------------------------------------------------- */
static void on_wm_base_ping(void *data, struct xdg_wm_base *wm, uint32_t serial) {
    (void)data;
    xdg_wm_base_pong(wm, serial);
}

static const struct xdg_wm_base_listener k_wm_base_listener = {
    .ping = on_wm_base_ping,
};

static void on_xdg_surface_configure(void *data, struct xdg_surface *xs, uint32_t serial) {
    struct gx_wl_surface *surf = (struct gx_wl_surface *)data;
    xdg_surface_ack_configure(xs, serial);
    surf->configured = true;
    if (surf->wl_buf && surf->wl_surf) {
        wl_surface_attach(surf->wl_surf, surf->wl_buf, 0, 0);
        wl_surface_damage_buffer(surf->wl_surf, 0, 0, (int32_t)surf->buf_w, (int32_t)surf->buf_h);
        wl_surface_commit(surf->wl_surf);
    }
}

static const struct xdg_surface_listener k_xdg_surface_listener = {
    .configure = on_xdg_surface_configure,
};

static void on_xdg_toplevel_configure(void *data, struct xdg_toplevel *tl,
                                      int32_t w, int32_t h, struct wl_array *states) {
    (void)tl;
    (void)states;
    struct gx_wl_surface *surf = (struct gx_wl_surface *)data;
    if (w > 0 && h > 0) {
        kms_k2b_configure_t cfg = { (uint32_t)w, (uint32_t)h, 0u };
        emit_k2b(surf->sink, KMS_K2B_SURFACE_CONFIGURE, surf->bridge_id, &cfg, sizeof(cfg));
    }
}

static void on_xdg_toplevel_close(void *data, struct xdg_toplevel *tl) {
    (void)tl;
    struct gx_wl_surface *surf = (struct gx_wl_surface *)data;
    emit_k2b(surf->sink, KMS_K2B_SURFACE_CLOSE, surf->bridge_id, NULL, 0);
}

static void on_xdg_toplevel_configure_bounds(void *data, struct xdg_toplevel *tl,
                                             int32_t w, int32_t h) {
    (void)data; (void)tl; (void)w; (void)h;
}

static void on_xdg_toplevel_wm_capabilities(void *data, struct xdg_toplevel *tl,
                                            struct wl_array *caps) {
    (void)data; (void)tl; (void)caps;
}

static const struct xdg_toplevel_listener k_xdg_toplevel_listener = {
    .configure = on_xdg_toplevel_configure,
    .close = on_xdg_toplevel_close,
    .configure_bounds = on_xdg_toplevel_configure_bounds,
    .wm_capabilities = on_xdg_toplevel_wm_capabilities,
};

/* --------------------------------------------------------------------------
 * wl_keyboard & wl_pointer listeners
 * -------------------------------------------------------------------------- */
static void on_kb_keymap(void *data, struct wl_keyboard *kb, uint32_t fmt, int32_t fd, uint32_t sz) {
    (void)kb;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    if (fmt == WL_KEYBOARD_KEYMAP_FORMAT_XKB_V1 && s->xkb_ctx && sz > 0) {
        char *m = (char *)mmap(NULL, sz, PROT_READ, MAP_PRIVATE, fd, 0);
        if (m != MAP_FAILED) {
            if (s->xkb_state) { xkb_state_unref(s->xkb_state); s->xkb_state = NULL; }
            if (s->xkb_keymap) { xkb_keymap_unref(s->xkb_keymap); s->xkb_keymap = NULL; }
            s->xkb_keymap = xkb_keymap_new_from_string(s->xkb_ctx, m,
                                                       XKB_KEYMAP_FORMAT_TEXT_V1,
                                                       XKB_KEYMAP_COMPILE_NO_FLAGS);
            if (s->xkb_keymap) {
                s->xkb_state = xkb_state_new(s->xkb_keymap);
            }
            munmap(m, sz);
        }
    }
    close(fd);
}

static void on_kb_enter(void *data, struct wl_keyboard *kb, uint32_t serial,
                        struct wl_surface *surface, struct wl_array *keys) {
    (void)kb; (void)serial; (void)keys;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    struct gx_wl_surface *surf = find_by_wl_surface(s, surface);
    s->focused_bid = surf ? surf->bridge_id : 0u;
    emit_k2b(s, KMS_K2B_SURFACE_FOCUS, s->focused_bid, NULL, 0);
}

static void on_kb_leave(void *data, struct wl_keyboard *kb, uint32_t serial,
                        struct wl_surface *surface) {
    (void)kb; (void)serial; (void)surface;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    s->focused_bid = 0u;
    emit_k2b(s, KMS_K2B_SURFACE_FOCUS, 0u, NULL, 0);
}

static void on_kb_key(void *data, struct wl_keyboard *kb, uint32_t serial,
                      uint32_t time_ms, uint32_t key, uint32_t state) {
    (void)kb; (void)serial; (void)time_ms;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    if (s->focused_bid == 0u) return;
    uint32_t keysym = 0u;
    if (s->xkb_state) {
        keysym = (uint32_t)xkb_state_key_get_one_sym(s->xkb_state, key + 8u);
    }
    kms_k2b_input_key_t k = { key, keysym, s->mods, state };
    emit_k2b(s, KMS_K2B_INPUT_KEY, s->focused_bid, &k, sizeof(k));
}

static void on_kb_modifiers(void *data, struct wl_keyboard *kb, uint32_t serial,
                            uint32_t dep, uint32_t lat, uint32_t loc, uint32_t grp) {
    (void)kb; (void)serial;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    if (s->xkb_state) {
        xkb_state_update_mask(s->xkb_state, dep, lat, loc, 0, 0, grp);
    }
    s->mods = dep | lat | loc;
}

static void on_kb_repeat_info(void *data, struct wl_keyboard *kb, int32_t rate, int32_t delay) {
    (void)data; (void)kb; (void)rate; (void)delay;
}

static const struct wl_keyboard_listener k_kb_listener = {
    .keymap = on_kb_keymap,
    .enter = on_kb_enter,
    .leave = on_kb_leave,
    .key = on_kb_key,
    .modifiers = on_kb_modifiers,
    .repeat_info = on_kb_repeat_info,
};

static void on_ptr_enter(void *data, struct wl_pointer *ptr, uint32_t serial,
                         struct wl_surface *surface, wl_fixed_t sx, wl_fixed_t sy) {
    (void)ptr; (void)serial;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    struct gx_wl_surface *surf = find_by_wl_surface(s, surface);
    s->hovered_bid = surf ? surf->bridge_id : 0u;
    kms_k2b_pointer_motion_t pm = { (float)wl_fixed_to_double(sx), (float)wl_fixed_to_double(sy) };
    emit_k2b(s, KMS_K2B_INPUT_POINTER_MOTION, s->hovered_bid, &pm, sizeof(pm));
}

static void on_ptr_leave(void *data, struct wl_pointer *ptr, uint32_t serial,
                         struct wl_surface *surface) {
    (void)ptr; (void)serial; (void)surface;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    s->hovered_bid = 0u;
    kms_k2b_pointer_motion_t pm = { 0.0f, 0.0f };
    emit_k2b(s, KMS_K2B_INPUT_POINTER_MOTION, 0u, &pm, sizeof(pm));
}

static void on_ptr_motion(void *data, struct wl_pointer *ptr, uint32_t time_ms,
                          wl_fixed_t sx, wl_fixed_t sy) {
    (void)ptr; (void)time_ms;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    if (s->hovered_bid == 0u) return;
    kms_k2b_pointer_motion_t pm = { (float)wl_fixed_to_double(sx), (float)wl_fixed_to_double(sy) };
    emit_k2b(s, KMS_K2B_INPUT_POINTER_MOTION, s->hovered_bid, &pm, sizeof(pm));
}

static void on_ptr_button(void *data, struct wl_pointer *ptr, uint32_t serial,
                          uint32_t time_ms, uint32_t button, uint32_t state) {
    (void)ptr; (void)serial; (void)time_ms;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    if (s->hovered_bid == 0u) return;
    kms_k2b_pointer_button_t pb = { button, state, s->mods };
    emit_k2b(s, KMS_K2B_INPUT_POINTER_BUTTON, s->hovered_bid, &pb, sizeof(pb));
}

static void on_ptr_axis(void *data, struct wl_pointer *ptr, uint32_t time_ms,
                        uint32_t axis, wl_fixed_t value) {
    (void)ptr; (void)time_ms;
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    if (s->hovered_bid == 0u) return;
    float v = (float)wl_fixed_to_double(value);
    kms_k2b_pointer_axis_t pa = { 0u, 0, (axis == WL_POINTER_AXIS_HORIZONTAL_SCROLL) ? v : 0.0f,
                                         (axis == WL_POINTER_AXIS_VERTICAL_SCROLL) ? v : 0.0f };
    emit_k2b(s, KMS_K2B_INPUT_POINTER_AXIS, s->hovered_bid, &pa, sizeof(pa));
}

static void on_ptr_frame(void *d, struct wl_pointer *p) { (void)d; (void)p; }
static void on_ptr_axis_source(void *d, struct wl_pointer *p, uint32_t s) { (void)d; (void)p; (void)s; }
static void on_ptr_axis_stop(void *d, struct wl_pointer *p, uint32_t t, uint32_t a) { (void)d; (void)p; (void)t; (void)a; }
static void on_ptr_axis_discrete(void *d, struct wl_pointer *p, uint32_t a, int32_t disc) {
    (void)p;
    gx_wl_sink_t *s = (gx_wl_sink_t *)d;
    if (s->hovered_bid == 0u) return;
    kms_k2b_pointer_axis_t pa = { 0u, disc,
                                  (a == WL_POINTER_AXIS_HORIZONTAL_SCROLL) ? (float)disc * 15.0f : 0.0f,
                                  (a == WL_POINTER_AXIS_VERTICAL_SCROLL) ? (float)disc * 15.0f : 0.0f };
    emit_k2b(s, KMS_K2B_INPUT_POINTER_AXIS, s->hovered_bid, &pa, sizeof(pa));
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

static void on_seat_caps(void *data, struct wl_seat *seat, uint32_t caps) {
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    if ((caps & WL_SEAT_CAPABILITY_KEYBOARD) && !s->keyboard) {
        s->keyboard = wl_seat_get_keyboard(seat);
        wl_keyboard_add_listener(s->keyboard, &k_kb_listener, s);
    }
    if ((caps & WL_SEAT_CAPABILITY_POINTER) && !s->pointer) {
        s->pointer = wl_seat_get_pointer(seat);
        wl_pointer_add_listener(s->pointer, &k_ptr_listener, s);
    }
}

static void on_seat_name(void *d, struct wl_seat *s, const char *n) { (void)d; (void)s; (void)n; }

static const struct wl_seat_listener k_seat_listener = {
    .capabilities = on_seat_caps,
    .name = on_seat_name,
};

static void on_registry_global(void *data, struct wl_registry *reg, uint32_t id,
                               const char *iface, uint32_t ver) {
    gx_wl_sink_t *s = (gx_wl_sink_t *)data;
    if (strcmp(iface, wl_compositor_interface.name) == 0) {
        s->compositor = (struct wl_compositor *)wl_registry_bind(reg, id, &wl_compositor_interface, ver < 4 ? ver : 4);
    } else if (strcmp(iface, wl_shm_interface.name) == 0) {
        s->shm = (struct wl_shm *)wl_registry_bind(reg, id, &wl_shm_interface, 1);
    } else if (strcmp(iface, xdg_wm_base_interface.name) == 0) {
        s->wm_base = (struct xdg_wm_base *)wl_registry_bind(reg, id, &xdg_wm_base_interface, ver < 2 ? ver : 2);
        xdg_wm_base_add_listener(s->wm_base, &k_wm_base_listener, s);
    } else if (strcmp(iface, wl_seat_interface.name) == 0) {
        s->seat = (struct wl_seat *)wl_registry_bind(reg, id, &wl_seat_interface, ver < 5 ? ver : 5);
        wl_seat_add_listener(s->seat, &k_seat_listener, s);
    }
}

static void on_registry_remove(void *d, struct wl_registry *r, uint32_t id) { (void)d; (void)r; (void)id; }

static const struct wl_registry_listener k_registry_listener = {
    .global = on_registry_global,
    .global_remove = on_registry_remove,
};

/* --------------------------------------------------------------------------
 * Public API
 * -------------------------------------------------------------------------- */
gx_wl_sink_t *gx_wl_sink_create(const char *host_label,
                                gx_wl_sink_cbs_t cbs,
                                void *user_data) {
    struct wl_display *dpy = wl_display_connect(NULL);
    if (!dpy) return NULL;

    gx_wl_sink_t *s = (gx_wl_sink_t *)calloc(1, sizeof(*s));
    if (!s) {
        wl_display_disconnect(dpy);
        return NULL;
    }
    s->display = dpy;
    s->cbs = cbs;
    s->user_data = user_data;
    if (host_label) snprintf(s->host_label, sizeof(s->host_label), "%s", host_label);
    for (uint32_t i = 0; i < GX_WL_MAX_SURFACES; i++) s->surfaces[i].shm_fd = -1;
    s->xkb_ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);

    s->registry = wl_display_get_registry(dpy);
    wl_registry_add_listener(s->registry, &k_registry_listener, s);
    wl_display_roundtrip(dpy);
    wl_display_roundtrip(dpy);

    if (!s->compositor || !s->shm || !s->wm_base) {
        gx_wl_sink_destroy(s);
        return NULL;
    }
    return s;
}

static void destroy_surface(struct gx_wl_surface *surf) {
    if (!surf->in_use) return;
    if (surf->wl_buf) { wl_buffer_destroy(surf->wl_buf); surf->wl_buf = NULL; }
    if (surf->shm_pool) { wl_shm_pool_destroy(surf->shm_pool); surf->shm_pool = NULL; }
    if (surf->shm_map && surf->shm_cap > 0) {
        munmap(surf->shm_map, surf->shm_cap);
        surf->shm_map = NULL;
        surf->shm_cap = 0;
    }
    if (surf->shm_fd >= 0) { close(surf->shm_fd); surf->shm_fd = -1; }
    if (surf->xdg_tl) { xdg_toplevel_destroy(surf->xdg_tl); surf->xdg_tl = NULL; }
    if (surf->xdg_surf) { xdg_surface_destroy(surf->xdg_surf); surf->xdg_surf = NULL; }
    if (surf->wl_surf) { wl_surface_destroy(surf->wl_surf); surf->wl_surf = NULL; }
    surf->in_use = false;
    surf->bridge_id = 0;
    surf->configured = false;
}

void gx_wl_sink_unmap_all(gx_wl_sink_t *sink) {
    if (!sink) return;
    for (uint32_t i = 0; i < GX_WL_MAX_SURFACES; i++) {
        destroy_surface(&sink->surfaces[i]);
    }
    if (sink->display) wl_display_flush(sink->display);
}

void gx_wl_sink_destroy(gx_wl_sink_t *sink) {
    if (!sink) return;
    gx_wl_sink_unmap_all(sink);
    if (sink->xkb_state) xkb_state_unref(sink->xkb_state);
    if (sink->xkb_keymap) xkb_keymap_unref(sink->xkb_keymap);
    if (sink->xkb_ctx) xkb_context_unref(sink->xkb_ctx);
    if (sink->keyboard) wl_keyboard_destroy(sink->keyboard);
    if (sink->pointer) wl_pointer_destroy(sink->pointer);
    if (sink->seat) wl_seat_destroy(sink->seat);
    if (sink->wm_base) xdg_wm_base_destroy(sink->wm_base);
    if (sink->shm) wl_shm_destroy(sink->shm);
    if (sink->compositor) wl_compositor_destroy(sink->compositor);
    if (sink->registry) wl_registry_destroy(sink->registry);
    if (sink->display) wl_display_disconnect(sink->display);
    free(sink);
}

int gx_wl_sink_fd(const gx_wl_sink_t *sink) {
    return (sink && sink->display) ? wl_display_get_fd(sink->display) : -1;
}

int gx_wl_sink_dispatch(gx_wl_sink_t *sink) {
    if (!sink || !sink->display) return -1;
    while (wl_display_prepare_read(sink->display) != 0) {
        if (wl_display_dispatch_pending(sink->display) < 0) return -1;
    }
    if (wl_display_read_events(sink->display) < 0) return -1;
    if (wl_display_dispatch_pending(sink->display) < 0) return -1;
    wl_display_flush(sink->display);
    return 0;
}

void gx_wl_sink_flush(gx_wl_sink_t *sink) {
    if (sink && sink->display) wl_display_flush(sink->display);
}

int gx_wl_sink_map_surface(gx_wl_sink_t *sink, uint32_t bridge_id,
                           const char *app_id, const char *title,
                           uint32_t init_w, uint32_t init_h) {
    (void)init_w; (void)init_h;
    if (!sink || bridge_id == 0u) return -1;
    struct gx_wl_surface *surf = find_by_bid(sink, bridge_id);
    if (surf) {
        gx_wl_sink_update_meta(sink, bridge_id, app_id, title);
        return 0;
    }
    for (uint32_t i = 0; i < GX_WL_MAX_SURFACES; i++) {
        if (!sink->surfaces[i].in_use) {
            surf = &sink->surfaces[i];
            break;
        }
    }
    if (!surf) return -1;

    memset(surf, 0, sizeof(*surf));
    surf->in_use = true;
    surf->bridge_id = bridge_id;
    surf->sink = sink;
    surf->shm_fd = -1;

    surf->wl_surf = wl_compositor_create_surface(sink->compositor);
    surf->xdg_surf = xdg_wm_base_get_xdg_surface(sink->wm_base, surf->wl_surf);
    xdg_surface_add_listener(surf->xdg_surf, &k_xdg_surface_listener, surf);
    surf->xdg_tl = xdg_surface_get_toplevel(surf->xdg_surf);
    xdg_toplevel_add_listener(surf->xdg_tl, &k_xdg_toplevel_listener, surf);

    char full_title[320];
    format_wl_title(full_title, sizeof(full_title), sink->host_label, title);
    xdg_toplevel_set_title(surf->xdg_tl, full_title);
    if (app_id && app_id[0]) xdg_toplevel_set_app_id(surf->xdg_tl, app_id);

    wl_surface_commit(surf->wl_surf);
    wl_display_flush(sink->display);
    return 0;
}

void gx_wl_sink_update_meta(gx_wl_sink_t *sink, uint32_t bridge_id,
                            const char *app_id, const char *title) {
    struct gx_wl_surface *surf = find_by_bid(sink, bridge_id);
    if (!surf || !surf->xdg_tl) return;
    char full_title[320];
    format_wl_title(full_title, sizeof(full_title), sink->host_label, title);
    xdg_toplevel_set_title(surf->xdg_tl, full_title);
    if (app_id && app_id[0]) xdg_toplevel_set_app_id(surf->xdg_tl, app_id);
    wl_display_flush(sink->display);
}

void gx_wl_sink_unmap_surface(gx_wl_sink_t *sink, uint32_t bridge_id) {
    struct gx_wl_surface *surf = find_by_bid(sink, bridge_id);
    if (!surf) return;
    destroy_surface(surf);
    if (sink->display) wl_display_flush(sink->display);
}

static int ensure_wl_shm(gx_wl_sink_t *sink, struct gx_wl_surface *surf,
                         uint32_t w, uint32_t h, uint32_t pixel_format) {
    uint32_t stride = w * 4u;
    size_t need = (size_t)stride * (size_t)h;
    if (surf->wl_buf && surf->buf_w == w && surf->buf_h == h && surf->shm_map && surf->shm_cap >= need) {
        return 0;
    }

    if (surf->wl_buf) { wl_buffer_destroy(surf->wl_buf); surf->wl_buf = NULL; }
    if (surf->shm_pool) { wl_shm_pool_destroy(surf->shm_pool); surf->shm_pool = NULL; }

    if (!surf->shm_map || surf->shm_cap < need) {
        if (surf->shm_map && surf->shm_cap > 0) {
            munmap(surf->shm_map, surf->shm_cap);
            surf->shm_map = NULL;
            surf->shm_cap = 0;
        }
        if (surf->shm_fd >= 0) { close(surf->shm_fd); surf->shm_fd = -1; }

        int fd = memfd_create("gx-stream-wl-shm", MFD_CLOEXEC);
        if (fd < 0) return -1;
        if (ftruncate(fd, (off_t)need) != 0) { close(fd); return -1; }
        void *m = mmap(NULL, need, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
        if (m == MAP_FAILED) { close(fd); return -1; }
        surf->shm_fd = fd;
        surf->shm_map = (uint8_t *)m;
        surf->shm_cap = need;
    }

    surf->shm_pool = wl_shm_create_pool(sink->shm, surf->shm_fd, (int32_t)surf->shm_cap);
    if (!surf->shm_pool) return -1;
    uint32_t wl_fmt = (pixel_format == KMS_BRIDGE_SHM_XRGB8888)
                          ? WL_SHM_FORMAT_XRGB8888
                          : WL_SHM_FORMAT_ARGB8888;
    surf->wl_buf = wl_shm_pool_create_buffer(surf->shm_pool, 0,
                                             (int32_t)w, (int32_t)h,
                                             (int32_t)stride, wl_fmt);
    if (!surf->wl_buf) return -1;
    surf->buf_w = w;
    surf->buf_h = h;
    surf->buf_stride = stride;
    return 0;
}

int gx_wl_sink_commit_pixels(gx_wl_sink_t *sink, uint32_t bridge_id,
                             uint32_t width, uint32_t height,
                             uint32_t pixel_format,
                             int32_t dmg_x, int32_t dmg_y,
                             uint32_t dmg_w, uint32_t dmg_h,
                             const uint8_t *rect_pixels, uint32_t rect_stride) {
    struct gx_wl_surface *surf = find_by_bid(sink, bridge_id);
    if (!surf || width == 0 || height == 0 || !rect_pixels) return -1;
    if (ensure_wl_shm(sink, surf, width, height, pixel_format) != 0) return -1;

    int32_t x0 = dmg_x < 0 ? 0 : dmg_x;
    int32_t y0 = dmg_y < 0 ? 0 : dmg_y;
    uint32_t rw = dmg_w, rh = dmg_h;
    if ((uint32_t)x0 + rw > width) rw = (width > (uint32_t)x0) ? (width - (uint32_t)x0) : 0u;
    if ((uint32_t)y0 + rh > height) rh = (height > (uint32_t)y0) ? (height - (uint32_t)y0) : 0u;

    for (uint32_t row = 0; row < rh; row++) {
        memcpy(surf->shm_map + (size_t)(y0 + (int32_t)row) * surf->buf_stride + (size_t)x0 * 4u,
               rect_pixels + (size_t)row * rect_stride,
               (size_t)rw * 4u);
    }

    if (surf->configured) {
        wl_surface_attach(surf->wl_surf, surf->wl_buf, 0, 0);
        wl_surface_damage_buffer(surf->wl_surf, x0, y0, (int32_t)rw, (int32_t)rh);
        wl_surface_commit(surf->wl_surf);
        wl_display_flush(sink->display);
    }
    return 0;
}
