/*
 * c/generix_wl_bridge.c — Phase C Out-of-Process Rootless Wayland / X11
 * Compatibility Bridge for build/libhal_kms.so.
 *
 * Runs as a separate, unprivileged, fault-isolated process (WSLg / Sommelier /
 * Qubes pattern). Speaks Wayland (xdg-shell, xdg-decoration, wl_shm,
 * zwp_linux_dmabuf_v1, wl_seat, wl_data_device) + optional XWayland via
 * headless wlroots-0.20, and forwards zero-copy DMA-BUF (or memfd SHM) buffers
 * and input/clipboard events over AF_UNIX SOCK_SEQPACKET + SCM_RIGHTS to
 * build/libhal_kms.so.
 *
 * If this process crashes or is killed, SBCL and build/libhal_kms.so keep
 * running uninterrupted, cleanly unmap all bridged surfaces, and accept a
 * fresh reconnect.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "hal.h"
#include "hal_kms_bridge_proto.h"

#include <drm_fourcc.h>
#include <errno.h>
#include <fcntl.h>
#include <math.h>
#include <poll.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <time.h>
#include <unistd.h>
#include <wayland-server-core.h>
#include <xkbcommon/xkbcommon.h>

#include <wlr/backend/headless.h>
#include <wlr/interfaces/wlr_buffer.h>
#include <wlr/interfaces/wlr_keyboard.h>
#include <wlr/render/allocator.h>
#include <wlr/render/dmabuf.h>
#include <wlr/render/drm_format_set.h>
#include <wlr/render/pass.h>
#include <wlr/render/wlr_renderer.h>
#include <wlr/render/wlr_texture.h>
#include <wlr/types/wlr_compositor.h>
#include <wlr/types/wlr_cursor_shape_v1.h>
#include <wlr/types/wlr_data_device.h>
#include <wlr/types/wlr_fractional_scale_v1.h>
#include <wlr/types/wlr_linux_dmabuf_v1.h>
#include <wlr/types/wlr_output.h>
#include <wlr/types/wlr_output_layout.h>
#include <wlr/types/wlr_primary_selection.h>
#include <wlr/types/wlr_primary_selection_v1.h>
#include <wlr/types/wlr_relative_pointer_v1.h>
#include <wlr/types/wlr_seat.h>
#include <wlr/types/wlr_subcompositor.h>
#include <wlr/types/wlr_viewporter.h>
#include <wlr/types/wlr_xdg_activation_v1.h>
#include <wlr/types/wlr_xdg_decoration_v1.h>
#include <wlr/types/wlr_xdg_shell.h>
#include <wlr/util/log.h>
#include <wlr/xwayland.h>
#include "xdg-output-unstable-v1-protocol.h"
#include "xdg-output-unstable-v1-protocol.c"

struct bridge_state;
struct bridge_surface;

struct bridge_subsurface {
    struct wl_list link;
    struct bridge_surface *root;
    struct wlr_subsurface *wlr_sub;
    struct wl_listener commit;
    struct wl_listener new_subsurface;
    struct wl_listener destroy;
};

struct bridge_surface {
    struct wl_list link;
    struct bridge_state *st;
    uint32_t bridge_id;
    bool is_xwayland;
    bool is_popup;
    bool mapped;
    bool csd;
    bool deco_valid;

    struct wlr_xdg_toplevel *xdg_tl;
    struct wlr_xdg_popup *xdg_popup;
    struct wlr_xwayland_surface *xw_surf;
    struct wlr_surface *wlr_surf;
    bool     xw_associated;
    bool     xw_has_pos;
    bool     xw_has_size;
    int16_t  xw_x;
    int16_t  xw_y;
    uint16_t xw_conf_w;
    uint16_t xw_conf_h;

    /* Per-surface reusable offscreen buffer for subsurface compositing / CSD cropping */
    struct wlr_buffer *comp_buf;
    uint32_t comp_w;
    uint32_t comp_h;

    /* Per-surface reusable memfd for zero-socket-copy SHM fallback */
    int      shm_fd;
    uint8_t *shm_map;
    size_t   shm_cap;

    struct wl_list subsurfaces;
    struct wl_listener new_subsurface;

    struct wl_listener map;
    struct wl_listener unmap;
    struct wl_listener commit;
    struct wl_listener destroy;
    struct wl_listener set_title;
    struct wl_listener set_app_id;
    struct wl_listener req_move;
    struct wl_listener req_resize;
    struct wl_listener req_maximize;
    struct wl_listener req_minimize;
    struct wl_listener req_fullscreen;
    struct wl_listener req_configure;
    struct wl_listener req_activate;
    struct wl_listener associate;
    struct wl_listener dissociate;
    struct wl_listener set_geometry;
    struct wl_listener set_override_redirect;
    struct wl_listener set_window_type;
    struct wl_listener set_decorations;
    struct wl_listener focus_in;
};

struct bridge_clip_source {
    struct wlr_data_source base;
    uint8_t *data;
    size_t len;
};

struct bridge_clip_read {
    struct bridge_state *st;
    struct wl_event_source *ev;
    int fd;
    bool is_text;
    char mime[128];
    char *text_buf;
    size_t text_len;
    size_t text_cap;
    int mem_fd;
    size_t bin_len;
};

struct bridge_state {
    int sock_fd;
    struct wl_display *wl_display;
    struct wl_event_loop *wl_loop;
    struct wl_event_source *sock_ev;

    struct wlr_backend *backend;
    struct wlr_renderer *renderer;
    struct wlr_allocator *allocator;
    struct wlr_compositor *compositor;
    struct wlr_output_layout *output_layout;
    struct wlr_output *headless_out;
    struct wlr_xdg_shell *xdg_shell;
    struct wlr_xdg_decoration_manager_v1 *xdg_deco;
    struct wlr_xdg_activation_v1 *xdg_activation;
    struct wlr_cursor_shape_manager_v1 *cursor_shape_mgr;
    struct wlr_relative_pointer_manager_v1 *rel_ptr_mgr;
    struct wlr_seat *seat;
    struct wlr_keyboard vkb;
    struct wlr_xwayland *xwayland;

    struct wl_listener new_xdg_toplevel;
    struct wl_listener new_xdg_popup;
    struct wl_listener new_xdg_deco;
    struct wl_listener xdg_activation_req;
    struct wl_listener new_xw_surface;
    struct wl_listener xw_ready;
    struct wl_listener req_set_selection;
    struct wl_listener req_set_primary_selection;
    struct wl_listener req_cursor_shape;

    struct wl_list surfaces;
    struct wl_global *xdg_output_global;
    struct wl_list xdg_outputs;
    uint32_t next_bridge_id;
    uint32_t output_w;
    uint32_t output_h;
    float    output_scale;
    float    xw_scale;
    int      xw_scale_native;
    uint32_t offered_xw_focus_bid;
    char wayland_display[64];
    char xwayland_display[64];
    bool enable_xwayland;
    bool shm_only;
    bool clip_from_kms;
    uint32_t last_ptr_bid;
    double   last_ptr_sx;
    double   last_ptr_sy;
    struct bridge_clip_read *active_clip_read;
};

static struct wl_display *g_sig_display = NULL;

static void on_term_signal(int sig) {
    (void)sig;
    if (g_sig_display) wl_display_terminate(g_sig_display);
}

static uint32_t now_msec(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint32_t)(ts.tv_sec * 1000u + ts.tv_nsec / 1000000u);
}

static inline int bridge_roundf_int(float f) {
    return (int)(f >= 0.0f ? (f + 0.5f) : (f - 0.5f));
}

static inline float bridge_xw_scale(const struct bridge_state *st) {
    if (!st || !st->xw_scale_native) return 1.0f;
    return (st->output_scale > 1.001f) ? st->output_scale : 1.0f;
}

static inline int bridge_scale_to_xw(int v, float s) {
    if (s <= 1.001f) return v;
    return bridge_roundf_int((float)v * s);
}

static inline int bridge_scale_from_xw(int v, float s) {
    if (s <= 1.001f) return v;
    return bridge_roundf_int((float)v / s);
}

static inline int bridge_scale_dim_to_xw(int v, float s) {
    if (v <= 0) return 0;
    int r = bridge_scale_to_xw(v, s);
    return r > 0 ? r : 1;
}

static inline int bridge_scale_dim_from_xw(int v, float s) {
    if (v <= 0) return 0;
    int r = bridge_scale_from_xw(v, s);
    return r > 0 ? r : 1;
}

/* --------------------------------------------------------------------------
 * Custom zxdg_output_manager_v1 (mirrors c/hal_outputs.c):
 * sends logical coordinates to Wayland clients and xw_scale-multiplied
 * coordinates to XWayland when :xwayland-scaling :native so X11's root screen
 * matches native physical pixels without clipping windows or pointer input.
 * -------------------------------------------------------------------------- */
struct bridge_xdg_output_res {
    struct wl_list      link;
    struct bridge_state *st;
    struct wl_resource  *resource;
    struct wlr_output   *output;
};

static bool bridge_xdg_output_client_is_xwayland(struct bridge_state *st, struct wl_client *client) {
    return st && st->xwayland && st->xwayland->server &&
           st->xwayland->server->client != NULL &&
           st->xwayland->server->client == client;
}

static void bridge_send_one_xdg_output(struct bridge_xdg_output_res *item, bool send_meta) {
    struct bridge_state *st = item->st;
    if (!item->output || !item->output->enabled || !st->output_layout) return;
    struct wlr_box box;
    wlr_output_layout_get_box(st->output_layout, item->output, &box);
    if (wlr_box_empty(&box)) return;

    struct wl_client *client = wl_resource_get_client(item->resource);
    float s = bridge_xdg_output_client_is_xwayland(st, client) ? st->xw_scale : 1.0f;
    int32_t lx = bridge_scale_to_xw(box.x, s);
    int32_t ly = bridge_scale_to_xw(box.y, s);
    int32_t lw = bridge_scale_dim_to_xw(box.width, s);
    int32_t lh = bridge_scale_dim_to_xw(box.height, s);

    uint32_t ver = wl_resource_get_version(item->resource);
    zxdg_output_v1_send_logical_position(item->resource, lx, ly);
    zxdg_output_v1_send_logical_size(item->resource, lw, lh);
    if (send_meta && ver >= ZXDG_OUTPUT_V1_NAME_SINCE_VERSION && item->output->name) {
        zxdg_output_v1_send_name(item->resource, item->output->name);
    }
    if (send_meta && ver >= ZXDG_OUTPUT_V1_DESCRIPTION_SINCE_VERSION && item->output->description) {
        zxdg_output_v1_send_description(item->resource, item->output->description);
    }
    if (ver < 3) {
        zxdg_output_v1_send_done(item->resource);
    }
    wlr_output_schedule_done(item->output);
}

static void bridge_send_xdg_outputs(struct bridge_state *st) {
    if (!st) return;
    struct bridge_xdg_output_res *item;
    wl_list_for_each(item, &st->xdg_outputs, link) {
        bridge_send_one_xdg_output(item, false);
    }
}

static void bridge_xdg_output_handle_destroy(struct wl_client *client, struct wl_resource *resource) {
    (void)client;
    wl_resource_destroy(resource);
}

static const struct zxdg_output_v1_interface k_bridge_xdg_output_impl = {
    .destroy = bridge_xdg_output_handle_destroy,
};

static void bridge_xdg_output_resource_destroy(struct wl_resource *resource) {
    struct bridge_xdg_output_res *item = wl_resource_get_user_data(resource);
    if (!item) return;
    wl_list_remove(&item->link);
    free(item);
}

static void bridge_xdg_output_mgr_destroy(struct wl_client *client, struct wl_resource *resource) {
    (void)client;
    wl_resource_destroy(resource);
}

static void bridge_xdg_output_mgr_get(struct wl_client *client,
                                      struct wl_resource *resource,
                                      uint32_t id,
                                      struct wl_resource *output_resource) {
    struct bridge_state *st = wl_resource_get_user_data(resource);
    struct wlr_output *out = wlr_output_from_resource(output_resource);
    struct wl_resource *res = wl_resource_create(client, &zxdg_output_v1_interface,
                                                 wl_resource_get_version(resource), id);
    if (!res) {
        wl_resource_post_no_memory(resource);
        return;
    }
    struct bridge_xdg_output_res *item = calloc(1, sizeof(*item));
    if (!item) {
        wl_resource_destroy(res);
        wl_resource_post_no_memory(resource);
        return;
    }
    item->st = st;
    item->resource = res;
    item->output = out;
    wl_list_insert(&st->xdg_outputs, &item->link);
    wl_resource_set_implementation(res, &k_bridge_xdg_output_impl, item,
                                   bridge_xdg_output_resource_destroy);
    bridge_send_one_xdg_output(item, true);
}

static const struct zxdg_output_manager_v1_interface k_bridge_xdg_output_mgr_impl = {
    .destroy = bridge_xdg_output_mgr_destroy,
    .get_xdg_output = bridge_xdg_output_mgr_get,
};

static void bind_bridge_xdg_output_manager(struct wl_client *client, void *data,
                                           uint32_t version, uint32_t id) {
    struct wl_resource *res = wl_resource_create(client, &zxdg_output_manager_v1_interface,
                                                 version, id);
    if (!res) {
        wl_client_post_no_memory(client);
        return;
    }
    wl_resource_set_implementation(res, &k_bridge_xdg_output_mgr_impl, data, NULL);
}

static void bridge_init_xdg_output(struct bridge_state *st) {
    st->xdg_output_global = wl_global_create(st->wl_display,
                                             &zxdg_output_manager_v1_interface,
                                             3, st, bind_bridge_xdg_output_manager);
}

static void send_hello(struct bridge_state *st) {
    kms_b2k_hello_t h;
    memset(&h, 0, sizeof(h));
    snprintf(h.wayland_display, sizeof(h.wayland_display), "%s", st->wayland_display);
    snprintf(h.xwayland_display, sizeof(h.xwayland_display), "%s", st->xwayland_display);
    kms_bridge_send_msg(st->sock_fd, KMS_B2K_HELLO, 0, &h, sizeof(h), -1);
}

static struct bridge_surface *find_surface(struct bridge_state *st, uint32_t bid) {
    if (!bid) return NULL;
    struct bridge_surface *s;
    wl_list_for_each(s, &st->surfaces, link) {
        if (s->bridge_id == bid) return s;
    }
    return NULL;
}

static uint32_t make_deco_flags(const struct bridge_surface *s) {
    if (!s) return 0u;
    if (s->is_xwayland && s->xw_surf) {
        bool csd = s->xw_surf->override_redirect ||
                   ((s->xw_surf->decorations & WLR_XWAYLAND_SURFACE_DECORATIONS_NO_TITLE) != 0);
        return 4u | (csd ? 2u : 0u);
    }
    if (s->deco_valid) {
        return 4u | (s->csd ? 2u : 0u);
    }
    /* Plain xdg-shell clients without xdg_decoration own their decorations (matches hal_xwayland.c). */
    return 4u | 2u;
}

/* Release only the memfd the surface's pixels are sent through. */
static void surface_free_shm_map(struct bridge_surface *s) {
    if (s->shm_map && s->shm_cap > 0) {
        munmap(s->shm_map, s->shm_cap);
        s->shm_map = NULL;
        s->shm_cap = 0;
    }
    if (s->shm_fd >= 0) {
        close(s->shm_fd);
        s->shm_fd = -1;
    }
}

/* Surface teardown: release the offscreen composite buffer and the memfd. */
static void surface_free_shm(struct bridge_surface *s) {
    if (s->comp_buf) {
        wlr_buffer_drop(s->comp_buf);
        s->comp_buf = NULL;
        s->comp_w = 0;
        s->comp_h = 0;
    }
    surface_free_shm_map(s);
}

static void push_surface_buffer(struct bridge_surface *s);
static void notify_surface_scale(struct bridge_state *st, struct wlr_surface *surf);

static void detach_subsurface(struct bridge_subsurface *bs) {
    if (!bs) return;
    wl_list_remove(&bs->commit.link);
    wl_list_remove(&bs->new_subsurface.link);
    wl_list_remove(&bs->destroy.link);
    wl_list_remove(&bs->link);
    free(bs);
}

static void detach_all_subsurfaces(struct bridge_surface *s) {
    if (!s) return;
    struct bridge_subsurface *bs, *tmp;
    wl_list_for_each_safe(bs, tmp, &s->subsurfaces, link) {
        detach_subsurface(bs);
    }
}

static void attach_subsurface(struct bridge_surface *root, struct wlr_subsurface *wsub);

static void on_sub_commit(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_subsurface *bs = wl_container_of(l, bs, commit);
    if (bs->root && bs->root->mapped) {
        push_surface_buffer(bs->root);
    }
}

static void on_sub_new_subsurface(struct wl_listener *l, void *data) {
    struct bridge_subsurface *bs = wl_container_of(l, bs, new_subsurface);
    struct wlr_subsurface *child = data;
    if (bs->root && child) {
        attach_subsurface(bs->root, child);
    }
}

static void on_sub_destroy(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_subsurface *bs = wl_container_of(l, bs, destroy);
    struct bridge_surface *root = bs->root;
    detach_subsurface(bs);
    if (root && root->mapped) {
        push_surface_buffer(root);
    }
}

static void attach_existing_subsurfaces(struct bridge_surface *root, struct wlr_surface *parent_surf) {
    if (!root || !parent_surf) return;
    struct wlr_subsurface *child;
    wl_list_for_each(child, &parent_surf->current.subsurfaces_below, current.link) {
        attach_subsurface(root, child);
    }
    wl_list_for_each(child, &parent_surf->current.subsurfaces_above, current.link) {
        attach_subsurface(root, child);
    }
}

static void attach_subsurface(struct bridge_surface *root, struct wlr_subsurface *wsub) {
    if (!root || !wsub || !wsub->surface) return;
    struct bridge_subsurface *existing;
    wl_list_for_each(existing, &root->subsurfaces, link) {
        if (existing->wlr_sub == wsub) return;
    }
    struct bridge_subsurface *bs = calloc(1, sizeof(*bs));
    if (!bs) return;
    bs->root = root;
    bs->wlr_sub = wsub;
    wl_list_insert(&root->subsurfaces, &bs->link);

    bs->commit.notify = on_sub_commit;
    wl_signal_add(&wsub->surface->events.commit, &bs->commit);
    bs->new_subsurface.notify = on_sub_new_subsurface;
    wl_signal_add(&wsub->surface->events.new_subsurface, &bs->new_subsurface);
    bs->destroy.notify = on_sub_destroy;
    wl_signal_add(&wsub->events.destroy, &bs->destroy);

    notify_surface_scale(root->st, wsub->surface);
    if (root->st && root->st->headless_out) {
        wlr_surface_send_enter(wsub->surface, root->st->headless_out);
    }
    attach_existing_subsurfaces(root, wsub->surface);
}

static void on_root_new_subsurface(struct wl_listener *l, void *data) {
    struct bridge_surface *s = wl_container_of(l, s, new_subsurface);
    struct wlr_subsurface *wsub = data;
    attach_subsurface(s, wsub);
}

static void get_surface_geometry(const struct bridge_surface *s,
                                 int *gx, int *gy, int *gw, int *gh) {
    int x = 0, y = 0;
    int w = (s && s->wlr_surf) ? s->wlr_surf->current.width : 0;
    int h = (s && s->wlr_surf) ? s->wlr_surf->current.height : 0;
    if (s && !s->is_xwayland) {
        struct wlr_xdg_surface *xs = NULL;
        if (!s->is_popup && s->xdg_tl && s->xdg_tl->base) xs = s->xdg_tl->base;
        else if (s->is_popup && s->xdg_popup && s->xdg_popup->base) xs = s->xdg_popup->base;
        if (xs && xs->geometry.width > 0 && xs->geometry.height > 0) {
            x = xs->geometry.x;
            y = xs->geometry.y;
            w = xs->geometry.width;
            h = xs->geometry.height;
        }
    }
    if (gx) *gx = x;
    if (gy) *gy = y;
    if (gw) *gw = w;
    if (gh) *gh = h;
}

static bool surface_ensure_shm(struct bridge_surface *s, size_t need, bool *created_new) {
    *created_new = false;
    if (s->shm_fd >= 0 && s->shm_map && s->shm_cap >= need) {
        return true;
    }
    /* Replace the memfd only. The composite buffer has its own lifetime
     * (surface_ensure_comp_buf), and send_wlr_buffer calls this while it holds that
     * buffer's data pointer: with a software renderer the composite is not a DMA-BUF,
     * so its pixels are copied through here. Dropping it at this point is a
     * use-after-free, and wlroots aborts on it. */
    surface_free_shm_map(s);
    size_t cap = (need + 4095u) & ~(size_t)4095u;
    int fd = memfd_create("gx-bridge-shm", MFD_CLOEXEC);
    if (fd < 0) return false;
    if (ftruncate(fd, (off_t)cap) != 0) {
        close(fd);
        return false;
    }
    void *m = mmap(NULL, cap, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (m == MAP_FAILED) {
        close(fd);
        return false;
    }
    s->shm_fd = fd;
    s->shm_map = (uint8_t *)m;
    s->shm_cap = cap;
    *created_new = true;
    return true;
}

static void send_wlr_buffer(struct bridge_surface *s, struct wlr_buffer *buf,
                            struct wlr_texture *opt_tex,
                            uint32_t logical_w, uint32_t logical_h) {
    if (!s || !buf || buf->width <= 0 || buf->height <= 0) return;
    if (logical_w == 0) logical_w = (uint32_t)buf->width;
    if (logical_h == 0) logical_h = (uint32_t)buf->height;

    /* 1. Zero-copy Linux DMA-BUF fast path (supports 1..4 planes for AMD DCC / Intel CCS) */
    struct wlr_dmabuf_attributes dmabuf;
    memset(&dmabuf, 0, sizeof(dmabuf));
    if (!s->st->shm_only &&
        wlr_buffer_get_dmabuf(buf, &dmabuf) &&
        dmabuf.n_planes >= 1 && dmabuf.n_planes <= KMS_BRIDGE_MAX_FDS &&
        dmabuf.fd[0] >= 0) {
        bool fds_ok = true;
        int fds[KMS_BRIDGE_MAX_FDS];
        for (int p = 0; p < dmabuf.n_planes; p++) {
            fds[p] = dmabuf.fd[p];
            if (fds[p] < 0) fds_ok = false;
        }
        if (fds_ok) {
            kms_b2k_commit_dmabuf_t c;
            memset(&c, 0, sizeof(c));
            c.width = (uint32_t)dmabuf.width;
            c.height = (uint32_t)dmabuf.height;
            c.drm_format = dmabuf.format;
            c.stride = dmabuf.stride[0];
            c.offset = dmabuf.offset[0];
            c.modifier = dmabuf.modifier;
            c.damage_w = c.width;
            c.damage_h = c.height;
            c.logical_w = logical_w;
            c.logical_h = logical_h;
            c.n_planes = (uint32_t)dmabuf.n_planes;
            for (int p = 0; p < dmabuf.n_planes; p++) {
                c.strides[p] = dmabuf.stride[p];
                c.offsets[p] = dmabuf.offset[p];
            }
            kms_bridge_send_msg_fds(s->st->sock_fd, KMS_B2K_SURFACE_COMMIT_DMABUF,
                                    s->bridge_id, &c, sizeof(c), fds, dmabuf.n_planes);
            return;
        }
    }

    /* 2. SHM fallback via persistent per-surface memfd (1 fd send per resize).
     * Prefer opt_tex / texture readback when available so partial-damage wl_shm
     * updates and GPU-only buffers always read the latest composited pixels. */
    uint32_t w = (uint32_t)buf->width;
    uint32_t h = (uint32_t)buf->height;
    uint32_t stride = w * 4u;
    size_t need = (size_t)stride * (size_t)h;
    bool new_fd = false;
    bool copied = false;
    uint32_t shm_fmt = KMS_BRIDGE_SHM_ARGB8888;

    if (opt_tex && surface_ensure_shm(s, need, &new_fd)) {
        struct wlr_texture_read_pixels_options opts = {
            .data = s->shm_map,
            .format = DRM_FORMAT_ARGB8888,
            .stride = stride,
            .dst_x = 0,
            .dst_y = 0,
            .src_box = { 0, 0, (int)w, (int)h },
        };
        if (wlr_texture_read_pixels(opt_tex, &opts)) {
            copied = true;
            shm_fmt = KMS_BRIDGE_SHM_ARGB8888;
        }
    }

    if (!copied) {
        void *data = NULL;
        uint32_t fmt = 0;
        size_t src_stride = 0;
        if (wlr_buffer_begin_data_ptr_access(buf, WLR_BUFFER_DATA_PTR_ACCESS_READ,
                                             &data, &fmt, &src_stride)) {
            if (data && src_stride >= (size_t)w * 4u) {
                size_t src_need = src_stride * (size_t)h;
                if (surface_ensure_shm(s, src_need, &new_fd)) {
                    memcpy(s->shm_map, data, src_need);
                    stride = (uint32_t)src_stride;
                    shm_fmt = (fmt == DRM_FORMAT_XRGB8888) ? KMS_BRIDGE_SHM_XRGB8888
                                                           : KMS_BRIDGE_SHM_ARGB8888;
                    copied = true;
                }
            }
            wlr_buffer_end_data_ptr_access(buf);
        }
    }

    if (!copied && !opt_tex && s->st->renderer) {
        struct wlr_texture *tmp_tex = wlr_texture_from_buffer(s->st->renderer, buf);
        if (tmp_tex) {
            if (surface_ensure_shm(s, need, &new_fd)) {
                struct wlr_texture_read_pixels_options opts = {
                    .data = s->shm_map,
                    .format = DRM_FORMAT_ARGB8888,
                    .stride = stride,
                    .dst_x = 0,
                    .dst_y = 0,
                    .src_box = { 0, 0, (int)w, (int)h },
                };
                if (wlr_texture_read_pixels(tmp_tex, &opts)) {
                    copied = true;
                    shm_fmt = KMS_BRIDGE_SHM_ARGB8888;
                }
            }
            wlr_texture_destroy(tmp_tex);
        }
    }

    if (copied) {
        kms_b2k_commit_shm_t c;
        memset(&c, 0, sizeof(c));
        c.width = w;
        c.height = h;
        c.stride = stride;
        c.format = shm_fmt;
        c.shm_size = (uint32_t)s->shm_cap;
        c.has_fd = new_fd ? 1u : 0u;
        c.damage_w = w;
        c.damage_h = h;
        c.logical_w = logical_w;
        c.logical_h = logical_h;
        kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_COMMIT_SHM,
                            s->bridge_id, &c, sizeof(c), new_fd ? s->shm_fd : -1);
    }
}

struct sub_render_ctx {
    struct wlr_render_pass *pass;
    int gx;
    int gy;
    double sc;
    struct timespec now;
};

static void render_subsurface_iter(struct wlr_surface *surf, int sx, int sy, void *data) {
    struct sub_render_ctx *rc = (struct sub_render_ctx *)data;
    if (!surf || !rc || !rc->pass) return;
    struct wlr_texture *tex = wlr_surface_get_texture(surf);
    if (tex && surf->current.width > 0 && surf->current.height > 0) {
        struct wlr_fbox src_box;
        wlr_surface_get_buffer_source_box(surf, &src_box);
        struct wlr_box dst_box = {
            .x = (int)lround((double)(sx - rc->gx) * rc->sc),
            .y = (int)lround((double)(sy - rc->gy) * rc->sc),
            .width = (int)lround((double)surf->current.width * rc->sc),
            .height = (int)lround((double)surf->current.height * rc->sc),
        };
        if (dst_box.width > 0 && dst_box.height > 0) {
            struct wlr_render_texture_options topt = {
                .texture = tex,
                .src_box = src_box,
                .dst_box = dst_box,
                .transform = surf->current.transform,
                .filter_mode = WLR_SCALE_FILTER_BILINEAR,
                .blend_mode = WLR_RENDER_BLEND_MODE_PREMULTIPLIED,
            };
            wlr_render_pass_add_texture(rc->pass, &topt);
        }
    }
    wlr_surface_send_frame_done(surf, &rc->now);
}

static bool surface_ensure_comp_buf(struct bridge_surface *s, uint32_t tw, uint32_t th) {
    if (s->comp_buf && s->comp_w == tw && s->comp_h == th) return true;
    if (s->comp_buf) {
        wlr_buffer_drop(s->comp_buf);
        s->comp_buf = NULL;
        s->comp_w = 0;
        s->comp_h = 0;
    }
    struct bridge_state *st = s->st;
    if (!st || !st->allocator) return false;

    const struct wlr_drm_format *fmt = NULL;
    if (st->headless_out) {
        const struct wlr_drm_format_set *set =
            wlr_output_get_primary_formats(st->headless_out, st->allocator->buffer_caps);
        if (set) {
            fmt = wlr_drm_format_set_get(set, DRM_FORMAT_ARGB8888);
            if (!fmt) fmt = wlr_drm_format_set_get(set, DRM_FORMAT_XRGB8888);
        }
    }
    uint64_t fallback_mods[2] = { DRM_FORMAT_MOD_INVALID, DRM_FORMAT_MOD_LINEAR };
    struct wlr_drm_format fallback_fmt = {
        .format = DRM_FORMAT_ARGB8888,
        .len = 2,
        .capacity = 2,
        .modifiers = fallback_mods,
    };
    if (!fmt) fmt = &fallback_fmt;

    s->comp_buf = wlr_allocator_create_buffer(st->allocator, (int)tw, (int)th, fmt);
    if (!s->comp_buf && fmt != &fallback_fmt) {
        s->comp_buf = wlr_allocator_create_buffer(st->allocator, (int)tw, (int)th, &fallback_fmt);
    }
    if (!s->comp_buf) return false;
    s->comp_w = tw;
    s->comp_h = th;
    return true;
}

/* Push the latest client surface (compositing child wl_subsurfaces and cropping
 * xdg_surface.geometry CSD shadow margins when needed, or taking the direct
 * zero-copy DMA-BUF fast path for simple single-buffer surfaces). */
static void push_surface_buffer(struct bridge_surface *s) {
    if (!s || !s->mapped || !s->wlr_surf) return;

    bool has_subs = !wl_list_empty(&s->wlr_surf->current.subsurfaces_below) ||
                    !wl_list_empty(&s->wlr_surf->current.subsurfaces_above);
    if (!has_subs && !s->wlr_surf->buffer) return;

    int gx = 0, gy = 0, gw = 0, gh = 0;
    get_surface_geometry(s, &gx, &gy, &gw, &gh);
    bool needs_crop = (gx != 0 || gy != 0 ||
                       (gw > 0 && gw != s->wlr_surf->current.width) ||
                       (gh > 0 && gh != s->wlr_surf->current.height));

    /* Direct zero-copy fast path when there are no subsurfaces and no CSD shadow crop */
    if (!has_subs && !needs_crop) {
        struct wlr_client_buffer *cb = s->wlr_surf->buffer;
        if (!cb) return;
        uint32_t lw = gw > 0 ? (uint32_t)gw : (uint32_t)s->wlr_surf->current.width;
        uint32_t lh = gh > 0 ? (uint32_t)gh : (uint32_t)s->wlr_surf->current.height;
        if (s->is_xwayland) {
            float xws = bridge_xw_scale(s->st);
            if (xws > 1.001f) {
                lw = (uint32_t)bridge_scale_dim_from_xw((int)lw, xws);
                lh = (uint32_t)bridge_scale_dim_from_xw((int)lh, xws);
            }
        }
        send_wlr_buffer(s, &cb->base, cb->texture, lw, lh);
        struct timespec now;
        clock_gettime(CLOCK_MONOTONIC, &now);
        wlr_surface_send_frame_done(s->wlr_surf, &now);
        return;
    }

    if (gw <= 0 || gh <= 0) return;
    double out_sc = (s->st->output_scale > 0.25f) ? (double)s->st->output_scale : 1.0;
    double surf_sc = (s->wlr_surf->current.scale > 0) ? (double)s->wlr_surf->current.scale : 1.0;
    double sc = (surf_sc > out_sc) ? surf_sc : out_sc;
    long tw_l = lround((double)gw * sc);
    long th_l = lround((double)gh * sc);
    if (tw_l < 1) tw_l = 1;
    if (th_l < 1) th_l = 1;
    if (tw_l > 8192) tw_l = 8192;
    if (th_l > 8192) th_l = 8192;

    if (!surface_ensure_comp_buf(s, (uint32_t)tw_l, (uint32_t)th_l)) {
        /* Fallback to direct root buffer if offscreen allocation fails */
        if (s->wlr_surf->buffer) {
            send_wlr_buffer(s, &s->wlr_surf->buffer->base, s->wlr_surf->buffer->texture,
                            (uint32_t)gw, (uint32_t)gh);
        }
        struct timespec now;
        clock_gettime(CLOCK_MONOTONIC, &now);
        wlr_surface_send_frame_done(s->wlr_surf, &now);
        return;
    }

    struct wlr_render_pass *pass =
        wlr_renderer_begin_buffer_pass(s->st->renderer, s->comp_buf, NULL);
    if (!pass) return;

    struct wlr_render_rect_options clear_opt = {
        .box = { 0, 0, (int)tw_l, (int)th_l },
        .color = { 0.0f, 0.0f, 0.0f, 0.0f },
        .blend_mode = WLR_RENDER_BLEND_MODE_NONE,
    };
    wlr_render_pass_add_rect(pass, &clear_opt);

    struct sub_render_ctx rc;
    rc.pass = pass;
    rc.gx = gx;
    rc.gy = gy;
    rc.sc = sc;
    clock_gettime(CLOCK_MONOTONIC, &rc.now);
    wlr_surface_for_each_surface(s->wlr_surf, render_subsurface_iter, &rc);

    if (wlr_render_pass_submit(pass)) {
        send_wlr_buffer(s, s->comp_buf, NULL, (uint32_t)gw, (uint32_t)gh);
    }
}

static void send_surface_meta(struct bridge_surface *s) {
    if (!s || !s->mapped) return;
    kms_b2k_surface_meta_t m;
    memset(&m, 0, sizeof(m));
    m.flags = make_deco_flags(s);
    const char *app = NULL, *title = NULL;
    if (s->is_xwayland && s->xw_surf) {
        app = s->xw_surf->class;
        title = s->xw_surf->title;
    } else if (s->xdg_tl) {
        app = s->xdg_tl->app_id;
        title = s->xdg_tl->title;
    }
    snprintf(m.app_id, sizeof(m.app_id), "%s", app ? app : "");
    snprintf(m.title, sizeof(m.title), "%s", title ? title : "");
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_META, s->bridge_id, &m, sizeof(m), -1);
}

static void notify_surface_scale(struct bridge_state *st, struct wlr_surface *surf) {
    if (!st || !surf) return;
    double sc = (st->output_scale > 0.25f) ? (double)st->output_scale : 1.0;
    wlr_fractional_scale_v1_notify_scale(surf, sc);
    int32_t isc = (int32_t)ceil(sc);
    if (isc < 1) isc = 1;
    wlr_surface_set_preferred_buffer_scale(surf, isc);
}

static uint32_t find_popup_root_bridge_id(struct bridge_state *st, struct wlr_xdg_popup *popup) {
    if (!st || !popup) return 0u;
    struct wlr_surface *p = popup->parent;
    int depth = 0;
    while (p && depth < 16) {
        struct wlr_xdg_surface *xs = wlr_xdg_surface_try_from_wlr_surface(p);
        if (!xs) break;
        if (xs->role == WLR_XDG_SURFACE_ROLE_TOPLEVEL && xs->toplevel) {
            struct bridge_surface *s;
            wl_list_for_each(s, &st->surfaces, link) {
                if (!s->is_xwayland && !s->is_popup && s->xdg_tl == xs->toplevel) {
                    return s->bridge_id;
                }
            }
            return 0u;
        }
        if (xs->role == WLR_XDG_SURFACE_ROLE_POPUP && xs->popup) {
            p = xs->popup->parent;
            depth++;
            continue;
        }
        break;
    }
    return 0u;
}

/* --------------------------------------------------------------------------
 * Wayland xdg_toplevel listeners
 * -------------------------------------------------------------------------- */
static void on_xdg_map(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, map);
    s->mapped = true;
    s->wlr_surf = s->xdg_tl->base->surface;
    notify_surface_scale(s->st, s->wlr_surf);
    if (s->st->headless_out) {
        wlr_surface_send_enter(s->wlr_surf, s->st->headless_out);
    }
    attach_existing_subsurfaces(s, s->wlr_surf);

    struct wlr_box geo = s->xdg_tl->base->geometry;
    uint32_t iw = geo.width > 0 ? (uint32_t)geo.width
                                : (uint32_t)(s->wlr_surf ? s->wlr_surf->current.width : 640);
    uint32_t ih = geo.height > 0 ? (uint32_t)geo.height
                                 : (uint32_t)(s->wlr_surf ? s->wlr_surf->current.height : 480);

    kms_b2k_surface_map_t m;
    memset(&m, 0, sizeof(m));
    m.kind = HAL_SURFACE_TOPLEVEL;
    m.init_w = iw ? iw : 640u;
    m.init_h = ih ? ih : 480u;
    m.flags = (s->xdg_tl->parent ? 1u : 0u) | make_deco_flags(s);
    snprintf(m.app_id, sizeof(m.app_id), "%s", s->xdg_tl->app_id ? s->xdg_tl->app_id : "");
    snprintf(m.title,  sizeof(m.title),  "%s", s->xdg_tl->title  ? s->xdg_tl->title  : "");
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_MAP, s->bridge_id, &m, sizeof(m), -1);
    push_surface_buffer(s);
}

static void on_xdg_unmap(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, unmap);
    if (!s->mapped) return;
    if (s->st->last_ptr_bid == s->bridge_id) s->st->last_ptr_bid = 0u;
    s->mapped = false;
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_UNMAP, s->bridge_id, NULL, 0, -1);
}

static void on_xdg_commit(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, commit);
    if (s->xdg_tl && s->xdg_tl->base->initial_commit) {
        wlr_xdg_surface_schedule_configure(s->xdg_tl->base);
        return;
    }
    if (s->mapped) {
        push_surface_buffer(s);
    } else if (s->wlr_surf) {
        struct timespec now;
        clock_gettime(CLOCK_MONOTONIC, &now);
        wlr_surface_send_frame_done(s->wlr_surf, &now);
    }
}

static void on_xdg_title(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, set_title);
    send_surface_meta(s);
}

static void on_xdg_app_id(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, set_app_id);
    send_surface_meta(s);
}

static void on_xdg_req_move(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, req_move);
    kms_b2k_surface_request_t r = { HAL_REQ_MOVE, 0 };
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
}

static void on_xdg_req_resize(struct wl_listener *l, void *data) {
    struct bridge_surface *s = wl_container_of(l, s, req_resize);
    struct wlr_xdg_toplevel_resize_event *ev = data;
    kms_b2k_surface_request_t r = { HAL_REQ_RESIZE, ev ? ev->edges : 0u };
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
}

static void on_xdg_req_maximize(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, req_maximize);
    if (!s->xdg_tl || !s->xdg_tl->base) return;
    if (s->mapped) {
        kms_b2k_surface_request_t r = { HAL_REQ_MAXIMIZE, 0 };
        kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
    } else if (s->xdg_tl->base->initialized) {
        wlr_xdg_surface_schedule_configure(s->xdg_tl->base);
    }
}

static void on_xdg_req_fullscreen(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, req_fullscreen);
    if (!s->xdg_tl || !s->xdg_tl->base) return;
    if (s->xdg_tl->base->initialized) {
        wlr_xdg_toplevel_set_fullscreen(s->xdg_tl, s->xdg_tl->requested.fullscreen);
        wlr_xdg_surface_schedule_configure(s->xdg_tl->base);
    }
    kms_b2k_surface_request_t r = { HAL_REQ_FULLSCREEN, 0 };
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
}

static void on_xdg_req_minimize(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, req_minimize);
    if (s->xdg_tl && s->xdg_tl->base && s->xdg_tl->base->initialized) {
        wlr_xdg_surface_schedule_configure(s->xdg_tl->base);
    }
}

static void on_xdg_destroy(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, destroy);
    if (s->mapped) {
        s->mapped = false;
        kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_UNMAP, s->bridge_id, NULL, 0, -1);
    }
    detach_all_subsurfaces(s);
    wl_list_remove(&s->new_subsurface.link);
    wl_list_remove(&s->map.link);
    wl_list_remove(&s->unmap.link);
    wl_list_remove(&s->commit.link);
    wl_list_remove(&s->destroy.link);
    wl_list_remove(&s->set_title.link);
    wl_list_remove(&s->set_app_id.link);
    wl_list_remove(&s->req_move.link);
    wl_list_remove(&s->req_resize.link);
    wl_list_remove(&s->req_maximize.link);
    wl_list_remove(&s->req_minimize.link);
    wl_list_remove(&s->req_fullscreen.link);
    wl_list_remove(&s->link);
    surface_free_shm(s);
    free(s);
}

static void on_new_xdg_toplevel(struct wl_listener *l, void *data) {
    struct bridge_state *st = wl_container_of(l, st, new_xdg_toplevel);
    struct wlr_xdg_toplevel *tl = data;
    struct bridge_surface *s = calloc(1, sizeof(*s));
    if (!s) return;
    s->st = st;
    s->bridge_id = ++st->next_bridge_id;
    s->xdg_tl = tl;
    s->wlr_surf = tl->base->surface;
    s->shm_fd = -1;
    wl_list_init(&s->subsurfaces);
    wl_list_insert(&st->surfaces, &s->link);

    s->new_subsurface.notify = on_root_new_subsurface;
    wl_signal_add(&tl->base->surface->events.new_subsurface, &s->new_subsurface);
    attach_existing_subsurfaces(s, tl->base->surface);

    s->map.notify = on_xdg_map;
    wl_signal_add(&tl->base->surface->events.map, &s->map);
    s->unmap.notify = on_xdg_unmap;
    wl_signal_add(&tl->base->surface->events.unmap, &s->unmap);
    s->commit.notify = on_xdg_commit;
    wl_signal_add(&tl->base->surface->events.commit, &s->commit);
    s->destroy.notify = on_xdg_destroy;
    wl_signal_add(&tl->events.destroy, &s->destroy);
    s->set_title.notify = on_xdg_title;
    wl_signal_add(&tl->events.set_title, &s->set_title);
    s->set_app_id.notify = on_xdg_app_id;
    wl_signal_add(&tl->events.set_app_id, &s->set_app_id);
    s->req_move.notify = on_xdg_req_move;
    wl_signal_add(&tl->events.request_move, &s->req_move);
    s->req_resize.notify = on_xdg_req_resize;
    wl_signal_add(&tl->events.request_resize, &s->req_resize);
    s->req_maximize.notify = on_xdg_req_maximize;
    wl_signal_add(&tl->events.request_maximize, &s->req_maximize);
    s->req_minimize.notify = on_xdg_req_minimize;
    wl_signal_add(&tl->events.request_minimize, &s->req_minimize);
    s->req_fullscreen.notify = on_xdg_req_fullscreen;
    wl_signal_add(&tl->events.request_fullscreen, &s->req_fullscreen);
}

static void on_xdg_activation_req(struct wl_listener *l, void *data) {
    struct bridge_state *st = wl_container_of(l, st, xdg_activation_req);
    struct wlr_xdg_activation_v1_request_activate_event *ev = data;
    if (!ev || !ev->surface) return;
    struct bridge_surface *s;
    wl_list_for_each(s, &st->surfaces, link) {
        if (s->mapped && !s->is_popup && s->wlr_surf == ev->surface) {
            kms_b2k_surface_request_t r = { HAL_REQ_ACTIVATE, 0 };
            kms_bridge_send_msg(st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
            break;
        }
    }
}

struct bridge_xdg_decor {
    struct bridge_state *st;
    struct wlr_xdg_toplevel_decoration_v1 *decor;
    struct wl_listener request_mode;
    struct wl_listener commit;
    struct wl_listener destroy;
};

static void negotiate_bridge_decor(struct bridge_xdg_decor *d) {
    if (!d || !d->decor || !d->decor->toplevel || !d->decor->toplevel->base) return;
    if (!d->decor->toplevel->base->initialized) return;
    enum wlr_xdg_toplevel_decoration_v1_mode mode =
        d->decor->requested_mode == WLR_XDG_TOPLEVEL_DECORATION_V1_MODE_CLIENT_SIDE
            ? WLR_XDG_TOPLEVEL_DECORATION_V1_MODE_CLIENT_SIDE
            : WLR_XDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE;
    wlr_xdg_toplevel_decoration_v1_set_mode(d->decor, mode);

    struct bridge_surface *s;
    wl_list_for_each(s, &d->st->surfaces, link) {
        if (!s->is_xwayland && !s->is_popup && s->xdg_tl == d->decor->toplevel) {
            s->deco_valid = true;
            s->csd = (mode == WLR_XDG_TOPLEVEL_DECORATION_V1_MODE_CLIENT_SIDE);
            if (s->mapped) send_surface_meta(s);
            break;
        }
    }
}

static void on_decor_request_mode(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_xdg_decor *d = wl_container_of(l, d, request_mode);
    negotiate_bridge_decor(d);
}

static void on_decor_commit(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_xdg_decor *d = wl_container_of(l, d, commit);
    if (d->decor && d->decor->toplevel && d->decor->toplevel->base &&
        d->decor->toplevel->base->initial_commit) {
        negotiate_bridge_decor(d);
    }
}

static void on_decor_destroy(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_xdg_decor *d = wl_container_of(l, d, destroy);
    wl_list_remove(&d->request_mode.link);
    wl_list_remove(&d->commit.link);
    wl_list_remove(&d->destroy.link);
    free(d);
}

static void on_new_xdg_deco(struct wl_listener *l, void *data) {
    struct bridge_state *st = wl_container_of(l, st, new_xdg_deco);
    struct wlr_xdg_toplevel_decoration_v1 *deco = data;
    struct bridge_xdg_decor *d = calloc(1, sizeof(*d));
    if (!d) return;
    d->st = st;
    d->decor = deco;
    d->request_mode.notify = on_decor_request_mode;
    wl_signal_add(&deco->events.request_mode, &d->request_mode);
    d->commit.notify = on_decor_commit;
    wl_signal_add(&deco->toplevel->base->surface->events.commit, &d->commit);
    d->destroy.notify = on_decor_destroy;
    wl_signal_add(&deco->events.destroy, &d->destroy);
    negotiate_bridge_decor(d);
}

/* --------------------------------------------------------------------------
 * Wayland xdg_popup listeners (context menus, dropdowns, tooltips)
 * -------------------------------------------------------------------------- */
static void on_xdg_popup_map(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, map);
    if (!s->xdg_popup || !s->xdg_popup->base) return;
    s->mapped = true;
    s->wlr_surf = s->xdg_popup->base->surface;
    notify_surface_scale(s->st, s->wlr_surf);
    if (s->st->headless_out) {
        wlr_surface_send_enter(s->wlr_surf, s->st->headless_out);
    }
    attach_existing_subsurfaces(s, s->wlr_surf);

    int rx = 0, ry = 0;
    wlr_xdg_popup_get_toplevel_coords(s->xdg_popup,
                                      s->xdg_popup->current.geometry.x,
                                      s->xdg_popup->current.geometry.y,
                                      &rx, &ry);
    uint32_t parent_bid = find_popup_root_bridge_id(s->st, s->xdg_popup);

    struct wlr_box geo = s->xdg_popup->base->geometry;
    uint32_t pw = geo.width > 0 ? (uint32_t)geo.width
                                : (uint32_t)(s->wlr_surf ? s->wlr_surf->current.width : 120);
    uint32_t ph = geo.height > 0 ? (uint32_t)geo.height
                                 : (uint32_t)(s->wlr_surf ? s->wlr_surf->current.height : 80);

    kms_b2k_popup_map_t pm;
    memset(&pm, 0, sizeof(pm));
    pm.parent_bridge_id = parent_bid;
    pm.rel_x = rx;
    pm.rel_y = ry;
    pm.width = pw;
    pm.height = ph;
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_POPUP_MAP, s->bridge_id, &pm, sizeof(pm), -1);
    push_surface_buffer(s);
}

static void on_xdg_popup_unmap(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, unmap);
    if (!s->mapped) return;
    if (s->st->last_ptr_bid == s->bridge_id) s->st->last_ptr_bid = 0u;
    s->mapped = false;
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_POPUP_UNMAP, s->bridge_id, NULL, 0, -1);
}

static void on_xdg_popup_commit(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, commit);
    if (s->xdg_popup && s->xdg_popup->base->initial_commit) {
        struct wlr_box box = {
            .x = -200,
            .y = -200,
            .width = (int)(s->st->output_w ? s->st->output_w : 1280u),
            .height = (int)(s->st->output_h ? s->st->output_h : 720u),
        };
        wlr_xdg_popup_unconstrain_from_box(s->xdg_popup, &box);
        return;
    }
    if (s->mapped) {
        push_surface_buffer(s);
    }
}

static void on_xdg_popup_destroy(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, destroy);
    if (s->mapped) {
        s->mapped = false;
        kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_POPUP_UNMAP, s->bridge_id, NULL, 0, -1);
    }
    detach_all_subsurfaces(s);
    wl_list_remove(&s->new_subsurface.link);
    wl_list_remove(&s->map.link);
    wl_list_remove(&s->unmap.link);
    wl_list_remove(&s->commit.link);
    wl_list_remove(&s->destroy.link);
    wl_list_remove(&s->link);
    surface_free_shm(s);
    free(s);
}

static void on_new_xdg_popup(struct wl_listener *l, void *data) {
    struct bridge_state *st = wl_container_of(l, st, new_xdg_popup);
    struct wlr_xdg_popup *popup = data;
    struct bridge_surface *s = calloc(1, sizeof(*s));
    if (!s) return;
    s->st = st;
    s->bridge_id = ++st->next_bridge_id;
    s->is_popup = true;
    s->xdg_popup = popup;
    s->wlr_surf = popup->base->surface;
    s->shm_fd = -1;
    wl_list_init(&s->subsurfaces);
    wl_list_insert(&st->surfaces, &s->link);

    s->new_subsurface.notify = on_root_new_subsurface;
    wl_signal_add(&popup->base->surface->events.new_subsurface, &s->new_subsurface);
    attach_existing_subsurfaces(s, popup->base->surface);

    s->map.notify = on_xdg_popup_map;
    wl_signal_add(&popup->base->surface->events.map, &s->map);
    s->unmap.notify = on_xdg_popup_unmap;
    wl_signal_add(&popup->base->surface->events.unmap, &s->unmap);
    s->commit.notify = on_xdg_popup_commit;
    wl_signal_add(&popup->base->surface->events.commit, &s->commit);
    s->destroy.notify = on_xdg_popup_destroy;
    wl_signal_add(&popup->events.destroy, &s->destroy);
}

/* --------------------------------------------------------------------------
 * Optional XWayland rootless listeners
 * -------------------------------------------------------------------------- */
static bool xw_surface_is_popup(const struct wlr_xwayland_surface *xs) {
    if (!xs) return false;
    if (xs->override_redirect) return true;
    static const enum wlr_xwayland_net_wm_window_type passive_types[] = {
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_TOOLTIP,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_POPUP_MENU,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_DROPDOWN_MENU,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_COMBO,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_NOTIFICATION,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_DND,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_SPLASH,
    };
    for (size_t i = 0; i < sizeof(passive_types) / sizeof(passive_types[0]); i++) {
        if (wlr_xwayland_surface_has_window_type(xs, passive_types[i])) return true;
    }
    return false;
}

static void bridge_enter_keyboard(struct bridge_state *st, struct wlr_surface *surf) {
    if (!st || !st->seat || !surf) return;
    wlr_seat_set_keyboard(st->seat, &st->vkb);
    /* A held compositor shortcut must never seed repeat in the new client. */
    wlr_seat_keyboard_notify_enter(st->seat, surf, NULL, 0, &st->vkb.modifiers);
}

static void send_xw_popup_geometry(struct bridge_surface *s) {
    if (!s || !s->is_xwayland || !s->is_popup || !s->xw_surf) return;
    float xws = bridge_xw_scale(s->st);
    kms_b2k_popup_map_t pm;
    memset(&pm, 0, sizeof(pm));
    /* X11 popups always report absolute root-window coordinates (matching
     * hal_wlroots's layer_xw_popups); using parent_bridge_id = 0 avoids
     * hiding popups whose WM_TRANSIENT_FOR points to an unmapped leader. */
    pm.parent_bridge_id = 0u;
    pm.rel_x = bridge_scale_from_xw(s->xw_surf->x, xws);
    pm.rel_y = bridge_scale_from_xw(s->xw_surf->y, xws);
    pm.width = s->xw_surf->width ? (uint32_t)bridge_scale_dim_from_xw(s->xw_surf->width, xws) : 120u;
    pm.height = s->xw_surf->height ? (uint32_t)bridge_scale_dim_from_xw(s->xw_surf->height, xws) : 80u;
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_POPUP_MAP, s->bridge_id, &pm, sizeof(pm), -1);
}

static void xw_configure_managed(struct bridge_surface *s) {
    if (!s || !s->is_xwayland || !s->xw_surf || s->is_popup || s->xw_surf->override_redirect) return;
    float xws = bridge_xw_scale(s->st);
    int16_t cx = (int16_t)bridge_scale_to_xw(s->xw_has_pos ? s->xw_x : 0, xws);
    int16_t cy = (int16_t)bridge_scale_to_xw(s->xw_has_pos ? s->xw_y : 0, xws);
    uint16_t cw = s->xw_has_size
        ? (uint16_t)bridge_scale_dim_to_xw(s->xw_conf_w, xws)
        : s->xw_surf->width;
    uint16_t ch = s->xw_has_size
        ? (uint16_t)bridge_scale_dim_to_xw(s->xw_conf_h, xws)
        : s->xw_surf->height;
    if (cw == 0 || ch == 0) return;
    if (s->xw_surf->x != cx || s->xw_surf->y != cy ||
        s->xw_surf->width != cw || s->xw_surf->height != ch) {
        wlr_xwayland_surface_configure(s->xw_surf, cx, cy, cw, ch);
    }
}

static void bridge_update_xw_scale(struct bridge_state *st) {
    if (!st) return;
    float new_scale = bridge_xw_scale(st);
    bool changed = (fabsf(new_scale - st->xw_scale) > 0.001f);
    st->xw_scale = new_scale;
    bridge_send_xdg_outputs(st);
    if (!changed) return;

    struct bridge_surface *s;
    wl_list_for_each(s, &st->surfaces, link) {
        if (!s->is_xwayland || !s->mapped || !s->xw_surf) continue;
        if (s->is_popup) {
            send_xw_popup_geometry(s);
        } else {
            xw_configure_managed(s);
        }
        push_surface_buffer(s);
    }
}

static void on_xw_map(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, map);
    if (!s->xw_surf || s->mapped) return;
    s->mapped = true;
    s->wlr_surf = s->xw_surf->surface;
    notify_surface_scale(s->st, s->wlr_surf);
    if (s->st->headless_out && s->wlr_surf) {
        wlr_surface_send_enter(s->wlr_surf, s->st->headless_out);
    }

    if (xw_surface_is_popup(s->xw_surf)) {
        s->is_popup = true;
        send_xw_popup_geometry(s);
        push_surface_buffer(s);
        return;
    }

    s->is_popup = false;
    float xws = bridge_xw_scale(s->st);
    kms_b2k_surface_map_t m;
    memset(&m, 0, sizeof(m));
    m.kind = HAL_SURFACE_TOPLEVEL;
    m.init_w = s->xw_surf->width ? (uint32_t)bridge_scale_dim_from_xw(s->xw_surf->width, xws) : 640u;
    m.init_h = s->xw_surf->height ? (uint32_t)bridge_scale_dim_from_xw(s->xw_surf->height, xws) : 480u;
    m.flags = ((s->xw_surf->parent || s->xw_surf->modal) ? 1u : 0u) | make_deco_flags(s);
    snprintf(m.app_id, sizeof(m.app_id), "%s", s->xw_surf->class ? s->xw_surf->class : "x11");
    snprintf(m.title,  sizeof(m.title),  "%s", s->xw_surf->title ? s->xw_surf->title : "");
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_MAP, s->bridge_id, &m, sizeof(m), -1);
    push_surface_buffer(s);
    if (s->xw_surf->maximized_horz && s->xw_surf->maximized_vert) {
        kms_b2k_surface_request_t r = { HAL_REQ_MAXIMIZE, 0 };
        kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
    }
}

static void on_xw_unmap(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, unmap);
    if (!s->mapped) return;
    if (s->st->offered_xw_focus_bid == s->bridge_id) {
        s->st->offered_xw_focus_bid = 0u;
    }
    if (s->st->last_ptr_bid == s->bridge_id) {
        s->st->last_ptr_bid = 0u;
    }
    s->mapped = false;
    s->xw_has_pos = false;
    s->xw_has_size = false;
    kms_bridge_send_msg(s->st->sock_fd,
                        s->is_popup ? KMS_B2K_POPUP_UNMAP : KMS_B2K_SURFACE_UNMAP,
                        s->bridge_id, NULL, 0, -1);
}

static void on_xw_geometry(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, set_geometry);
    if (s->mapped && s->is_popup && s->xw_surf) {
        send_xw_popup_geometry(s);
    }
}

static void update_xw_role(struct bridge_surface *s, void *data) {
    if (!s || !s->mapped || !s->xw_surf) return;
    bool want_popup = xw_surface_is_popup(s->xw_surf);
    if (s->is_popup == want_popup) return;

    if (s->st->seat && s->wlr_surf &&
        s->st->seat->keyboard_state.focused_surface == s->wlr_surf) {
        wlr_seat_keyboard_notify_clear_focus(s->st->seat);
        wlr_xwayland_surface_activate(s->xw_surf, false);
    }
    on_xw_unmap(&s->unmap, data);
    /* Retire the previous bridge_id so queued configure/focus ops target only the old role. */
    s->bridge_id = ++s->st->next_bridge_id;
    on_xw_map(&s->map, data);
}

static void on_xw_override(struct wl_listener *l, void *data) {
    struct bridge_surface *s = wl_container_of(l, s, set_override_redirect);
    update_xw_role(s, data);
}

static void on_xw_type(struct wl_listener *l, void *data) {
    struct bridge_surface *s = wl_container_of(l, s, set_window_type);
    update_xw_role(s, data);
}

static void on_xw_set_decorations(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, set_decorations);
    send_surface_meta(s);
}

static void on_xw_focus_in(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, focus_in);
    if (!s->mapped || s->is_popup || !s->xw_surf || !s->xw_surf->surface) return;
    if (s->st->offered_xw_focus_bid != s->bridge_id) return;
    s->st->offered_xw_focus_bid = 0u;
    wlr_xwayland_surface_activate(s->xw_surf, true);
    bridge_enter_keyboard(s->st, s->xw_surf->surface);
}

static void on_xw_req_configure(struct wl_listener *l, void *data) {
    struct bridge_surface *s = wl_container_of(l, s, req_configure);
    struct wlr_xwayland_surface_configure_event *ev = data;
    if (!s->xw_surf || !ev || !ev->width || !ev->height) return;
    if (s->is_popup || !s->mapped) {
        wlr_xwayland_surface_configure(s->xw_surf, ev->x, ev->y, ev->width, ev->height);
        return;
    }
    /* Keep managed XWayland windows at Generix's authoritative desktop position
     * and configured size so client ConfigureRequests cannot move the X11 window
     * offscreen or back to (0,0) and desynchronize pointer coordinates. */
    float xws = bridge_xw_scale(s->st);
    int16_t cx = s->xw_has_pos ? (int16_t)bridge_scale_to_xw(s->xw_x, xws) : 0;
    int16_t cy = s->xw_has_pos ? (int16_t)bridge_scale_to_xw(s->xw_y, xws) : 0;
    uint16_t cw = s->xw_has_size ? (uint16_t)bridge_scale_dim_to_xw(s->xw_conf_w, xws) : ev->width;
    uint16_t ch = s->xw_has_size ? (uint16_t)bridge_scale_dim_to_xw(s->xw_conf_h, xws) : ev->height;
    if (cw > 0 && ch > 0) {
        wlr_xwayland_surface_configure(s->xw_surf, cx, cy, cw, ch);
    }
}

static void on_xw_req_activate(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, req_activate);
    if (!s->mapped || s->is_popup) return;
    kms_b2k_surface_request_t r = { HAL_REQ_ACTIVATE, 0 };
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
}

static void on_xw_req_maximize(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, req_maximize);
    if (!s->mapped || s->is_popup) return;
    kms_b2k_surface_request_t r = { HAL_REQ_MAXIMIZE, 0 };
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
}

static void on_xw_req_minimize(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, req_minimize);
    if (s->xw_surf) wlr_xwayland_surface_set_minimized(s->xw_surf, false);
}

static void on_xw_req_fullscreen(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, req_fullscreen);
    if (!s->mapped || s->is_popup || !s->xw_surf) return;
    wlr_xwayland_surface_set_fullscreen(s->xw_surf, s->xw_surf->fullscreen);
    kms_b2k_surface_request_t r = { HAL_REQ_FULLSCREEN, 0 };
    kms_bridge_send_msg(s->st->sock_fd, KMS_B2K_SURFACE_REQUEST, s->bridge_id, &r, sizeof(r), -1);
}

static void on_xw_commit(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, commit);
    if (s->mapped) {
        push_surface_buffer(s);
    } else if (s->wlr_surf) {
        /* Always release pending wl_surface.frame callbacks even before map so
         * Xwayland never stalls waiting for frame_done before attaching pixels. */
        struct timespec now;
        clock_gettime(CLOCK_MONOTONIC, &now);
        wlr_surface_send_frame_done(s->wlr_surf, &now);
    }
}

static void on_xw_associate(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, associate);
    if (!s->xw_surf || !s->xw_surf->surface || s->xw_associated) return;
    s->xw_associated = true;
    s->wlr_surf = s->xw_surf->surface;
    s->new_subsurface.notify = on_root_new_subsurface;
    wl_signal_add(&s->wlr_surf->events.new_subsurface, &s->new_subsurface);
    attach_existing_subsurfaces(s, s->wlr_surf);
    s->map.notify = on_xw_map;
    wl_signal_add(&s->wlr_surf->events.map, &s->map);
    s->unmap.notify = on_xw_unmap;
    wl_signal_add(&s->wlr_surf->events.unmap, &s->unmap);
    s->commit.notify = on_xw_commit;
    wl_signal_add(&s->wlr_surf->events.commit, &s->commit);
    /* Release any wl_surface.frame callback Xwayland committed before associate
     * paired WL_SURFACE_ID; headless_out has no periodic frame loop, so an
     * unreleased pre-associate frame callback stalls Xwayland's first buffer! */
    struct timespec now;
    clock_gettime(CLOCK_MONOTONIC, &now);
    wlr_surface_send_frame_done(s->wlr_surf, &now);
    /* In wlroots 0.20, Xwayland can also commit a buffer before associate pairs
     * WL_SURFACE_ID, so surface->mapped (or has_buffer) may already be true. */
    if ((s->wlr_surf->mapped || wlr_surface_has_buffer(s->wlr_surf)) && !s->mapped) {
        on_xw_map(&s->map, NULL);
    }
}

static void on_xw_dissociate(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, dissociate);
    if (s->mapped) {
        on_xw_unmap(&s->unmap, data);
    }
    detach_all_subsurfaces(s);
    if (s->xw_associated) {
        wl_list_remove(&s->new_subsurface.link);
        wl_list_remove(&s->map.link);
        wl_list_remove(&s->unmap.link);
        wl_list_remove(&s->commit.link);
        s->xw_associated = false;
        s->wlr_surf = NULL;
    }
}

static void on_xw_destroy(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_surface *s = wl_container_of(l, s, destroy);
    if (s->mapped) {
        on_xw_unmap(&s->unmap, data);
    }
    detach_all_subsurfaces(s);
    if (s->xw_associated) {
        wl_list_remove(&s->new_subsurface.link);
        wl_list_remove(&s->map.link);
        wl_list_remove(&s->unmap.link);
        wl_list_remove(&s->commit.link);
        s->xw_associated = false;
    }
    wl_list_remove(&s->associate.link);
    wl_list_remove(&s->dissociate.link);
    wl_list_remove(&s->destroy.link);
    wl_list_remove(&s->set_title.link);
    wl_list_remove(&s->set_app_id.link);
    wl_list_remove(&s->set_geometry.link);
    wl_list_remove(&s->set_override_redirect.link);
    wl_list_remove(&s->set_window_type.link);
    wl_list_remove(&s->set_decorations.link);
    wl_list_remove(&s->focus_in.link);
    wl_list_remove(&s->req_configure.link);
    wl_list_remove(&s->req_activate.link);
    wl_list_remove(&s->req_maximize.link);
    wl_list_remove(&s->req_minimize.link);
    wl_list_remove(&s->req_fullscreen.link);
    wl_list_remove(&s->link);
    surface_free_shm(s);
    free(s);
}

static void on_new_xw_surface(struct wl_listener *l, void *data) {
    struct bridge_state *st = wl_container_of(l, st, new_xw_surface);
    struct wlr_xwayland_surface *xs = data;
    struct bridge_surface *s = calloc(1, sizeof(*s));
    if (!s) return;
    s->st = st;
    s->bridge_id = ++st->next_bridge_id;
    s->is_xwayland = true;
    s->is_popup = xw_surface_is_popup(xs);
    s->xw_surf = xs;
    s->shm_fd = -1;
    wl_list_init(&s->subsurfaces);
    wl_list_insert(&st->surfaces, &s->link);

    s->associate.notify = on_xw_associate;
    wl_signal_add(&xs->events.associate, &s->associate);
    s->dissociate.notify = on_xw_dissociate;
    wl_signal_add(&xs->events.dissociate, &s->dissociate);
    s->destroy.notify = on_xw_destroy;
    wl_signal_add(&xs->events.destroy, &s->destroy);
    s->set_title.notify = on_xdg_title;
    wl_signal_add(&xs->events.set_title, &s->set_title);
    s->set_app_id.notify = on_xdg_app_id;
    wl_signal_add(&xs->events.set_class, &s->set_app_id);
    s->set_geometry.notify = on_xw_geometry;
    wl_signal_add(&xs->events.set_geometry, &s->set_geometry);
    s->set_override_redirect.notify = on_xw_override;
    wl_signal_add(&xs->events.set_override_redirect, &s->set_override_redirect);
    s->set_window_type.notify = on_xw_type;
    wl_signal_add(&xs->events.set_window_type, &s->set_window_type);
    s->set_decorations.notify = on_xw_set_decorations;
    wl_signal_add(&xs->events.set_decorations, &s->set_decorations);
    s->focus_in.notify = on_xw_focus_in;
    wl_signal_add(&xs->events.focus_in, &s->focus_in);
    s->req_configure.notify = on_xw_req_configure;
    wl_signal_add(&xs->events.request_configure, &s->req_configure);
    s->req_activate.notify = on_xw_req_activate;
    wl_signal_add(&xs->events.request_activate, &s->req_activate);
    s->req_maximize.notify = on_xw_req_maximize;
    wl_signal_add(&xs->events.request_maximize, &s->req_maximize);
    s->req_minimize.notify = on_xw_req_minimize;
    wl_signal_add(&xs->events.request_minimize, &s->req_minimize);
    s->req_fullscreen.notify = on_xw_req_fullscreen;
    wl_signal_add(&xs->events.request_fullscreen, &s->req_fullscreen);
    if (xs->surface) {
        on_xw_associate(&s->associate, NULL);
    }
}

static void on_xw_ready(struct wl_listener *l, void *data) {
    (void)data;
    struct bridge_state *st = wl_container_of(l, st, xw_ready);
    if (st->xwayland && st->xwayland->display_name) {
        snprintf(st->xwayland_display, sizeof(st->xwayland_display),
                 "%s", st->xwayland->display_name);
        wlr_xwayland_set_seat(st->xwayland, st->seat);
        bridge_update_xw_scale(st);
        send_hello(st);
    }
}

/* --------------------------------------------------------------------------
 * Cursor Shape v1 & Primary Selection forwarding
 * -------------------------------------------------------------------------- */
static uint32_t map_cursor_shape_name(const char *name) {
    if (!name || name[0] == '\0') return HAL_CURSOR_DEFAULT;
    if (strcmp(name, "text") == 0 || strcmp(name, "vertical-text") == 0)
        return HAL_CURSOR_TEXT;
    if (strcmp(name, "pointer") == 0 || strcmp(name, "grab") == 0 ||
        strcmp(name, "grabbing") == 0)
        return HAL_CURSOR_POINTER;
    if (strcmp(name, "crosshair") == 0 || strcmp(name, "cell") == 0)
        return HAL_CURSOR_PROBE;
    if (strstr(name, "resize") != NULL || strcmp(name, "move") == 0 ||
        strcmp(name, "all-scroll") == 0)
        return HAL_CURSOR_RESIZE;
    return HAL_CURSOR_DEFAULT;
}

static void on_req_cursor_shape(struct wl_listener *l, void *data) {
    struct bridge_state *st = wl_container_of(l, st, req_cursor_shape);
    struct wlr_cursor_shape_manager_v1_request_set_shape_event *ev = data;
    if (!ev) return;
    const char *name = wlr_cursor_shape_v1_name(ev->shape);
    kms_b2k_cursor_shape_t msg = { map_cursor_shape_name(name) };
    kms_bridge_send_msg(st->sock_fd, KMS_B2K_CURSOR_SHAPE, 0, &msg, sizeof(msg), -1);
}

static void on_req_set_primary_selection(struct wl_listener *l, void *data) {
    struct bridge_state *st = wl_container_of(l, st, req_set_primary_selection);
    struct wlr_seat_request_set_primary_selection_event *ev = data;
    if (!ev) return;
    wlr_seat_set_primary_selection(st->seat, ev->source, ev->serial);
}

/* --------------------------------------------------------------------------
 * Clipboard bridging (Generix <-> Wayland clients: UTF-8 text & binary MIME)
 * -------------------------------------------------------------------------- */
static void clip_source_send(struct wlr_data_source *src, const char *mime_type, int32_t fd) {
    (void)mime_type;
    struct bridge_clip_source *cs = wl_container_of(src, cs, base);
    if (cs->data && cs->len > 0) {
        size_t off = 0;
        while (off < cs->len) {
            ssize_t w = write(fd, cs->data + off, cs->len - off);
            if (w <= 0) {
                if (w < 0 && errno == EINTR) continue;
                break;
            }
            off += (size_t)w;
        }
    }
    close(fd);
}

static void clip_source_destroy(struct wlr_data_source *src) {
    struct bridge_clip_source *cs = wl_container_of(src, cs, base);
    free(cs->data);
    free(cs);
}

static const struct wlr_data_source_impl k_clip_impl = {
    .send = clip_source_send,
    .destroy = clip_source_destroy,
};

static void publish_kms_clipboard(struct bridge_state *st, const char *utf8, uint32_t len) {
    struct bridge_clip_source *cs = calloc(1, sizeof(*cs));
    if (!cs) return;
    wlr_data_source_init(&cs->base, &k_clip_impl);
    char **p = wl_array_add(&cs->base.mime_types, sizeof(char *));
    if (p) *p = strdup("text/plain;charset=utf-8");
    char **p2 = wl_array_add(&cs->base.mime_types, sizeof(char *));
    if (p2) *p2 = strdup("UTF8_STRING");
    cs->data = malloc(len + 1u);
    if (cs->data) {
        if (len > 0) memcpy(cs->data, utf8, len);
        cs->data[len] = '\0';
        cs->len = len;
    }
    st->clip_from_kms = true;
    wlr_seat_set_selection(st->seat, &cs->base, wl_display_next_serial(st->wl_display));
    st->clip_from_kms = false;
}

static void publish_kms_clipboard_data(struct bridge_state *st, const char *mime,
                                       const uint8_t *data, uint32_t len) {
    if (!mime || mime[0] == '\0') return;
    struct bridge_clip_source *cs = calloc(1, sizeof(*cs));
    if (!cs) return;
    wlr_data_source_init(&cs->base, &k_clip_impl);
    char **p = wl_array_add(&cs->base.mime_types, sizeof(char *));
    if (p) *p = strdup(mime);
    if (len > 0 && data) {
        cs->data = malloc(len);
        if (cs->data) {
            memcpy(cs->data, data, len);
            cs->len = len;
        }
    }
    st->clip_from_kms = true;
    wlr_seat_set_selection(st->seat, &cs->base, wl_display_next_serial(st->wl_display));
    st->clip_from_kms = false;
}

static void cancel_active_clip_read(struct bridge_state *st) {
    if (!st || !st->active_clip_read) return;
    struct bridge_clip_read *cr = st->active_clip_read;
    st->active_clip_read = NULL;
    if (cr->ev) wl_event_source_remove(cr->ev);
    if (cr->fd >= 0) close(cr->fd);
    if (cr->mem_fd >= 0) close(cr->mem_fd);
    free(cr->text_buf);
    free(cr);
}

static int on_clip_read_event(int fd, uint32_t mask, void *data) {
    (void)fd;
    struct bridge_clip_read *cr = (struct bridge_clip_read *)data;
    struct bridge_state *st = cr->st;
    bool done = false;

    if (cr->is_text) {
        for (;;) {
            if (cr->text_len >= cr->text_cap) { done = true; break; }
            ssize_t n = read(cr->fd, cr->text_buf + cr->text_len, cr->text_cap - cr->text_len);
            if (n > 0) {
                cr->text_len += (size_t)n;
                continue;
            }
            if (n < 0 && errno == EINTR) continue;
            if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) break;
            done = true;
            break;
        }
    } else {
        const size_t max_bin = 8u * 1024u * 1024u;
        uint8_t chunk[16384];
        for (;;) {
            if (cr->bin_len >= max_bin) { done = true; break; }
            size_t want = sizeof(chunk);
            if (cr->bin_len + want > max_bin) want = max_bin - cr->bin_len;
            ssize_t n = read(cr->fd, chunk, want);
            if (n > 0) {
                ssize_t w = write(cr->mem_fd, chunk, (size_t)n);
                if (w <= 0) { done = true; break; }
                cr->bin_len += (size_t)w;
                continue;
            }
            if (n < 0 && errno == EINTR) continue;
            if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) break;
            done = true;
            break;
        }
    }

    if (mask & (WL_EVENT_HANGUP | WL_EVENT_ERROR)) {
        done = true;
    }

    if (done) {
        if (cr->is_text) {
            if (cr->text_len > 0) {
                kms_bridge_send_msg(st->sock_fd, KMS_B2K_CLIPBOARD_TEXT, 0,
                                    cr->text_buf, (uint32_t)cr->text_len, -1);
            }
        } else if (cr->bin_len > 0 && cr->mem_fd >= 0) {
            kms_bridge_clip_data_t cd;
            memset(&cd, 0, sizeof(cd));
            snprintf(cd.mime_type, sizeof(cd.mime_type), "%s", cr->mime);
            cd.data_len = (uint32_t)cr->bin_len;
            kms_bridge_send_msg(st->sock_fd, KMS_B2K_CLIPBOARD_DATA, 0,
                                &cd, sizeof(cd), cr->mem_fd);
        }
        cancel_active_clip_read(st);
    }
    return 0;
}

static void on_req_set_selection(struct wl_listener *l, void *data) {
    struct bridge_state *st = wl_container_of(l, st, req_set_selection);
    struct wlr_seat_request_set_selection_event *ev = data;
    wlr_seat_set_selection(st->seat, ev->source, ev->serial);
    if (st->clip_from_kms || !ev->source) return;

    const char *text_mime = NULL;
    const char *bin_mime = NULL;
    char **pm;
    wl_array_for_each(pm, &ev->source->mime_types) {
        if (!*pm || (*pm)[0] == '\0') continue;
        if (strcmp(*pm, "text/plain;charset=utf-8") == 0 ||
            strcmp(*pm, "text/plain") == 0 ||
            strcmp(*pm, "UTF8_STRING") == 0) {
            if (!text_mime) text_mime = *pm;
        } else if (strcmp(*pm, "image/png") == 0 || strcmp(*pm, "image/jpeg") == 0 ||
                   strcmp(*pm, "image/webp") == 0 || !bin_mime) {
            if (!bin_mime || strcmp(*pm, "image/png") == 0) bin_mime = *pm;
        }
    }
    const char *want_mime = text_mime ? text_mime : bin_mime;
    bool is_text = (text_mime != NULL);
    if (!want_mime) return;

    cancel_active_clip_read(st);

    int fds[2];
    if (pipe2(fds, O_CLOEXEC) != 0) return;
    int rfl = fcntl(fds[0], F_GETFL, 0);
    if (rfl >= 0) fcntl(fds[0], F_SETFL, rfl | O_NONBLOCK);

    struct bridge_clip_read *cr = calloc(1, sizeof(*cr));
    if (!cr) {
        close(fds[0]);
        close(fds[1]);
        return;
    }
    cr->st = st;
    cr->fd = fds[0];
    cr->mem_fd = -1;
    cr->is_text = is_text;
    snprintf(cr->mime, sizeof(cr->mime), "%s", want_mime);
    if (is_text) {
        cr->text_cap = 65535u;
        cr->text_buf = malloc(cr->text_cap);
        if (!cr->text_buf) {
            close(fds[0]);
            close(fds[1]);
            free(cr);
            return;
        }
    } else {
        cr->mem_fd = memfd_create("gx-clip-b2k", MFD_CLOEXEC);
        if (cr->mem_fd < 0) {
            close(fds[0]);
            close(fds[1]);
            free(cr);
            return;
        }
    }

    wlr_data_source_send(ev->source, want_mime, fds[1]);
    wl_display_flush_clients(st->wl_display);

    cr->ev = wl_event_loop_add_fd(st->wl_loop, cr->fd,
                                  WL_EVENT_READABLE | WL_EVENT_HANGUP | WL_EVENT_ERROR,
                                  on_clip_read_event, cr);
    if (!cr->ev) {
        if (cr->mem_fd >= 0) close(cr->mem_fd);
        close(cr->fd);
        free(cr->text_buf);
        free(cr);
        return;
    }
    st->active_clip_read = cr;
}

/* --------------------------------------------------------------------------
 * KMS -> Bridge message handler (configure, focus, close, input, clipboard, XKB)
 * -------------------------------------------------------------------------- */
static void apply_bridge_xkb(struct bridge_state *st, const kms_k2b_xkb_config_t *cfg) {
    if (!st || !cfg) return;
    struct xkb_context *xkb_ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
    if (xkb_ctx) {
        struct xkb_rule_names rules = {0};
        if (cfg->layout[0] != '\0')  rules.layout  = cfg->layout;
        if (cfg->variant[0] != '\0') rules.variant = cfg->variant;
        if (cfg->options[0] != '\0') rules.options = cfg->options;
        struct xkb_keymap *km =
            xkb_keymap_new_from_names(xkb_ctx, &rules, XKB_KEYMAP_COMPILE_NO_FLAGS);
        if (!km) {
            km = xkb_keymap_new_from_names(xkb_ctx, NULL, XKB_KEYMAP_COMPILE_NO_FLAGS);
        }
        if (km) {
            wlr_keyboard_set_keymap(&st->vkb, km);
            xkb_keymap_unref(km);
        }
        xkb_context_unref(xkb_ctx);
    }
    int rate = cfg->repeat_rate_hz > 0 ? cfg->repeat_rate_hz : 35;
    int delay = cfg->repeat_delay_ms >= 50 ? cfg->repeat_delay_ms : 250;
    wlr_keyboard_set_repeat_info(&st->vkb, rate, delay);
}

static void bridge_enter_pointer(struct bridge_state *st, struct bridge_surface *s,
                                 double sx, double sy, bool send_motion) {
    if (!st || !s || !s->wlr_surf) return;
    /* Raise hovered XWayland window in X11 stacking order so an overlapping
     * sibling (e.g. Steam Main behind Steam Properties) never intercepts input. */
    if (s->is_xwayland && s->xw_surf && !s->is_popup && !s->xw_surf->override_redirect &&
        st->last_ptr_bid != s->bridge_id) {
        wlr_xwayland_surface_restack(s->xw_surf, NULL, XCB_STACK_MODE_ABOVE);
    }
    int gx = 0, gy = 0, gw = 0, gh = 0;
    get_surface_geometry(s, &gx, &gy, &gw, &gh);
    double rx = sx + (double)gx;
    double ry = sy + (double)gy;
    if (s->is_xwayland) {
        float xws = bridge_xw_scale(st);
        if (xws > 1.001f) {
            rx *= (double)xws;
            ry *= (double)xws;
        }
    }
    double sub_x = rx, sub_y = ry;
    struct wlr_surface *target = wlr_surface_surface_at(s->wlr_surf, rx, ry, &sub_x, &sub_y);
    if (!target) {
        target = s->wlr_surf;
        sub_x = rx;
        sub_y = ry;
    }
    st->last_ptr_bid = s->bridge_id;
    st->last_ptr_sx = sx;
    st->last_ptr_sy = sy;
    wlr_seat_pointer_notify_enter(st->seat, target, sub_x, sub_y);
    if (send_motion) {
        wlr_seat_pointer_notify_motion(st->seat, now_msec(), sub_x, sub_y);
    }
}

static void handle_kms_msg(struct bridge_state *st, const kms_bridge_hdr_t *hdr,
                           const uint8_t *payload, int recv_fd) {
    if (hdr->kind != KMS_K2B_CLIPBOARD_DATA && recv_fd >= 0) {
        close(recv_fd);
        recv_fd = -1;
    }
    switch (hdr->kind) {
    case KMS_K2B_OUTPUT_INFO: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len >= sizeof(kms_k2b_output_info_t) && st->headless_out) {
            const kms_k2b_output_info_t *info = (const kms_k2b_output_info_t *)payload;
            st->output_w = info->width ? info->width : 1280u;
            st->output_h = info->height ? info->height : 720u;
            st->output_scale = (info->scale > 0.25f) ? info->scale : 1.0f;

            struct wlr_output_state ost;
            wlr_output_state_init(&ost);
            wlr_output_state_set_enabled(&ost, true);
            wlr_output_state_set_custom_mode(&ost,
                (int32_t)st->output_w,
                (int32_t)st->output_h,
                info->refresh_mhz ? (int32_t)info->refresh_mhz : 60000);
            wlr_output_state_set_scale(&ost, st->output_scale);
            wlr_output_commit_state(st->headless_out, &ost);
            wlr_output_state_finish(&ost);

            struct bridge_surface *s;
            wl_list_for_each(s, &st->surfaces, link) {
                if (s->wlr_surf) notify_surface_scale(st, s->wlr_surf);
            }
            bridge_update_xw_scale(st);
        }
        break;
    }

    case KMS_K2B_SURFACE_POSITION: {
        if (hdr->payload_len < sizeof(kms_k2b_surface_pos_t)) break;
        const kms_k2b_surface_pos_t *p = (const kms_k2b_surface_pos_t *)payload;
        struct bridge_surface *s = find_surface(st, hdr->bridge_id);
        if (!s) break;
        int16_t nx = (p->x < INT16_MIN) ? INT16_MIN : (p->x > INT16_MAX ? INT16_MAX : (int16_t)p->x);
        int16_t ny = (p->y < INT16_MIN) ? INT16_MIN : (p->y > INT16_MAX ? INT16_MAX : (int16_t)p->y);
        s->xw_has_pos = true;
        s->xw_x = nx;
        s->xw_y = ny;
        if (s->is_xwayland && s->mapped && !s->is_popup && s->xw_surf && !s->xw_surf->override_redirect) {
            xw_configure_managed(s);
        }
        break;
    }

    case KMS_K2B_SURFACE_CONFIGURE: {
        if (hdr->payload_len < sizeof(kms_k2b_configure_t)) break;
        const kms_k2b_configure_t *c = (const kms_k2b_configure_t *)payload;
        struct bridge_surface *s = find_surface(st, hdr->bridge_id);
        if (!s) break;
        bool activated  = (c->state_flags & 1u) != 0;
        bool fullscreen = (c->state_flags & 2u) != 0;
        bool maximized  = (c->state_flags & 4u) != 0;
        if (s->is_xwayland && s->xw_surf) {
            if (!s->is_popup && !s->xw_surf->override_redirect &&
                c->width > 0 && c->height > 0 &&
                c->width <= UINT16_MAX && c->height <= UINT16_MAX) {
                s->xw_has_size = true;
                s->xw_conf_w = (uint16_t)c->width;
                s->xw_conf_h = (uint16_t)c->height;
                float xws = bridge_xw_scale(st);
                int16_t cx = (int16_t)bridge_scale_to_xw(s->xw_has_pos ? s->xw_x : 0, xws);
                int16_t cy = (int16_t)bridge_scale_to_xw(s->xw_has_pos ? s->xw_y : 0, xws);
                uint16_t cw = (uint16_t)bridge_scale_dim_to_xw(s->xw_conf_w, xws);
                uint16_t ch = (uint16_t)bridge_scale_dim_to_xw(s->xw_conf_h, xws);
                wlr_xwayland_surface_configure(s->xw_surf, cx, cy, cw, ch);
            }
            /* X activation changes X input focus: a geometry transaction for a
             * background window must not redirect X11 keyboard/pointer focus. */
            wlr_xwayland_surface_set_fullscreen(s->xw_surf, fullscreen);
            wlr_xwayland_surface_set_maximized(s->xw_surf, maximized, maximized);
        } else if (s->xdg_tl && s->xdg_tl->base && s->xdg_tl->base->initialized) {
            wlr_xdg_toplevel_set_activated(s->xdg_tl, activated);
            wlr_xdg_toplevel_set_fullscreen(s->xdg_tl, fullscreen);
            wlr_xdg_toplevel_set_maximized(s->xdg_tl, maximized);
            wlr_xdg_toplevel_set_size(s->xdg_tl, (int32_t)c->width, (int32_t)c->height);
        }
        break;
    }

    case KMS_K2B_SURFACE_FOCUS: {
        st->offered_xw_focus_bid = 0u;
        struct bridge_surface *s = find_surface(st, hdr->bridge_id);
        if (!s || !s->mapped || !s->wlr_surf || (s->is_xwayland && s->is_popup)) {
            wlr_seat_keyboard_notify_clear_focus(st->seat);
            break;
        }
        if (!s->is_xwayland) {
            if (s->xdg_tl && s->xdg_tl->base && s->xdg_tl->base->initialized) {
                wlr_xdg_toplevel_set_activated(s->xdg_tl, true);
            }
            bridge_enter_keyboard(st, s->wlr_surf);
        } else if (s->xw_surf) {
            struct wlr_xwayland_surface *xs = s->xw_surf;
            if (!xs->override_redirect) {
                wlr_xwayland_surface_restack(xs, NULL, XCB_STACK_MODE_ABOVE);
            }
            enum wlr_xwayland_icccm_input_model model = wlr_xwayland_surface_icccm_input_model(xs);
            if (model == WLR_ICCCM_INPUT_MODEL_NONE) {
                wlr_seat_keyboard_notify_clear_focus(st->seat);
            } else if (model == WLR_ICCCM_INPUT_MODEL_GLOBAL) {
                if (st->seat->keyboard_state.focused_surface != xs->surface) {
                    wlr_seat_keyboard_notify_clear_focus(st->seat);
                    st->offered_xw_focus_bid = s->bridge_id;
                    wlr_xwayland_surface_offer_focus(xs);
                }
            } else {
                wlr_xwayland_surface_activate(xs, true);
                bridge_enter_keyboard(st, xs->surface);
            }
        }
        break;
    }

    case KMS_K2B_SURFACE_CLOSE: {
        struct bridge_surface *s = find_surface(st, hdr->bridge_id);
        if (!s) break;
        if (s->is_xwayland && s->xw_surf) {
            wlr_xwayland_surface_close(s->xw_surf);
        } else if (s->xdg_tl) {
            wlr_xdg_toplevel_send_close(s->xdg_tl);
        }
        break;
    }

    case KMS_K2B_INPUT_KEY: {
        if (hdr->payload_len < sizeof(kms_k2b_input_key_t)) break;
        const kms_k2b_input_key_t *k = (const kms_k2b_input_key_t *)payload;
        struct wlr_keyboard_modifiers mods = { .depressed = k->modifiers };
        wlr_seat_set_keyboard(st->seat, &st->vkb);
        wlr_seat_keyboard_notify_modifiers(st->seat, &mods);
        wlr_seat_keyboard_notify_key(st->seat, now_msec(), k->keycode,
                                     k->state == HAL_KEY_PRESSED
                                         ? WL_KEYBOARD_KEY_STATE_PRESSED
                                         : WL_KEYBOARD_KEY_STATE_RELEASED);
        break;
    }

    case KMS_K2B_INPUT_POINTER_MOTION: {
        if (hdr->payload_len < sizeof(kms_k2b_pointer_motion_t)) break;
        const kms_k2b_pointer_motion_t *pm = (const kms_k2b_pointer_motion_t *)payload;
        struct bridge_surface *s = find_surface(st, hdr->bridge_id);
        if (s && s->wlr_surf) {
            bridge_enter_pointer(st, s, (double)pm->sx, (double)pm->sy, true);
            wlr_seat_pointer_notify_frame(st->seat);
        } else {
            st->last_ptr_bid = 0u;
            wlr_seat_pointer_clear_focus(st->seat);
        }
        break;
    }

    case KMS_K2B_INPUT_POINTER_BUTTON: {
        if (hdr->payload_len < sizeof(kms_k2b_pointer_button_t)) break;
        const kms_k2b_pointer_button_t *pb = (const kms_k2b_pointer_button_t *)payload;
        struct bridge_surface *s = hdr->bridge_id != 0u ? find_surface(st, hdr->bridge_id) : NULL;
        if (pb->state && s && s->is_xwayland && s->xw_surf && !s->is_popup &&
            !s->xw_surf->override_redirect) {
            wlr_xwayland_surface_restack(s->xw_surf, NULL, XCB_STACK_MODE_ABOVE);
        }
        if (!st->seat->pointer_state.focused_surface && s && s->wlr_surf) {
            double sx = (st->last_ptr_bid == hdr->bridge_id) ? st->last_ptr_sx : 0.0;
            double sy = (st->last_ptr_bid == hdr->bridge_id) ? st->last_ptr_sy : 0.0;
            bridge_enter_pointer(st, s, sx, sy, false);
        }
        if (st->seat->keyboard_state.focused_surface) {
            struct wlr_keyboard_modifiers mods = { .depressed = pb->modifiers };
            wlr_seat_set_keyboard(st->seat, &st->vkb);
            wlr_seat_keyboard_notify_modifiers(st->seat, &mods);
        }
        wlr_seat_pointer_notify_button(st->seat, now_msec(), pb->button,
                                       pb->state ? WL_POINTER_BUTTON_STATE_PRESSED
                                                 : WL_POINTER_BUTTON_STATE_RELEASED);
        wlr_seat_pointer_notify_frame(st->seat);
        break;
    }

    case KMS_K2B_INPUT_POINTER_AXIS: {
        if (hdr->payload_len < sizeof(kms_k2b_pointer_axis_t)) break;
        const kms_k2b_pointer_axis_t *pa = (const kms_k2b_pointer_axis_t *)payload;
        if (!st->seat->pointer_state.focused_surface && hdr->bridge_id != 0u) {
            struct bridge_surface *s = find_surface(st, hdr->bridge_id);
            if (s && s->wlr_surf) {
                double sx = (st->last_ptr_bid == hdr->bridge_id) ? st->last_ptr_sx : 0.0;
                double sy = (st->last_ptr_bid == hdr->bridge_id) ? st->last_ptr_sy : 0.0;
                bridge_enter_pointer(st, s, sx, sy, false);
            }
        }
        uint32_t raw_src = pa->source & KMS_AXIS_SOURCE_MASK;
        int32_t v120 = (pa->source & KMS_AXIS_FLAG_V120) ? pa->discrete : (pa->discrete * 120);
        bool stop_v = (pa->source & KMS_AXIS_FLAG_STOP_V) != 0u;
        bool stop_h = (pa->source & KMS_AXIS_FLAG_STOP_H) != 0u;
        bool sent = false;
        if (pa->dy != 0.0f || stop_v) {
            wlr_seat_pointer_notify_axis(st->seat, now_msec(),
                                         WL_POINTER_AXIS_VERTICAL_SCROLL,
                                         stop_v ? 0.0 : (double)pa->dy,
                                         stop_v ? 0 : v120,
                                         (enum wl_pointer_axis_source)raw_src,
                                         WL_POINTER_AXIS_RELATIVE_DIRECTION_IDENTICAL);
            sent = true;
        }
        if (pa->dx != 0.0f || stop_h) {
            wlr_seat_pointer_notify_axis(st->seat, now_msec(),
                                         WL_POINTER_AXIS_HORIZONTAL_SCROLL,
                                         stop_h ? 0.0 : (double)pa->dx,
                                         stop_h ? 0 : v120,
                                         (enum wl_pointer_axis_source)raw_src,
                                         WL_POINTER_AXIS_RELATIVE_DIRECTION_IDENTICAL);
            sent = true;
        }
        if (sent) {
            wlr_seat_pointer_notify_frame(st->seat);
        }
        break;
    }

    case KMS_K2B_CLIPBOARD_TEXT: {
        if (recv_fd >= 0) close(recv_fd);
        publish_kms_clipboard(st, (const char *)payload, hdr->payload_len);
        break;
    }

    case KMS_K2B_CLIPBOARD_DATA: {
        if (hdr->payload_len >= sizeof(kms_bridge_clip_data_t)) {
            const kms_bridge_clip_data_t *cd = (const kms_bridge_clip_data_t *)payload;
            char mime[129];
            snprintf(mime, sizeof(mime), "%.*s", (int)sizeof(cd->mime_type), cd->mime_type);
            if (cd->data_len == 0u) {
                publish_kms_clipboard_data(st, mime, NULL, 0u);
            } else if (recv_fd >= 0 && cd->data_len <= 32u * 1024u * 1024u) {
                void *m = mmap(NULL, cd->data_len, PROT_READ, MAP_SHARED, recv_fd, 0);
                if (m != MAP_FAILED) {
                    publish_kms_clipboard_data(st, mime, (const uint8_t *)m, cd->data_len);
                    munmap(m, cd->data_len);
                }
            }
        }
        if (recv_fd >= 0) close(recv_fd);
        break;
    }

    case KMS_K2B_XKB_CONFIG: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len >= sizeof(kms_k2b_xkb_config_t)) {
            apply_bridge_xkb(st, (const kms_k2b_xkb_config_t *)payload);
        }
        break;
    }

    case KMS_K2B_XWAYLAND_SCALE: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len >= sizeof(kms_k2b_xwayland_scale_t)) {
            const kms_k2b_xwayland_scale_t *xs = (const kms_k2b_xwayland_scale_t *)payload;
            st->xw_scale_native = xs->native_p ? 1 : 0;
            bridge_update_xw_scale(st);
        }
        break;
    }

    case KMS_K2B_INPUT_POINTER_REL: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len >= sizeof(kms_k2b_pointer_rel_t) && st->rel_ptr_mgr && st->seat) {
            const kms_k2b_pointer_rel_t *pr = (const kms_k2b_pointer_rel_t *)payload;
            wlr_relative_pointer_manager_v1_send_relative_motion(
                st->rel_ptr_mgr, st->seat, (uint64_t)now_msec() * 1000ULL,
                (double)pr->dx, (double)pr->dy,
                (double)pr->unaccel_dx, (double)pr->unaccel_dy);
        }
        break;
    }

    default:
        if (recv_fd >= 0) close(recv_fd);
        break;
    }
}

static int on_sock_event(int fd, uint32_t mask, void *data) {
    struct bridge_state *st = (struct bridge_state *)data;
    if (mask & (WL_EVENT_HANGUP | WL_EVENT_ERROR)) {
        wl_display_terminate(st->wl_display);
        return 0;
    }
    static uint8_t rx_buf[65536];
    for (;;) {
        kms_bridge_hdr_t hdr;
        int recv_fd = -1;
        int rc = kms_bridge_recv_msg(fd, &hdr, rx_buf, sizeof(rx_buf), &recv_fd);
        if (rc == 1) {
            handle_kms_msg(st, &hdr, rx_buf, recv_fd);
            continue;
        }
        if (recv_fd >= 0) close(recv_fd);
        if (rc == 0) {
            wl_display_terminate(st->wl_display);
            return 0;
        }
        if (errno == EAGAIN || errno == EWOULDBLOCK) return 0;
        wl_display_terminate(st->wl_display);
        return 0;
    }
}

static const struct wlr_keyboard_impl k_vkb_impl = { .name = "generix-bridge-kbd" };

static bool ensure_render_drm_device(bool shm_only) {
    if (shm_only) return false;
    const char *existing = getenv("WLR_RENDER_DRM_DEVICE");
    if (existing && existing[0] != '\0') return false;
    const char *renderer = getenv("WLR_RENDERER");
    if (renderer && strcmp(renderer, "pixman") == 0) return false;
    for (int i = 128; i <= 135; i++) {
        char path[64];
        snprintf(path, sizeof(path), "/dev/dri/renderD%d", i);
        if (access(path, R_OK | W_OK) == 0) {
            setenv("WLR_RENDER_DRM_DEVICE", path, 0);
            return true;
        }
    }
    return false;
}

static void ensure_xdg_runtime_dir(void) {
    const char *rt = getenv("XDG_RUNTIME_DIR");
    if (rt && rt[0] != '\0') return;
    char candidate[128];
    snprintf(candidate, sizeof(candidate), "/run/user/%u", (unsigned)getuid());
    struct stat st;
    if (stat(candidate, &st) == 0 && S_ISDIR(st.st_mode) && access(candidate, W_OK | X_OK) == 0) {
        setenv("XDG_RUNTIME_DIR", candidate, 1);
        return;
    }
    snprintf(candidate, sizeof(candidate), "/tmp/runtime-%u", (unsigned)getuid());
    mkdir(candidate, 0700);
    setenv("XDG_RUNTIME_DIR", candidate, 1);
}

int main(int argc, char **argv) {
    ensure_xdg_runtime_dir();
    const char *sock_path = getenv("GENERIX_KMS_BRIDGE_SOCK");
    bool enable_xwayland = true;
    bool shm_only = false;

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--socket") == 0 && i + 1 < argc) {
            sock_path = argv[++i];
        } else if (strcmp(argv[i], "--no-xwayland") == 0) {
            enable_xwayland = false;
        } else if (strcmp(argv[i], "--shm-only") == 0) {
            shm_only = true;
        }
    }
    if (!sock_path || sock_path[0] == '\0') {
        fprintf(stderr, "Usage: generix-wl-bridge --socket <path> [--no-xwayland] [--shm-only]\n");
        return 2;
    }

    wlr_log_init(WLR_ERROR, NULL);

    int sfd = socket(AF_UNIX, SOCK_SEQPACKET | SOCK_CLOEXEC, 0);
    if (sfd < 0) {
        perror("socket");
        return 1;
    }
    struct sockaddr_un addr;
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    snprintf(addr.sun_path, sizeof(addr.sun_path), "%s", sock_path);
    if (connect(sfd, (struct sockaddr *)&addr, sizeof(addr)) != 0) {
        fprintf(stderr, "[generix-wl-bridge] connect(%s) failed: %s\n", sock_path, strerror(errno));
        close(sfd);
        return 1;
    }
    int fl = fcntl(sfd, F_GETFL, 0);
    if (fl >= 0) fcntl(sfd, F_SETFL, fl | O_NONBLOCK);

    struct bridge_state st;
    memset(&st, 0, sizeof(st));
    st.sock_fd = sfd;
    st.enable_xwayland = enable_xwayland;
    st.shm_only = shm_only;
    st.output_w = 1280u;
    st.output_h = 720u;
    st.output_scale = 1.0f;
    st.xw_scale = 1.0f;
    wl_list_init(&st.surfaces);
    wl_list_init(&st.xdg_outputs);

    st.wl_display = wl_display_create();
    if (!st.wl_display) return 1;
    g_sig_display = st.wl_display;
    signal(SIGINT, on_term_signal);
    signal(SIGTERM, on_term_signal);
    signal(SIGPIPE, SIG_IGN);

    st.wl_loop = wl_display_get_event_loop(st.wl_display);
    st.backend = wlr_headless_backend_create(st.wl_loop);
    if (!st.backend) return 1;
    bool auto_drm = ensure_render_drm_device(st.shm_only);
    st.renderer = wlr_renderer_autocreate(st.backend);
    if (!st.renderer && auto_drm) {
        unsetenv("WLR_RENDER_DRM_DEVICE");
        st.renderer = wlr_renderer_autocreate(st.backend);
    }
    if (!st.renderer) return 1;
    wlr_renderer_init_wl_display(st.renderer, st.wl_display);
    st.allocator = wlr_allocator_autocreate(st.backend, st.renderer);
    if (!st.allocator) return 1;

    st.compositor = wlr_compositor_create(st.wl_display, 5, st.renderer);
    wlr_subcompositor_create(st.wl_display);
    wlr_data_device_manager_create(st.wl_display);
    wlr_primary_selection_v1_device_manager_create(st.wl_display);
    wlr_viewporter_create(st.wl_display);
    wlr_fractional_scale_manager_v1_create(st.wl_display, 1);
    st.xdg_activation = wlr_xdg_activation_v1_create(st.wl_display);
    if (st.xdg_activation) {
        st.xdg_activation_req.notify = on_xdg_activation_req;
        wl_signal_add(&st.xdg_activation->events.request_activate, &st.xdg_activation_req);
    }

    st.cursor_shape_mgr = wlr_cursor_shape_manager_v1_create(st.wl_display, 1);
    if (st.cursor_shape_mgr) {
        st.req_cursor_shape.notify = on_req_cursor_shape;
        wl_signal_add(&st.cursor_shape_mgr->events.request_set_shape, &st.req_cursor_shape);
    }
    st.rel_ptr_mgr = wlr_relative_pointer_manager_v1_create(st.wl_display);

    st.output_layout = wlr_output_layout_create(st.wl_display);
    st.headless_out = wlr_headless_add_output(st.backend, 1280, 720);
    if (st.headless_out) {
        wlr_output_init_render(st.headless_out, st.allocator, st.renderer);
        wlr_output_create_global(st.headless_out, st.wl_display);
        if (st.output_layout) {
            wlr_output_layout_add_auto(st.output_layout, st.headless_out);
        }
    }
    if (st.output_layout) {
        bridge_init_xdg_output(&st);
    }

    st.xdg_shell = wlr_xdg_shell_create(st.wl_display, 3);
    st.new_xdg_toplevel.notify = on_new_xdg_toplevel;
    wl_signal_add(&st.xdg_shell->events.new_toplevel, &st.new_xdg_toplevel);
    st.new_xdg_popup.notify = on_new_xdg_popup;
    wl_signal_add(&st.xdg_shell->events.new_popup, &st.new_xdg_popup);

    st.xdg_deco = wlr_xdg_decoration_manager_v1_create(st.wl_display);
    st.new_xdg_deco.notify = on_new_xdg_deco;
    wl_signal_add(&st.xdg_deco->events.new_toplevel_decoration, &st.new_xdg_deco);

    st.seat = wlr_seat_create(st.wl_display, "seat0");
    wlr_seat_set_capabilities(st.seat, WL_SEAT_CAPABILITY_KEYBOARD | WL_SEAT_CAPABILITY_POINTER);
    st.req_set_selection.notify = on_req_set_selection;
    wl_signal_add(&st.seat->events.request_set_selection, &st.req_set_selection);
    st.req_set_primary_selection.notify = on_req_set_primary_selection;
    wl_signal_add(&st.seat->events.request_set_primary_selection, &st.req_set_primary_selection);

    /* Virtual XKB keyboard so Wayland clients receive a valid keymap immediately */
    wlr_keyboard_init(&st.vkb, &k_vkb_impl, "generix-bridge-kbd");
    struct xkb_context *xkb_ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
    if (xkb_ctx) {
        struct xkb_keymap *km = xkb_keymap_new_from_names(xkb_ctx, NULL, XKB_KEYMAP_COMPILE_NO_FLAGS);
        if (km) {
            wlr_keyboard_set_keymap(&st.vkb, km);
            xkb_keymap_unref(km);
        }
        xkb_context_unref(xkb_ctx);
    }
    wlr_keyboard_set_repeat_info(&st.vkb, 35, 250);
    wlr_seat_set_keyboard(st.seat, &st.vkb);

    if (st.enable_xwayland) {
        st.xwayland = wlr_xwayland_create(st.wl_display, st.compositor, true);
        if (st.xwayland) {
            st.new_xw_surface.notify = on_new_xw_surface;
            wl_signal_add(&st.xwayland->events.new_surface, &st.new_xw_surface);
            st.xw_ready.notify = on_xw_ready;
            wl_signal_add(&st.xwayland->events.ready, &st.xw_ready);
            /* Lazy XWayland allocates display_name immediately; announce it in
             * the initial HELLO so X11/CEF apps (e.g. Nyxt) get DISPLAY right
             * away and wake Xwayland on first connection. */
            if (st.xwayland->display_name && st.xwayland->display_name[0] != '\0') {
                snprintf(st.xwayland_display, sizeof(st.xwayland_display),
                         "%s", st.xwayland->display_name);
            }
        }
    }

    const char *wl_sock = wl_display_add_socket_auto(st.wl_display);
    if (!wl_sock) {
        fprintf(stderr, "[generix-wl-bridge] wl_display_add_socket_auto failed\n");
        return 1;
    }
    snprintf(st.wayland_display, sizeof(st.wayland_display), "%s", wl_sock);

    if (!wlr_backend_start(st.backend)) {
        fprintf(stderr, "[generix-wl-bridge] wlr_backend_start failed\n");
        return 1;
    }

    st.sock_ev = wl_event_loop_add_fd(st.wl_loop, st.sock_fd,
                                      WL_EVENT_READABLE | WL_EVENT_HANGUP | WL_EVENT_ERROR,
                                      on_sock_event, &st);
    send_hello(&st);

    wl_display_run(st.wl_display);

    cancel_active_clip_read(&st);
    if (st.sock_ev) wl_event_source_remove(st.sock_ev);
    if (st.xwayland) {
        wl_list_remove(&st.new_xw_surface.link);
        wl_list_remove(&st.xw_ready.link);
        wlr_xwayland_destroy(st.xwayland);
    }
    wl_display_destroy_clients(st.wl_display);
    if (st.xdg_output_global) wl_global_destroy(st.xdg_output_global);
    if (st.xdg_activation) wl_list_remove(&st.xdg_activation_req.link);
    if (st.cursor_shape_mgr) wl_list_remove(&st.req_cursor_shape.link);
    wl_list_remove(&st.new_xdg_toplevel.link);
    wl_list_remove(&st.new_xdg_popup.link);
    wl_list_remove(&st.new_xdg_deco.link);
    wl_list_remove(&st.req_set_selection.link);
    wl_list_remove(&st.req_set_primary_selection.link);
    wlr_keyboard_finish(&st.vkb);
    wl_display_destroy(st.wl_display);
    close(st.sock_fd);
    return 0;
}
