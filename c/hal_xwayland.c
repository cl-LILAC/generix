#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <xkbcommon/xkbcommon-keysyms.h>
#include <wlr/types/wlr_output.h>
#include <wlr/types/wlr_scene.h>
#include <wlr/types/wlr_xdg_activation_v1.h>
#include <wlr/types/wlr_xdg_decoration_v1.h>
#include <wlr/types/wlr_xdg_shell.h>
#include <wlr/types/wlr_keyboard.h>
#include <wlr/types/wlr_seat.h>
#include <wlr/util/edges.h>
#include <wlr/xwayland.h>

struct hal_xdg_decor {
    struct wlr_xdg_toplevel_decoration_v1 *decor;
    struct wl_listener request_mode;
    struct wl_listener commit;
    struct wl_listener destroy;
};

struct hal_xdg_popup {
    struct hal_ctx       *ctx;
    struct wlr_xdg_popup *popup;
    struct wl_listener    commit;
    struct wl_listener    destroy;
};

/* --------------------------------------------------------------------------
 * XDG Toplevel Foreign Surface Listeners
 * -------------------------------------------------------------------------- */
/* Decoration ownership travels with MAP and META, without changing the ring ABI.
 * Bit 0 on MAP remains the transient flag. */
enum { SURFACE_CSD = 2u, SURFACE_DECOR_KNOWN = 4u };

static bool client_decorated(struct hal_surface_slot *slot) {
    if (slot->is_xwayland) {
        return slot->xsurface->override_redirect ||
               (slot->xsurface->decorations & WLR_XWAYLAND_SURFACE_DECORATIONS_NO_TITLE);
    }
    struct wlr_xdg_toplevel_decoration_v1 *d;
    wl_list_for_each(d, &slot->ctx->xdg_decor_mgr->decorations, link) {
        if (d->toplevel == slot->toplevel)
            return d->current.mode != WLR_XDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE;
    }
    return true; /* Plain xdg-shell clients own their decorations. */
}

static uint32_t decoration_flags(struct hal_surface_slot *slot) {
    slot->client_decorated = client_decorated(slot);
    return SURFACE_DECOR_KNOWN | (slot->client_decorated ? SURFACE_CSD : 0u);
}

static void emit_surface_meta(struct hal_surface_slot *slot);
static void emit_surface_request(struct hal_surface_slot *slot, uint32_t kind, uint32_t flags, uint32_t edges);

static void on_surface_map(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, map);
    hal_ctx_t *ctx = slot->ctx;
    slot->mapped = true;

    uint32_t app_off = 0, app_len = 0, title_off = 0, title_len = 0;
    hal_priv_ring_push_string(&ctx->ring, slot->toplevel->app_id, &app_off, &app_len);
    hal_priv_ring_push_string(&ctx->ring, slot->toplevel->title, &title_off, &title_len);

    struct wlr_box geo = slot->toplevel->base->geometry;

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_MAP;
    ev.flags = (slot->toplevel->parent != NULL) ? 1u : 0u; /* bit 0: transient dialog -> auto-float */
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    ev.u.surface_map.parent = HAL_HANDLE_NULL;
    ev.flags |= decoration_flags(slot);
    ev.u.surface_map.kind = HAL_SURFACE_TOPLEVEL;
    ev.u.surface_map.init_w = geo.width > 0 ? (uint32_t)geo.width : (uint32_t)slot->toplevel->base->surface->current.width;
    ev.u.surface_map.init_h = geo.height > 0 ? (uint32_t)geo.height : (uint32_t)slot->toplevel->base->surface->current.height;
    slot->last_buf_w = (uint32_t)slot->toplevel->base->surface->current.width;
    slot->last_buf_h = (uint32_t)slot->toplevel->base->surface->current.height;
    ev.u.surface_map.app_id_off = app_off;
    ev.u.surface_map.app_id_len = app_len;
    ev.u.surface_map.title_off = title_off;
    ev.u.surface_map.title_len = title_len;
    hal_priv_ring_push_event(ctx, &ev);
    if (slot->toplevel->requested.maximized) emit_surface_request(slot, HAL_REQ_MAXIMIZE, 1u, 0u);
}

static void on_surface_unmap(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, unmap);
    slot->mapped = false;
    slot->xw_has_pos = false;
    slot->xw_has_size = false;
    if (slot->scene_tree) {
        wlr_scene_node_set_enabled(&slot->scene_tree->node, false);
    }
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_UNMAP;
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    hal_priv_ring_push_event(slot->ctx, &ev);
}

static void on_surface_commit(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, commit);
    if (slot->toplevel->base->initial_commit) {
        wlr_xdg_surface_schedule_configure(slot->toplevel->base);
        return;
    }
    if (slot->mapped) {
        if (client_decorated(slot) != slot->client_decorated) emit_surface_meta(slot);
        uint32_t bw = (uint32_t)slot->toplevel->base->surface->current.width;
        uint32_t bh = (uint32_t)slot->toplevel->base->surface->current.height;
        /* Only notify Lisp on actual geometry changes; avoid 60-240 Hz wakeups on animation commits. */
        if (bw != slot->last_buf_w || bh != slot->last_buf_h) {
            slot->last_buf_w = bw;
            slot->last_buf_h = bh;
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_SURFACE_COMMIT;
            ev.time_ns = monotonic_ns();
            ev.target = slot->handle;
            ev.u.surface_commit.buf_w = bw;
            ev.u.surface_commit.buf_h = bh;
            hal_priv_ring_push_event(slot->ctx, &ev);
        }
    }
}

static void emit_surface_meta(struct hal_surface_slot *slot) {
    hal_ctx_t *ctx = slot->ctx;
    uint32_t app_off = 0, app_len = 0, title_off = 0, title_len = 0;
    hal_priv_ring_push_string(&ctx->ring, slot->toplevel->app_id, &app_off, &app_len);
    hal_priv_ring_push_string(&ctx->ring, slot->toplevel->title, &title_off, &title_len);
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_META;
    ev.flags = decoration_flags(slot);
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    ev.u.surface_meta.title_off = title_off;
    ev.u.surface_meta.title_len = title_len;
    ev.u.surface_meta.app_id_off = app_off;
    ev.u.surface_meta.app_id_len = app_len;
    hal_priv_ring_push_event(ctx, &ev);
}

static void on_surface_set_title(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, set_title);
    emit_surface_meta(slot);
}

static void on_surface_set_app_id(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, set_app_id);
    emit_surface_meta(slot);
}

static void emit_surface_request(struct hal_surface_slot *slot,
                                 uint32_t req_kind, uint32_t flags, uint32_t edges) {
    if (slot->is_xwayland && (!slot->mapped || slot->xw_popup)) return;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_REQUEST;
    ev.flags = flags;
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    ev.u.surface_request.request_kind = req_kind;
    ev.u.surface_request.edges = edges;
    hal_priv_ring_push_event(slot->ctx, &ev);
}

static void on_surface_req_maximize(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, request_maximize);
    if (!slot || !slot->toplevel || !slot->toplevel->base) return;
    bool want = slot->toplevel->requested.maximized;
    if (slot->mapped)
        emit_surface_request(slot, HAL_REQ_MAXIMIZE, want ? 1u : 0u, 0u);
    else if (slot->toplevel->base->initialized)
        wlr_xdg_surface_schedule_configure(slot->toplevel->base);
}

static void on_surface_req_fullscreen(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, request_fullscreen);
    if (!slot || !slot->toplevel || !slot->toplevel->base) return;
    bool want = slot->toplevel->requested.fullscreen;
    if (slot->toplevel->base->initialized) {
        wlr_xdg_toplevel_set_fullscreen(slot->toplevel, want);
        wlr_xdg_surface_schedule_configure(slot->toplevel->base);
    }
    emit_surface_request(slot, HAL_REQ_FULLSCREEN, want ? 1u : 0u, 0u);
}

static void on_surface_req_minimize(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, request_minimize);
    if (!slot || !slot->toplevel || !slot->toplevel->base) return;
    if (slot->toplevel->base->initialized) {
        wlr_xdg_surface_schedule_configure(slot->toplevel->base);
    }
}

static void on_surface_req_move(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, request_move);
    emit_surface_request(slot, HAL_REQ_MOVE, 0u, 0u);
}

static void on_surface_req_resize(struct wl_listener *listener, void *data) {
    struct wlr_xdg_toplevel_resize_event *rev = data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, request_resize);
    emit_surface_request(slot, HAL_REQ_RESIZE, 0u, rev ? rev->edges : 0u);
}

static void on_surface_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, destroy);
    if (slot->mapped) {
        slot->mapped = false;
        if (slot->scene_tree) {
            wlr_scene_node_set_enabled(&slot->scene_tree->node, false);
        }
        hal_event_t ev;
        memset(&ev, 0, sizeof(ev));
        ev.kind = HAL_EV_SURFACE_UNMAP;
        ev.time_ns = monotonic_ns();
        ev.target = slot->handle;
        hal_priv_ring_push_event(slot->ctx, &ev);
    }
    wl_list_remove(&slot->map.link);
    wl_list_remove(&slot->unmap.link);
    wl_list_remove(&slot->commit.link);
    wl_list_remove(&slot->destroy.link);
    wl_list_remove(&slot->set_title.link);
    wl_list_remove(&slot->set_app_id.link);
    wl_list_remove(&slot->request_maximize.link);
    wl_list_remove(&slot->request_fullscreen.link);
    wl_list_remove(&slot->request_minimize.link);
    wl_list_remove(&slot->request_move.link);
    wl_list_remove(&slot->request_resize.link);
    slot->mapped = false;
    slot->in_use = false;
    slot->toplevel = NULL;
    slot->scene_tree = NULL;
}

static void on_new_xdg_toplevel(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, new_xdg_toplevel);
    struct wlr_xdg_toplevel *toplevel = data;

    struct hal_surface_slot *slot = NULL;
    uint32_t idx = 0;
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (!ctx->surfaces[i].in_use) {
            slot = &ctx->surfaces[i];
            idx = i;
            break;
        }
    }
    if (!slot) return;

    slot->in_use = true;
    slot->mapped = false;
    slot->is_xwayland = false;
    slot->last_buf_w = 0;
    slot->last_buf_h = 0;
    slot->xw_associated = false;
    slot->xw_has_pos = false;
    slot->xw_has_size = false;
    slot->xw_x = 0;
    slot->xw_y = 0;
    slot->xw_w = 0;
    slot->xw_h = 0;
    slot->gen++;
    slot->handle = make_handle(slot->gen, idx);
    slot->ctx = ctx;
    slot->toplevel = toplevel;
    slot->scene_tree = wlr_scene_xdg_surface_create(ctx->layer_windows, toplevel->base);
    toplevel->base->data = slot->scene_tree;
    if (slot->scene_tree) {
        slot->scene_tree->node.data = slot; /* non-NULL marks persistent foreign surface subtree */
        wlr_scene_node_set_enabled(&slot->scene_tree->node, false);
    }

    slot->map.notify = on_surface_map;
    wl_signal_add(&toplevel->base->surface->events.map, &slot->map);
    slot->unmap.notify = on_surface_unmap;
    wl_signal_add(&toplevel->base->surface->events.unmap, &slot->unmap);
    slot->commit.notify = on_surface_commit;
    wl_signal_add(&toplevel->base->surface->events.commit, &slot->commit);
    slot->destroy.notify = on_surface_destroy;
    wl_signal_add(&toplevel->events.destroy, &slot->destroy);
    slot->set_title.notify = on_surface_set_title;
    wl_signal_add(&toplevel->events.set_title, &slot->set_title);
    slot->set_app_id.notify = on_surface_set_app_id;
    wl_signal_add(&toplevel->events.set_app_id, &slot->set_app_id);
    slot->request_maximize.notify = on_surface_req_maximize;
    wl_signal_add(&toplevel->events.request_maximize, &slot->request_maximize);
    slot->request_fullscreen.notify = on_surface_req_fullscreen;
    wl_signal_add(&toplevel->events.request_fullscreen, &slot->request_fullscreen);
    slot->request_minimize.notify = on_surface_req_minimize;
    wl_signal_add(&toplevel->events.request_minimize, &slot->request_minimize);
    slot->request_move.notify = on_surface_req_move;
    wl_signal_add(&toplevel->events.request_move, &slot->request_move);
    slot->request_resize.notify = on_surface_req_resize;
    wl_signal_add(&toplevel->events.request_resize, &slot->request_resize);
}

/* --------------------------------------------------------------------------
 * XDG Server-Side Decoration & XDG Popup Support (Slice 2 WM Primitives)
 * -------------------------------------------------------------------------- */
static void negotiate_decoration(struct wlr_xdg_toplevel_decoration_v1 *decor) {
    if (!decor->toplevel->base->initialized) return;
    enum wlr_xdg_toplevel_decoration_v1_mode mode =
        decor->requested_mode == WLR_XDG_TOPLEVEL_DECORATION_V1_MODE_CLIENT_SIDE
        ? WLR_XDG_TOPLEVEL_DECORATION_V1_MODE_CLIENT_SIDE
        : WLR_XDG_TOPLEVEL_DECORATION_V1_MODE_SERVER_SIDE;
    wlr_xdg_toplevel_decoration_v1_set_mode(decor, mode);
}

static void on_decor_request_mode(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_xdg_decor *d = wl_container_of(listener, d, request_mode);
    negotiate_decoration(d->decor);
}

static void on_decor_commit(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_xdg_decor *d = wl_container_of(listener, d, commit);
    if (d->decor->toplevel->base->initial_commit) {
        negotiate_decoration(d->decor);
    }
}

static void on_decor_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_xdg_decor *d = wl_container_of(listener, d, destroy);
    wl_list_remove(&d->request_mode.link);
    wl_list_remove(&d->commit.link);
    wl_list_remove(&d->destroy.link);
    free(d);
}

static void on_new_toplevel_decoration(struct wl_listener *listener, void *data) {
    (void)listener;
    struct wlr_xdg_toplevel_decoration_v1 *decor = data;
    struct hal_xdg_decor *d = calloc(1, sizeof(*d));
    if (!d) return;
    d->decor = decor;
    d->request_mode.notify = on_decor_request_mode;
    wl_signal_add(&decor->events.request_mode, &d->request_mode);
    d->commit.notify = on_decor_commit;
    wl_signal_add(&decor->toplevel->base->surface->events.commit, &d->commit);
    d->destroy.notify = on_decor_destroy;
    wl_signal_add(&decor->events.destroy, &d->destroy);
    negotiate_decoration(decor);
}

static void on_popup_commit(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_xdg_popup *p = wl_container_of(listener, p, commit);
    if (p->popup->base->initial_commit) {
        struct wlr_box box = {
            .x = 0, .y = 0,
            .width = (int)p->ctx->cfg.init_width,
            .height = (int)p->ctx->cfg.init_height,
        };
        for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
            if (p->ctx->outputs[i].in_use && p->ctx->outputs[i].wlr_output) {
                box.width = p->ctx->outputs[i].wlr_output->width;
                box.height = p->ctx->outputs[i].wlr_output->height;
                break;
            }
        }
        wlr_xdg_popup_unconstrain_from_box(p->popup, &box);
        wlr_xdg_surface_schedule_configure(p->popup->base);
    }
}

static void on_popup_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_xdg_popup *p = wl_container_of(listener, p, destroy);
    wl_list_remove(&p->commit.link);
    wl_list_remove(&p->destroy.link);
    free(p);
}

static void on_new_xdg_popup(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, new_xdg_popup);
    struct wlr_xdg_popup *popup = data;
    struct wlr_xdg_surface *parent = wlr_xdg_surface_try_from_wlr_surface(popup->parent);
    struct wlr_scene_tree *parent_tree =
        (parent && parent->data) ? (struct wlr_scene_tree *)parent->data : ctx->layer_windows;
    struct wlr_scene_tree *popup_tree = wlr_scene_xdg_surface_create(parent_tree, popup->base);
    if (popup_tree) {
        popup_tree->node.data = popup; /* non-NULL marks persistent XDG popup subtree */
    }
    popup->base->data = popup_tree;

    struct hal_xdg_popup *p = calloc(1, sizeof(*p));
    if (!p) return;
    p->ctx = ctx;
    p->popup = popup;
    p->commit.notify = on_popup_commit;
    wl_signal_add(&popup->base->surface->events.commit, &p->commit);
    p->destroy.notify = on_popup_destroy;
    wl_signal_add(&popup->events.destroy, &p->destroy);
}

/* --------------------------------------------------------------------------
 * xdg_activation_v1 and lazy XWayland support
 * -------------------------------------------------------------------------- */
static struct hal_surface_slot *find_surface_by_wlr_surface(hal_ctx_t *ctx, struct wlr_surface *surf) {
    if (!surf) return NULL;
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        struct hal_surface_slot *s = &ctx->surfaces[i];
        if (!s->in_use) continue;
        if (!s->is_xwayland && s->toplevel && s->toplevel->base->surface == surf) return s;
        if (s->is_xwayland && s->xsurface && s->xsurface->surface == surf) return s;
    }
    return NULL;
}

void hal_priv_on_xdg_activation_request(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, xdg_activation_request);
    struct wlr_xdg_activation_v1_request_activate_event *ev = data;
    struct hal_surface_slot *slot = find_surface_by_wlr_surface(ctx, ev->surface);
    if (slot) {
        emit_surface_request(slot, HAL_REQ_ACTIVATE, 1u, 0u);
    }
}

static bool xw_is_popup(const struct wlr_xwayland_surface *xs) {
    static const enum wlr_xwayland_net_wm_window_type passive_types[] = {
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_TOOLTIP, WLR_XWAYLAND_NET_WM_WINDOW_TYPE_POPUP_MENU,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_DROPDOWN_MENU, WLR_XWAYLAND_NET_WM_WINDOW_TYPE_COMBO,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_NOTIFICATION, WLR_XWAYLAND_NET_WM_WINDOW_TYPE_DND,
        WLR_XWAYLAND_NET_WM_WINDOW_TYPE_SPLASH,
    };
    if (xs->override_redirect) return true;
    /* wlroots resolves and caches these atoms for the lifetime of its XWM. */
    for (size_t i = 0; i < sizeof(passive_types) / sizeof(passive_types[0]); ++i)
        if (wlr_xwayland_surface_has_window_type(xs, passive_types[i])) return true;
    return false;
}

static void enter_keyboard_focus(hal_ctx_t *ctx, struct wlr_surface *surface) {
    struct wlr_keyboard *kb = wlr_seat_get_keyboard(ctx->seat);
    struct wlr_keyboard_modifiers empty = {0};
    /* A held compositor shortcut must never seed repeat in the new client. */
    wlr_seat_keyboard_notify_enter(ctx->seat, surface, NULL, 0, kb ? &kb->modifiers : &empty);
}

static void on_xw_focus_in(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, xw_focus_in);
    if (!slot->mapped || slot->xw_popup || slot->ctx->offered_xw_focus != slot->handle) return;
    slot->ctx->offered_xw_focus = HAL_HANDLE_NULL;
    wlr_xwayland_surface_activate(slot->xsurface, true);
    enter_keyboard_focus(slot->ctx, slot->xsurface->surface);
}

static void xw_set_buf_dest_size_iter(struct wlr_scene_buffer *sbuf, int sx, int sy, void *data) {
    (void)sx;
    (void)sy;
    float s = *(const float *)data;
    struct wlr_scene_surface *ssurf = wlr_scene_surface_try_from_buffer(sbuf);
    if (!ssurf || !ssurf->surface) return;
    int sw = ssurf->surface->current.width;
    int sh = ssurf->surface->current.height;
    if (sw <= 0 || sh <= 0) return;
    int dw = (s > 1.001f) ? hal_scale_dim_from_xw(sw, s) : sw;
    int dh = (s > 1.001f) ? hal_scale_dim_from_xw(sh, s) : sh;
    if (sbuf->dst_width != dw || sbuf->dst_height != dh) {
        wlr_scene_buffer_set_dest_size(sbuf, dw, dh);
    }
}

static void xw_apply_surface_dest_size(struct hal_surface_slot *slot) {
    if (!slot || !slot->is_xwayland || !slot->scene_tree) return;
    float s = slot->ctx->xw_scale;
    wlr_scene_node_for_each_buffer(&slot->scene_tree->node, xw_set_buf_dest_size_iter, &s);
}

static void on_xw_surface_commit(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, commit);
    xw_apply_surface_dest_size(slot);
}

static float compute_xw_scale(hal_ctx_t *ctx) {
    if (!ctx || !atomic_load_explicit(&ctx->xw_native_scale, memory_order_relaxed)) {
        return 1.0f;
    }
    float best = 1.0f;
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        struct hal_output_slot *o = &ctx->outputs[i];
        if (o->in_use && o->wlr_output && o->wlr_output->enabled && o->wlr_output->scale > best) {
            best = o->wlr_output->scale;
        }
    }
    return best;
}

void hal_priv_update_xw_scale(hal_ctx_t *ctx) {
    if (!ctx) return;
    float new_scale = compute_xw_scale(ctx);
    bool changed = (new_scale != ctx->xw_scale);
    ctx->xw_scale = new_scale;
    hal_priv_send_xdg_outputs(ctx);
    if (!changed) return;

    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        struct hal_surface_slot *slot = &ctx->surfaces[i];
        if (!slot->in_use || !slot->is_xwayland || !slot->mapped || !slot->xsurface) continue;
        xw_apply_surface_dest_size(slot);
        if (slot->xw_popup) {
            if (slot->scene_tree) {
                wlr_scene_node_set_position(&slot->scene_tree->node,
                                            hal_scale_from_xw(slot->xsurface->x, new_scale),
                                            hal_scale_from_xw(slot->xsurface->y, new_scale));
            }
        } else if (!slot->xsurface->override_redirect && slot->xw_has_size &&
                   slot->xw_w > 0 && slot->xw_h > 0) {
            int16_t cx = (int16_t)hal_scale_to_xw(slot->xw_has_pos ? slot->xw_x : 0, new_scale);
            int16_t cy = (int16_t)hal_scale_to_xw(slot->xw_has_pos ? slot->xw_y : 0, new_scale);
            uint16_t cw = (uint16_t)hal_scale_dim_to_xw(slot->xw_w, new_scale);
            uint16_t ch = (uint16_t)hal_scale_dim_to_xw(slot->xw_h, new_scale);
            wlr_xwayland_surface_configure(slot->xsurface, cx, cy, cw, ch);
        }
    }
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use && ctx->outputs[i].wlr_output &&
            ctx->outputs[i].wlr_output->enabled && !ctx->cfg.headless_p) {
            wlr_output_schedule_frame(ctx->outputs[i].wlr_output);
        }
    }
}

static void on_xw_surface_map(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, map);
    hal_ctx_t *ctx = slot->ctx;
    struct wlr_xwayland_surface *xs = slot->xsurface;
    slot->mapped = true;
    slot->xw_popup = xw_is_popup(xs);

    if (xs->surface && !slot->scene_tree) {
        struct wlr_scene_tree *parent = slot->xw_popup ? ctx->layer_xw_popups : ctx->layer_windows;
        if (parent) slot->scene_tree = wlr_scene_subsurface_tree_create(parent, xs->surface);
        if (slot->scene_tree) {
            slot->scene_tree->node.data = slot;
            wlr_scene_node_set_enabled(&slot->scene_tree->node, true);
        }
    }
    /* Register commit listener AFTER wlr_scene_subsurface_tree_create so our
     * dest-size downscaling runs after wlr_scene_surface resets dest_size. */
    if (xs->surface && !slot->xw_commit_bound) {
        slot->commit.notify = on_xw_surface_commit;
        wl_signal_add(&xs->surface->events.commit, &slot->commit);
        slot->xw_commit_bound = true;
    }
    xw_apply_surface_dest_size(slot);

    if (slot->xw_popup) {
        if (slot->scene_tree) {
            wlr_scene_node_set_position(&slot->scene_tree->node,
                                        hal_scale_from_xw(xs->x, ctx->xw_scale),
                                        hal_scale_from_xw(xs->y, ctx->xw_scale));
        }
        return;
    }

    uint32_t app_off = 0, app_len = 0, title_off = 0, title_len = 0;
    hal_priv_ring_push_string(&ctx->ring, xs->class ? xs->class : "xwayland", &app_off, &app_len);
    hal_priv_ring_push_string(&ctx->ring, xs->title ? xs->title : "", &title_off, &title_len);

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_MAP;
    ev.flags = (xs->parent != NULL || xs->modal) ? 1u : 0u;
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    ev.flags |= decoration_flags(slot);
    ev.u.surface_map.kind = HAL_SURFACE_TOPLEVEL;
    ev.u.surface_map.init_w = xs->width ? (uint32_t)hal_scale_dim_from_xw(xs->width, ctx->xw_scale) : 640u;
    ev.u.surface_map.init_h = xs->height ? (uint32_t)hal_scale_dim_from_xw(xs->height, ctx->xw_scale) : 480u;
    ev.u.surface_map.app_id_off = app_off;
    ev.u.surface_map.app_id_len = app_len;
    ev.u.surface_map.title_off = title_off;
    ev.u.surface_map.title_len = title_len;
    hal_priv_ring_push_event(ctx, &ev);
    if (xs->maximized_horz && xs->maximized_vert) emit_surface_request(slot, HAL_REQ_MAXIMIZE, 1u, 0u);
}

static void xw_unmap_slot(struct hal_surface_slot *slot) {
    bool was_mapped = slot->mapped;
    if (slot->ctx->offered_xw_focus == slot->handle) slot->ctx->offered_xw_focus = HAL_HANDLE_NULL;
    slot->mapped = false;
    slot->xw_has_pos = false;
    slot->xw_has_size = false;
    if (slot->xw_commit_bound) {
        wl_list_remove(&slot->commit.link);
        slot->xw_commit_bound = false;
    }
    if (slot->scene_tree) {
        wlr_scene_node_destroy(&slot->scene_tree->node);
        slot->scene_tree = NULL;
    }
    if (!was_mapped || slot->xw_popup) return;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_UNMAP;
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    hal_priv_ring_push_event(slot->ctx, &ev);
}

static void on_xw_surface_unmap(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, unmap);
    xw_unmap_slot(slot);
}

static void on_xw_associate(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, xw_associate);
    if (!slot->xsurface || !slot->xsurface->surface || slot->xw_associated) return;
    slot->xw_associated = true;
    slot->map.notify = on_xw_surface_map;
    wl_signal_add(&slot->xsurface->surface->events.map, &slot->map);
    slot->unmap.notify = on_xw_surface_unmap;
    wl_signal_add(&slot->xsurface->surface->events.unmap, &slot->unmap);
}

static void on_xw_dissociate(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, xw_dissociate);
    if (slot->mapped) {
        xw_unmap_slot(slot);
    }
    if (slot->xw_associated) {
        if (slot->xw_commit_bound) {
            wl_list_remove(&slot->commit.link);
            slot->xw_commit_bound = false;
        }
        wl_list_remove(&slot->map.link);
        wl_list_remove(&slot->unmap.link);
        slot->xw_associated = false;
    }
}

static void update_xw_role(struct hal_surface_slot *slot, void *data) {
    if (!slot->mapped || slot->xw_popup == xw_is_popup(slot->xsurface)) return;

    /* A mapped X window can change roles. Retire its previous identity so
     * queued configure/focus operations cannot target the replacement. */
    if (slot->ctx->seat->keyboard_state.focused_surface == slot->xsurface->surface) {
        wlr_seat_keyboard_notify_clear_focus(slot->ctx->seat);
        wlr_xwayland_surface_activate(slot->xsurface, false);
    }
    on_xw_surface_unmap(&slot->unmap, data);
    slot->handle = make_handle(++slot->gen, handle_index(slot->handle));
    on_xw_surface_map(&slot->map, data);
}

static void on_xw_override(struct wl_listener *listener, void *data) {
    struct hal_surface_slot *slot = wl_container_of(listener, slot, xw_override);
    update_xw_role(slot, data);
}

static void on_xw_type(struct wl_listener *listener, void *data) {
    struct hal_surface_slot *slot = wl_container_of(listener, slot, xw_type);
    update_xw_role(slot, data);
}

static void on_xw_geometry(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, xw_geometry);
    if (slot->mapped && slot->xw_popup && slot->scene_tree) {
        float s = slot->ctx->xw_scale;
        wlr_scene_node_set_position(&slot->scene_tree->node,
                                    hal_scale_from_xw(slot->xsurface->x, s),
                                    hal_scale_from_xw(slot->xsurface->y, s));
    }
}

static void on_xw_request_configure(struct wl_listener *listener, void *data) {
    struct wlr_xwayland_surface_configure_event *ev = data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, xw_request_configure);
    if (!slot || !slot->xsurface || !ev->width || !ev->height) return;
    if (slot->xw_popup || !slot->mapped) {
        wlr_xwayland_surface_configure(slot->xsurface, ev->x, ev->y, ev->width, ev->height);
        return;
    }
    /* Keep managed XWayland windows at the compositor's authoritative position
     * (and size once configured) so client ConfigureRequests cannot move the X11
     * window past the root screen edge and clip XWayland pointer input. */
    float s = slot->ctx->xw_scale;
    int16_t cx = slot->xw_has_pos ? (int16_t)hal_scale_to_xw(slot->xw_x, s) : 0;
    int16_t cy = slot->xw_has_pos ? (int16_t)hal_scale_to_xw(slot->xw_y, s) : 0;
    uint16_t cw = slot->xw_has_size ? (uint16_t)hal_scale_dim_to_xw(slot->xw_w, s) : ev->width;
    uint16_t ch = slot->xw_has_size ? (uint16_t)hal_scale_dim_to_xw(slot->xw_h, s) : ev->height;
    if (cw > 0 && ch > 0) {
        wlr_xwayland_surface_configure(slot->xsurface, cx, cy, cw, ch);
    }
}

static void on_xw_request_maximize(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, request_maximize);
    if (!slot || !slot->xsurface) return;
    bool want = slot->xsurface->maximized_horz || slot->xsurface->maximized_vert;
    if (!slot->mapped) return;
    emit_surface_request(slot, HAL_REQ_MAXIMIZE, want ? 1u : 0u, 0u);
}

static void on_xw_request_minimize(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, request_minimize);
    if (!slot || !slot->xsurface) return;
    wlr_xwayland_surface_set_minimized(slot->xsurface, false);
}

static void on_xw_request_fullscreen(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, request_fullscreen);
    emit_surface_request(slot, HAL_REQ_FULLSCREEN, slot->xsurface->fullscreen ? 1u : 0u, 0u);
}

static void on_xw_request_activate(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, xw_request_activate);
    emit_surface_request(slot, HAL_REQ_ACTIVATE, 1u, 0u);
}

static void emit_xw_meta(struct hal_surface_slot *slot) {
    if (!slot->in_use || !slot->mapped || slot->xw_popup || !slot->xsurface) return;
    hal_ctx_t *ctx = slot->ctx;
    uint32_t app_off = 0, app_len = 0, title_off = 0, title_len = 0;
    hal_priv_ring_push_string(&ctx->ring, slot->xsurface->class ? slot->xsurface->class : "xwayland", &app_off, &app_len);
    hal_priv_ring_push_string(&ctx->ring, slot->xsurface->title ? slot->xsurface->title : "", &title_off, &title_len);
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_META;
    ev.flags = decoration_flags(slot);
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    ev.u.surface_meta.app_id_off = app_off;
    ev.u.surface_meta.app_id_len = app_len;
    ev.u.surface_meta.title_off = title_off;
    ev.u.surface_meta.title_len = title_len;
    hal_priv_ring_push_event(ctx, &ev);
}

static void on_xw_set_meta(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, set_title);
    emit_xw_meta(slot);
}
static void on_xw_set_class(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, set_app_id);
    emit_xw_meta(slot);
}
static void on_xw_set_decorations(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, set_decorations);
    emit_xw_meta(slot);
}

static void on_xw_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, destroy);
    if (slot->mapped) {
        xw_unmap_slot(slot);
    }
    if (slot->xw_associated) {
        if (slot->xw_commit_bound) {
            wl_list_remove(&slot->commit.link);
            slot->xw_commit_bound = false;
        }
        wl_list_remove(&slot->map.link);
        wl_list_remove(&slot->unmap.link);
        slot->xw_associated = false;
    }
    wl_list_remove(&slot->xw_associate.link);
    wl_list_remove(&slot->xw_dissociate.link);
    wl_list_remove(&slot->xw_geometry.link);
    wl_list_remove(&slot->xw_override.link);
    wl_list_remove(&slot->xw_type.link);
    wl_list_remove(&slot->xw_focus_in.link);
    wl_list_remove(&slot->xw_request_configure.link);
    wl_list_remove(&slot->request_maximize.link);
    wl_list_remove(&slot->request_minimize.link);
    wl_list_remove(&slot->request_fullscreen.link);
    wl_list_remove(&slot->xw_request_activate.link);
    wl_list_remove(&slot->set_decorations.link);
    wl_list_remove(&slot->set_title.link);
    wl_list_remove(&slot->set_app_id.link);
    wl_list_remove(&slot->destroy.link);
    if (slot->scene_tree) {
        wlr_scene_node_destroy(&slot->scene_tree->node);
        slot->scene_tree = NULL;
    }
    slot->in_use = false;
    slot->mapped = false;
    slot->is_xwayland = false;
    slot->xw_has_pos = false;
    slot->xw_has_size = false;
    slot->xw_x = 0;
    slot->xw_y = 0;
    slot->xw_w = 0;
    slot->xw_h = 0;
    slot->xsurface = NULL;
}

static void on_xw_ready(struct wl_listener *listener, void *data) {
    (void)data;
    hal_ctx_t *ctx = wl_container_of(listener, ctx, xw_ready);
    if (ctx->xwayland) {
        wlr_xwayland_set_seat(ctx->xwayland, ctx->seat);
        if (ctx->xwayland->display_name) {
            snprintf(ctx->xdisplay_name, sizeof(ctx->xdisplay_name), "%s",
                     ctx->xwayland->display_name);
        }
        hal_priv_update_xw_scale(ctx);
    }
}

static void on_xw_new_surface(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, xw_new_surface);
    struct wlr_xwayland_surface *xsurf = data;

    struct hal_surface_slot *slot = NULL;
    uint32_t idx = 0;
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (!ctx->surfaces[i].in_use) {
            slot = &ctx->surfaces[i];
            idx = i;
            break;
        }
    }
    if (!slot) return;

    slot->in_use = true;
    slot->mapped = false;
    slot->is_xwayland = true;
    slot->xw_associated = false;
    slot->xw_commit_bound = false;
    slot->xw_has_pos = false;
    slot->xw_has_size = false;
    slot->xw_x = 0;
    slot->xw_y = 0;
    slot->xw_w = 0;
    slot->xw_h = 0;
    slot->gen++;
    slot->handle = make_handle(slot->gen, idx);
    slot->ctx = ctx;
    slot->toplevel = NULL;
    slot->xsurface = xsurf;
    slot->scene_tree = NULL;

    slot->xw_popup = xw_is_popup(xsurf);
    slot->xw_type.notify = on_xw_type;
    wl_signal_add(&xsurf->events.set_window_type, &slot->xw_type);
    slot->xw_focus_in.notify = on_xw_focus_in;
    wl_signal_add(&xsurf->events.focus_in, &slot->xw_focus_in);
    slot->xw_override.notify = on_xw_override;
    wl_signal_add(&xsurf->events.set_override_redirect, &slot->xw_override);
    slot->xw_geometry.notify = on_xw_geometry;
    wl_signal_add(&xsurf->events.set_geometry, &slot->xw_geometry);
    slot->xw_associate.notify = on_xw_associate;
    wl_signal_add(&xsurf->events.associate, &slot->xw_associate);
    slot->xw_dissociate.notify = on_xw_dissociate;
    wl_signal_add(&xsurf->events.dissociate, &slot->xw_dissociate);
    slot->xw_request_configure.notify = on_xw_request_configure;
    wl_signal_add(&xsurf->events.request_configure, &slot->xw_request_configure);
    slot->request_maximize.notify = on_xw_request_maximize;
    wl_signal_add(&xsurf->events.request_maximize, &slot->request_maximize);
    slot->request_minimize.notify = on_xw_request_minimize;
    wl_signal_add(&xsurf->events.request_minimize, &slot->request_minimize);
    slot->request_fullscreen.notify = on_xw_request_fullscreen;
    wl_signal_add(&xsurf->events.request_fullscreen, &slot->request_fullscreen);
    slot->xw_request_activate.notify = on_xw_request_activate;
    wl_signal_add(&xsurf->events.request_activate, &slot->xw_request_activate);
    slot->set_decorations.notify = on_xw_set_decorations;
    wl_signal_add(&xsurf->events.set_decorations, &slot->set_decorations);
    slot->set_title.notify = on_xw_set_meta;
    wl_signal_add(&xsurf->events.set_title, &slot->set_title);
    slot->set_app_id.notify = on_xw_set_class;
    wl_signal_add(&xsurf->events.set_class, &slot->set_app_id);
    slot->destroy.notify = on_xw_destroy;
    wl_signal_add(&xsurf->events.destroy, &slot->destroy);
}

void hal_priv_init_xdg_shell(hal_ctx_t *ctx) {
    ctx->xdg_shell = wlr_xdg_shell_create(ctx->wl_display, 5);
    ctx->new_xdg_toplevel.notify = on_new_xdg_toplevel;
    wl_signal_add(&ctx->xdg_shell->events.new_toplevel, &ctx->new_xdg_toplevel);
    ctx->new_xdg_popup.notify = on_new_xdg_popup;
    wl_signal_add(&ctx->xdg_shell->events.new_popup, &ctx->new_xdg_popup);

    ctx->xdg_decor_mgr = wlr_xdg_decoration_manager_v1_create(ctx->wl_display);
    ctx->new_toplevel_decoration.notify = on_new_toplevel_decoration;
    wl_signal_add(&ctx->xdg_decor_mgr->events.new_toplevel_decoration,
                  &ctx->new_toplevel_decoration);
}

void hal_priv_init_xwayland(hal_ctx_t *ctx) {
    /* Lazy XWayland (does not spawn Xwayland binary until an X11 app actually connects) */
    const char *no_xw = getenv("GENERIX_NO_XWAYLAND");
    if (!no_xw || strcmp(no_xw, "1") != 0) {
        ctx->xwayland = wlr_xwayland_create(ctx->wl_display, ctx->compositor, true);
        if (ctx->xwayland) {
            ctx->xw_ready.notify = on_xw_ready;
            wl_signal_add(&ctx->xwayland->events.ready, &ctx->xw_ready);
            ctx->xw_new_surface.notify = on_xw_new_surface;
            wl_signal_add(&ctx->xwayland->events.new_surface, &ctx->xw_new_surface);
            if (ctx->xwayland->display_name) {
                snprintf(ctx->xdisplay_name, sizeof(ctx->xdisplay_name), "%s",
                         ctx->xwayland->display_name);
            }
        }
    }
}

int hal_tap_navigation_key(hal_ctx_t *ctx, hal_handle_t surface_id, uint32_t keysym) {
    uint32_t code;
    switch (keysym) {
    case XKB_KEY_Home: code = KEY_HOME; break;
    case XKB_KEY_End: code = KEY_END; break;
    case XKB_KEY_Page_Up: code = KEY_PAGEUP; break;
    case XKB_KEY_Page_Down: code = KEY_PAGEDOWN; break;
    default: return 0;
    }
    return ctx && surface_id && hal_priv_push_ctrl(ctx, (ctrl_msg_t){
        .kind = CTRL_TAP_NAVIGATION_KEY, .handle = surface_id, .a = code });
}

/* The modifier change, press, release and restoration stay in one display
 * thread operation. No fake state enters the physical keyboard or Lisp ring. */
static void tap_navigation_key(hal_ctx_t *ctx, ctrl_msg_t msg) {
    struct hal_surface_slot *slot = hal_priv_find_surface(ctx, msg.handle);
    if (!slot || !slot->mapped || !ctx->seat ||
        (atomic_load(&ctx->input_grab_flags) & HAL_GRAB_KEYBOARD) ||
        wlr_seat_keyboard_has_grab(ctx->seat)) return;
    struct wlr_surface *surface = slot->is_xwayland
        ? (slot->xsurface ? slot->xsurface->surface : NULL)
        : (slot->toplevel ? slot->toplevel->base->surface : NULL);
    if (!surface || surface != ctx->seat->keyboard_state.focused_surface) return;
    struct wlr_keyboard *kb = wlr_seat_get_keyboard(ctx->seat);
    if (!kb) return;
    /* Avoid releasing an actual key already held by a client. */
    struct hal_keyboard *device;
    wl_list_for_each(device, &ctx->keyboards, link) {
        if (device->delivery[msg.a] == KEY_CLIENT_DOWN) return;
    }
    struct wlr_keyboard_modifiers saved = kb->modifiers;
    struct wlr_keyboard_modifiers plain = { .locked = saved.locked, .group = saved.group };
    uint32_t now = (uint32_t)(monotonic_ns() / 1000000u);
    wlr_seat_keyboard_notify_modifiers(ctx->seat, &plain);
    wlr_seat_keyboard_notify_key(ctx->seat, now, msg.a, WL_KEYBOARD_KEY_STATE_PRESSED);
    wlr_seat_keyboard_notify_key(ctx->seat, now, msg.a, WL_KEYBOARD_KEY_STATE_RELEASED);
    wlr_seat_keyboard_notify_modifiers(ctx->seat, &saved);
}

void hal_priv_surface_command(hal_ctx_t *ctx, ctrl_msg_t msg) {
    switch (msg.kind) {
    case CTRL_SURFACE_CONFIGURE: {
        struct hal_surface_slot *slot = hal_priv_find_surface(ctx, msg.handle);
        if (!slot || !slot->mapped || (slot->is_xwayland && slot->xw_popup) || !msg.a || !msg.b || msg.a > INT32_MAX || msg.b > INT32_MAX) break;
        bool activated = (msg.c & 1u) != 0u;
        bool fullscreen = (msg.c & 2u) != 0u;
        bool maximized = (msg.c & 4u) != 0u;
        bool floating = (msg.c & 8u) != 0u;
        if (slot && !slot->is_xwayland && slot->toplevel && slot->toplevel->base->initialized) {
            wlr_xdg_toplevel_set_size(slot->toplevel, (int32_t)msg.a, (int32_t)msg.b);
            wlr_xdg_toplevel_set_fullscreen(slot->toplevel, fullscreen);
            wlr_xdg_toplevel_set_maximized(slot->toplevel, maximized);
            wlr_xdg_toplevel_set_tiled(slot->toplevel,
                (fullscreen || floating || maximized) ? 0u : (WLR_EDGE_TOP | WLR_EDGE_BOTTOM | WLR_EDGE_LEFT | WLR_EDGE_RIGHT));
            wlr_xdg_toplevel_set_activated(slot->toplevel, activated);
        } else if (slot->is_xwayland && slot->xsurface && msg.a <= UINT16_MAX && msg.b <= UINT16_MAX) {
            if (!slot->xsurface->override_redirect) {
                float s = ctx->xw_scale;
                slot->xw_has_size = true;
                slot->xw_w = (uint16_t)msg.a;
                slot->xw_h = (uint16_t)msg.b;
                int16_t cx = (int16_t)hal_scale_to_xw(slot->xw_has_pos ? slot->xw_x : 0, s);
                int16_t cy = (int16_t)hal_scale_to_xw(slot->xw_has_pos ? slot->xw_y : 0, s);
                uint16_t cw = (uint16_t)hal_scale_dim_to_xw(slot->xw_w, s);
                uint16_t ch = (uint16_t)hal_scale_dim_to_xw(slot->xw_h, s);
                wlr_xwayland_surface_configure(slot->xsurface, cx, cy, cw, ch);
            }
            /* X activation changes X input focus. A geometry transaction
             * for a background window must not redirect keyboard input. */
            wlr_xwayland_surface_set_fullscreen(slot->xsurface, fullscreen);
            wlr_xwayland_surface_set_maximized(slot->xsurface, maximized, maximized);
        }
        break;
    }
    case CTRL_TAP_NAVIGATION_KEY:
        tap_navigation_key(ctx, msg);
        break;
    case CTRL_SURFACE_FOCUS: {
        if (!msg.handle) {
            ctx->offered_xw_focus = HAL_HANDLE_NULL;
            wlr_seat_keyboard_notify_clear_focus(ctx->seat);
            break;
        }
        struct hal_surface_slot *slot = hal_priv_find_surface(ctx, msg.handle);
        if (!slot || !slot->mapped || (slot->is_xwayland && slot->xw_popup)) break;
        ctx->offered_xw_focus = HAL_HANDLE_NULL;
        if (!slot->is_xwayland && slot->toplevel) {
            wlr_xdg_toplevel_set_activated(slot->toplevel, true);
            enter_keyboard_focus(ctx, slot->toplevel->base->surface);
        } else if (slot->xsurface && slot->xsurface->surface) {
            struct wlr_xwayland_surface *xs = slot->xsurface;
            enum wlr_xwayland_icccm_input_model model = wlr_xwayland_surface_icccm_input_model(xs);
            if (model == WLR_ICCCM_INPUT_MODEL_NONE) {
                wlr_seat_keyboard_notify_clear_focus(ctx->seat);
            } else if (model == WLR_ICCCM_INPUT_MODEL_GLOBAL) {
                if (ctx->seat->keyboard_state.focused_surface != xs->surface) {
                    wlr_seat_keyboard_notify_clear_focus(ctx->seat);
                    ctx->offered_xw_focus = slot->handle;
                    wlr_xwayland_surface_offer_focus(xs);
                }
            } else {
                wlr_xwayland_surface_activate(xs, true);
                enter_keyboard_focus(ctx, xs->surface);
            }
        }
        break;
    }
    case CTRL_SURFACE_CLOSE: {
        struct hal_surface_slot *slot = hal_priv_find_surface(ctx, msg.handle);
        if (slot && !slot->is_xwayland && slot->toplevel) {
            wlr_xdg_toplevel_send_close(slot->toplevel);
        } else if (slot && slot->is_xwayland && !slot->xw_popup && slot->xsurface) {
            wlr_xwayland_surface_close(slot->xsurface);
        }
        break;
    }
    default:
        break;
    }
}
