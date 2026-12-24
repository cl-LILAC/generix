#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <wlr/backend.h>
#include <wlr/util/log.h>
#include <wlr/types/wlr_output.h>
#include <wlr/types/wlr_output_layout.h>
#include <wlr/types/wlr_output_management_v1.h>
#include <wlr/types/wlr_output_swapchain_manager.h>
#include <wlr/types/wlr_scene.h>
#include <wlr/xwayland.h>
#include "xdg-output-unstable-v1-protocol.h"
#include "xdg-output-unstable-v1-protocol.c"

/* --------------------------------------------------------------------------
 * Custom zxdg_output_manager_v1: sends logical coordinates to Wayland clients
 * and physical-scaled coordinates to XWayland when :xwayland-scaling :native.
 * -------------------------------------------------------------------------- */
struct hal_xdg_output_res {
    struct wl_list     link;
    hal_ctx_t         *ctx;
    struct wl_resource *resource;
    struct wlr_output *output;
};

static bool xdg_output_client_is_xwayland(hal_ctx_t *ctx, struct wl_client *client) {
    return ctx && ctx->xwayland && ctx->xwayland->server &&
           ctx->xwayland->server->client != NULL &&
           ctx->xwayland->server->client == client;
}

static void send_one_xdg_output(struct hal_xdg_output_res *item, bool send_meta) {
    hal_ctx_t *ctx = item->ctx;
    if (!item->output || !item->output->enabled) return;
    struct wlr_box box;
    wlr_output_layout_get_box(ctx->output_layout, item->output, &box);
    if (wlr_box_empty(&box)) return;

    struct wl_client *client = wl_resource_get_client(item->resource);
    float s = xdg_output_client_is_xwayland(ctx, client) ? ctx->xw_scale : 1.0f;
    int32_t lx = hal_scale_to_xw(box.x, s);
    int32_t ly = hal_scale_to_xw(box.y, s);
    int32_t lw = hal_scale_dim_to_xw(box.width, s);
    int32_t lh = hal_scale_dim_to_xw(box.height, s);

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

void hal_priv_send_xdg_outputs(hal_ctx_t *ctx) {
    if (!ctx) return;
    struct hal_xdg_output_res *item;
    wl_list_for_each(item, &ctx->xdg_outputs, link) {
        send_one_xdg_output(item, false);
    }
}

static void xdg_output_handle_destroy(struct wl_client *client, struct wl_resource *resource) {
    (void)client;
    wl_resource_destroy(resource);
}

static const struct zxdg_output_v1_interface xdg_output_impl = {
    .destroy = xdg_output_handle_destroy,
};

static void xdg_output_resource_destroy(struct wl_resource *resource) {
    struct hal_xdg_output_res *item = wl_resource_get_user_data(resource);
    if (!item) return;
    wl_list_remove(&item->link);
    free(item);
}

static void xdg_output_mgr_destroy(struct wl_client *client, struct wl_resource *resource) {
    (void)client;
    wl_resource_destroy(resource);
}

static void xdg_output_mgr_get_xdg_output(struct wl_client *client,
                                          struct wl_resource *resource,
                                          uint32_t id,
                                          struct wl_resource *output_resource) {
    hal_ctx_t *ctx = wl_resource_get_user_data(resource);
    struct wlr_output *out = wlr_output_from_resource(output_resource);
    struct wl_resource *res = wl_resource_create(client, &zxdg_output_v1_interface,
                                                 wl_resource_get_version(resource), id);
    if (!res) {
        wl_resource_post_no_memory(resource);
        return;
    }
    struct hal_xdg_output_res *item = calloc(1, sizeof(*item));
    if (!item) {
        wl_resource_destroy(res);
        wl_resource_post_no_memory(resource);
        return;
    }
    item->ctx = ctx;
    item->resource = res;
    item->output = out;
    wl_list_insert(&ctx->xdg_outputs, &item->link);
    wl_resource_set_implementation(res, &xdg_output_impl, item, xdg_output_resource_destroy);
    send_one_xdg_output(item, true);
}

static const struct zxdg_output_manager_v1_interface xdg_output_mgr_impl = {
    .destroy = xdg_output_mgr_destroy,
    .get_xdg_output = xdg_output_mgr_get_xdg_output,
};

static void bind_xdg_output_manager(struct wl_client *client, void *data,
                                    uint32_t version, uint32_t id) {
    struct wl_resource *res = wl_resource_create(client, &zxdg_output_manager_v1_interface,
                                                 version, id);
    if (!res) {
        wl_client_post_no_memory(client);
        return;
    }
    wl_resource_set_implementation(res, &xdg_output_mgr_impl, data, NULL);
}

void hal_priv_init_xdg_output(hal_ctx_t *ctx) {
    ctx->xdg_output_global = wl_global_create(ctx->wl_display,
                                              &zxdg_output_manager_v1_interface,
                                              3, ctx, bind_xdg_output_manager);
}

static void on_output_frame(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_output_slot *oslot = wl_container_of(listener, oslot, frame);
    hal_priv_render_output_slot(oslot);
}

/* Output positions can change even when a different output was hotplugged. */
static void publish_output_geometry(struct hal_output_slot *slot) {
    struct wlr_output *out = slot->wlr_output;
    struct wlr_box box;
    wlr_output_layout_get_box(slot->ctx->output_layout, out, &box);
    uint32_t scale = (uint32_t)(out->scale * 65536.0f);
    hal_event_t ev = { .target = slot->handle, .time_ns = monotonic_ns() };
    if (wlr_box_empty(&box) || !out->enabled) {
        if (!slot->announced) return;
        ev.kind = HAL_EV_OUTPUT_REMOVED;
        slot->announced = false;
    } else {
        if (slot->announced && wlr_box_equal(&box, &slot->logical_box) &&
            scale == slot->logical_scale && slot->mode_w == out->width &&
            slot->mode_h == out->height && slot->mode_refresh == out->refresh &&
            slot->last_transform == out->transform) return;
        slot->mode_w = out->width;
        slot->mode_h = out->height;
        slot->mode_refresh = out->refresh;
        slot->last_transform = out->transform;
        ev.kind = slot->announced ? HAL_EV_OUTPUT_CHANGED : HAL_EV_OUTPUT_ADDED;
        slot->announced = true;
        slot->logical_box = box;
        slot->logical_scale = scale;
        ev.u.output.x = box.x;
        ev.u.output.y = box.y;
        ev.u.output.width = box.width;
        ev.u.output.height = box.height;
        ev.u.output.refresh_mhz = out->refresh > 0 ? (uint32_t)out->refresh : slot->ctx->cfg.refresh_hz * 1000u;
        ev.u.output.scale_fp = scale;
    }
    hal_priv_ring_push_event(slot->ctx, &ev);
}

static void on_layout_change(struct wl_listener *listener, void *data) {
    (void)data;
    hal_ctx_t *ctx = wl_container_of(listener, ctx, layout_change);
    if (ctx->changing_outputs) return;
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        struct hal_output_slot *slot = &ctx->outputs[i];
        if (slot->in_use && slot->scene_output) publish_output_geometry(slot);
    }
    if (ctx->bg_rect) {
        struct wlr_box box;
        wlr_output_layout_get_box(ctx->output_layout, NULL, &box);
        wlr_scene_node_set_position(&ctx->bg_rect->node, box.x, box.y);
        wlr_scene_rect_set_size(ctx->bg_rect, box.width, box.height);
    }
    hal_priv_update_xw_scale(ctx);
}

static void update_output_manager_config(hal_ctx_t *ctx);

static void on_output_request_state(struct wl_listener *listener, void *data) {
    struct hal_output_slot *slot = wl_container_of(listener, slot, request_state);
    const struct wlr_output_event_request_state *event = data;
    if (wlr_output_commit_state(slot->wlr_output, event->state)) {
        publish_output_geometry(slot);
        update_output_manager_config(slot->ctx);
        hal_priv_update_xw_scale(slot->ctx);
    }
}

static struct wlr_output_configuration_v1 *current_configuration(hal_ctx_t *ctx) {
    struct wlr_output_configuration_v1 *config = wlr_output_configuration_v1_create();
    if (!config) return NULL;
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        if (!ctx->outputs[i].in_use || !ctx->outputs[i].wlr_output) continue;
        struct wlr_output *out = ctx->outputs[i].wlr_output;
        struct wlr_output_configuration_head_v1 *head =
            wlr_output_configuration_head_v1_create(config, out);
        if (!head) { wlr_output_configuration_v1_destroy(config); return NULL; }
        {
            struct wlr_box box;
            wlr_output_layout_get_box(ctx->output_layout, out, &box);
            head->state.enabled = out->enabled;
            head->state.x = box.x;
            head->state.y = box.y;
            head->state.scale = out->scale;
            head->state.transform = out->transform;
        }
    }
    return config;
}

static void update_output_manager_config(hal_ctx_t *ctx) {
    if (!ctx->output_mgr) return;
    struct wlr_output_configuration_v1 *config = current_configuration(ctx);
    if (config) wlr_output_manager_v1_set_configuration(ctx->output_mgr, config);
}

static bool position_heads(hal_ctx_t *ctx, struct wlr_output_configuration_v1 *config) {
    struct wlr_output_configuration_head_v1 *head;
    wl_list_for_each(head, &config->heads, link) {
        struct wlr_output *out = head->state.output;
        if (!head->state.enabled) {
            wlr_output_layout_remove(ctx->output_layout, out);
            continue;
        }
        bool attach = !wlr_output_layout_get(ctx->output_layout, out);
        struct wlr_output_layout_output *lo =
            wlr_output_layout_add(ctx->output_layout, out, head->state.x, head->state.y);
        if (!lo) return false;
        if (attach) {
            struct wlr_scene_output *scene = wlr_scene_get_scene_output(ctx->scene, out);
            wlr_scene_output_layout_add_output(ctx->scene_layout, lo, scene);
        }
    }
    return true;
}

/* Prepare scanout buffers for all heads together. A DRM modeset can require a
 * buffer of the new size in the very same commit that selects the mode. */
static bool submit_configuration(hal_ctx_t *ctx, struct wlr_output_configuration_v1 *config,
                                 bool test_only, bool *attempted) {
    size_t n = 0;
    struct wlr_backend_output_state *states = wlr_output_configuration_v1_build_state(config, &n);
    if (!states) return false;
    struct wlr_output_swapchain_manager manager;
    wlr_output_swapchain_manager_init(&manager, ctx->backend);
    bool ok = wlr_output_swapchain_manager_prepare(&manager, states, n);
    if (ok && !test_only) {
        for (size_t i = 0; i < n && ok; i++) {
            struct wlr_output *out = states[i].output;
            struct wlr_scene_output_state_options options = {
                .swapchain = wlr_output_swapchain_manager_get_swapchain(&manager, out),
            };
            if (options.swapchain) {
                struct wlr_scene_output *scene = wlr_scene_get_scene_output(ctx->scene, out);
                ok = scene && wlr_scene_output_build_state(scene, &states[i].base, &options);
            }
        }
        if (ok) {
            *attempted = true;
            ok = wlr_backend_commit(ctx->backend, states, n);
            if (ok) wlr_output_swapchain_manager_apply(&manager);
        }
    }
    wlr_output_swapchain_manager_finish(&manager);
    for (size_t i = 0; i < n; i++) wlr_output_state_finish(&states[i].base);
    free(states);
    return ok;
}

/* Suppress intermediate layout events while applying, including rollback on
 * backends which cannot commit atomically across independent devices. */
static bool configure_outputs(hal_ctx_t *ctx, struct wlr_output_configuration_v1 *config, bool test_only) {
    bool attempted = false;
    if (test_only) return submit_configuration(ctx, config, true, &attempted);
    struct wlr_output_configuration_v1 *saved = current_configuration(ctx);
    if (!saved) return false;
    ctx->changing_outputs = true;
    bool ok = submit_configuration(ctx, config, false, &attempted) && position_heads(ctx, config);
    if (!ok && attempted) {
        if (!submit_configuration(ctx, saved, false, &attempted) || !position_heads(ctx, saved))
            wlr_log(WLR_ERROR, "generix: backend could not restore previous display configuration");
    }
    ctx->changing_outputs = false;
    on_layout_change(&ctx->layout_change, NULL);
    wlr_output_configuration_v1_destroy(saved);
    return ok;
}

static void apply_output_mgr_config(hal_ctx_t *ctx, struct wlr_output_configuration_v1 *config, bool test_only) {
    bool ok = configure_outputs(ctx, config, test_only);
    if (ok) {
        wlr_output_configuration_v1_send_succeeded(config);
    } else {
        wlr_output_configuration_v1_send_failed(config);
    }
    wlr_output_configuration_v1_destroy(config);
    if (!test_only) update_output_manager_config(ctx);
}

static int apply_heads(hal_ctx_t *ctx, const hal_output_config_t *heads, uint32_t count) {
    uint32_t connected = 0, enabled = 0;
    for (unsigned i = 0; i < MAX_OUTPUTS; i++) connected += ctx->outputs[i].in_use;
    if (!heads || !count || count != connected) return -1;
    struct wlr_output_configuration_v1 *config = wlr_output_configuration_v1_create();
    if (!config) return -1;
    bool seen[MAX_OUTPUTS] = {false};
    int rc = -1;
    for (unsigned i = 0; i < count; i++) {
        const hal_output_config_t *c = &heads[i];
        unsigned idx = handle_index(c->id);
        if (idx >= MAX_OUTPUTS || seen[idx] || !ctx->outputs[idx].in_use ||
            ctx->outputs[idx].handle != c->id || c->enabled > 1) goto done;
        seen[idx] = true;
        struct wlr_output *out = ctx->outputs[idx].wlr_output;
        struct wlr_output_configuration_head_v1 *h = wlr_output_configuration_head_v1_create(config, out);
        if (!h) goto done;
        h->state.enabled = c->enabled;
        if (!c->enabled) continue;
        enabled++;
        if (!(c->scale >= 0.125f && c->scale <= 16.0f) || c->transform > 7 ||
            c->width <= 0 || c->height <= 0 || c->width > 32768 || c->height > 32768 ||
            c->refresh_mhz < 0 || c->x > INT32_MAX - 262144 || c->y > INT32_MAX - 262144) goto done;
        h->state.x = c->x;
        h->state.y = c->y;
        h->state.scale = c->scale;
        h->state.transform = c->transform;
        h->state.mode = NULL;
        struct wlr_output_mode *mode;
        wl_list_for_each(mode, &out->modes, link) {
            if (mode->width == c->width && mode->height == c->height && mode->refresh == c->refresh_mhz) {
                h->state.mode = mode;
                break;
            }
        }
        if (!h->state.mode) {
            h->state.custom_mode.width = c->width;
            h->state.custom_mode.height = c->height;
            h->state.custom_mode.refresh = c->refresh_mhz;
        }
    }
    if (enabled && configure_outputs(ctx, config, false)) rc = 0;
done:
    wlr_output_configuration_v1_destroy(config);
    update_output_manager_config(ctx);
    return rc;
}

static int probe_output(hal_ctx_t *ctx, struct output_request *r) {
    if (r->index >= MAX_OUTPUTS || !ctx->outputs[r->index].in_use) return -1;
    struct hal_output_slot *slot = &ctx->outputs[r->index];
    struct wlr_output *out = slot->wlr_output;
    hal_output_info_t *info = r->info;
    struct wlr_box box = slot->logical_box;
    if (out->enabled) wlr_output_layout_get_box(ctx->output_layout, out, &box);
    info->config = (hal_output_config_t){slot->handle, box.x, box.y,
                                         out->enabled ? out->width : slot->mode_w,
                                         out->enabled ? out->height : slot->mode_h,
                                         out->enabled ? out->refresh : slot->mode_refresh, out->scale, out->transform, out->enabled};
    snprintf(info->name, sizeof(info->name), "%s", out->name ? out->name : "");
    snprintf(info->make, sizeof(info->make), "%s", out->make ? out->make : "");
    snprintf(info->model, sizeof(info->model), "%s", out->model ? out->model : "");
    snprintf(info->serial, sizeof(info->serial), "%s", out->serial ? out->serial : "");
    unsigned n = 0;
    struct wlr_output_mode *m;
    wl_list_for_each(m, &out->modes, link) {
        if (n < r->count) r->modes[n] = (hal_output_mode_t){m->width, m->height, m->refresh, m->preferred};
        n++;
    }
    if (!n && info->config.width > 0) {
        if (r->count) r->modes[0] = (hal_output_mode_t){info->config.width, info->config.height, info->config.refresh_mhz, 1};
        n++;
    }
    return (int)n;
}

static void on_output_mgr_apply(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, output_mgr_apply);
    apply_output_mgr_config(ctx, data, false);
}

static void on_output_mgr_test(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, output_mgr_test);
    apply_output_mgr_config(ctx, data, true);
}

static void on_output_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_output_slot *oslot = wl_container_of(listener, oslot, destroy);
    hal_ctx_t *ctx = oslot->ctx;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_OUTPUT_REMOVED;
    ev.time_ns = monotonic_ns();
    ev.target = oslot->handle;
    /* Unplugging an already disabled connector still changes the probe set. */
    hal_priv_ring_push_event(ctx, &ev);
    oslot->announced = false;
    wl_list_remove(&oslot->frame.link);
    wl_list_remove(&oslot->request_state.link);
    wl_list_remove(&oslot->destroy.link);
    oslot->in_use = false;
    struct hal_xdg_output_res *xitem;
    wl_list_for_each(xitem, &ctx->xdg_outputs, link) {
        if (xitem->output == oslot->wlr_output) xitem->output = NULL;
    }
    oslot->wlr_output = NULL;
    update_output_manager_config(ctx);
    hal_priv_update_xw_scale(ctx);
}

void hal_priv_on_new_output(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, new_output);
    struct wlr_output *wlr_output = data;

    if (!wlr_output_init_render(wlr_output, ctx->allocator, ctx->renderer)) {
        return;
    }

    struct wlr_output_state state;
    wlr_output_state_init(&state);
    wlr_output_state_set_enabled(&state, true);
    struct wlr_output_mode *mode = wlr_output_preferred_mode(wlr_output);
    if (mode != NULL) {
        wlr_output_state_set_mode(&state, mode);
    } else if (ctx->cfg.init_width > 0 && ctx->cfg.init_height > 0) {
        /* Wayland/nested outputs reject non-zero refresh in custom_mode; use 0 there. */
        int32_t refresh_mhz = ctx->cfg.headless_p
            ? (int32_t)((ctx->cfg.refresh_hz ? ctx->cfg.refresh_hz : 60u) * 1000u)
            : 0;
        wlr_output_state_set_custom_mode(&state,
                                         (int32_t)ctx->cfg.init_width,
                                         (int32_t)ctx->cfg.init_height,
                                         refresh_mhz);
    }
    if (!wlr_output_commit_state(wlr_output, &state)) {
        /* Fallback: enable output with backend-chosen default mode */
        wlr_output_state_finish(&state);
        wlr_output_state_init(&state);
        wlr_output_state_set_enabled(&state, true);
        if (!wlr_output_commit_state(wlr_output, &state)) {
            wlr_log(WLR_ERROR, "generix: failed to commit initial output state for %s",
                    wlr_output->name ? wlr_output->name : "(unnamed)");
            wlr_output_state_finish(&state);
            return;
        }
    }
    wlr_output_state_finish(&state);
    if (wlr_output->width <= 0 || wlr_output->height <= 0) {
        wlr_log(WLR_ERROR, "generix: output %s has non-positive dimensions (%dx%d), skipping",
                wlr_output->name ? wlr_output->name : "(unnamed)",
                wlr_output->width, wlr_output->height);
        return;
    }
    wlr_output_schedule_frame(wlr_output);

    struct hal_output_slot *oslot = NULL;
    uint32_t slot_idx = 0;
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        if (!ctx->outputs[i].in_use) {
            oslot = &ctx->outputs[i];
            slot_idx = i;
            break;
        }
    }
    if (!oslot) return;

    oslot->in_use = true;
    oslot->gen++;
    oslot->handle = make_handle(oslot->gen, slot_idx);
    oslot->ctx = ctx;
    oslot->wlr_output = wlr_output;
    oslot->frame_seq = 0;
    oslot->scene_output = NULL;
    oslot->announced = false;

    struct wlr_output_layout_output *l_out = wlr_output_layout_add_auto(ctx->output_layout, wlr_output);
    oslot->scene_output = l_out ? wlr_scene_output_create(ctx->scene, wlr_output) : NULL;
    if (!oslot->scene_output) {
        oslot->in_use = false;
        oslot->wlr_output = NULL;
        if (l_out) wlr_output_layout_remove(ctx->output_layout, wlr_output);
        return;
    }
    wlr_scene_output_layout_add_output(ctx->scene_layout, l_out, oslot->scene_output);

    oslot->frame.notify = on_output_frame;
    wl_signal_add(&wlr_output->events.frame, &oslot->frame);
    oslot->request_state.notify = on_output_request_state;
    wl_signal_add(&wlr_output->events.request_state, &oslot->request_state);
    oslot->destroy.notify = on_output_destroy;
    wl_signal_add(&wlr_output->events.destroy, &oslot->destroy);

    publish_output_geometry(oslot);
    update_output_manager_config(ctx);
    hal_priv_update_xw_scale(ctx);
}

static int handle_output_power(hal_ctx_t *ctx, struct output_request *r) {
    bool set_p = (r->power_op == 1);
    bool want_on = (r->power_on != 0);
    int matched = 0;
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        struct hal_output_slot *slot = &ctx->outputs[i];
        if (!slot->in_use || !slot->wlr_output) continue;
        if (r->target_id != HAL_HANDLE_NULL && slot->handle != r->target_id) continue;
        if (!set_p) {
            return slot->wlr_output->enabled ? 1 : 0;
        }
        matched++;
        if (slot->wlr_output->enabled != want_on) {
            struct wlr_output_state st;
            wlr_output_state_init(&st);
            wlr_output_state_set_enabled(&st, want_on);
            wlr_output_commit_state(slot->wlr_output, &st);
            wlr_output_state_finish(&st);
            if (want_on) wlr_output_schedule_frame(slot->wlr_output);
        }
    }
    return set_p ? (matched > 0 ? 0 : -1) : -1;
}

void hal_priv_service_output_request(hal_ctx_t *ctx) {
    pthread_mutex_lock(&ctx->init_lock);
    struct output_request *r = ctx->output_request;
    if (r) {
        if (r->power_op != 0) r->result = handle_output_power(ctx, r);
        else r->result = r->info ? probe_output(ctx, r) : apply_heads(ctx, r->heads, r->count);
        ctx->output_request = NULL;
        pthread_cond_broadcast(&ctx->init_cond);
    }
    pthread_mutex_unlock(&ctx->init_lock);
}

void hal_priv_init_output_manager(hal_ctx_t *ctx) {
    ctx->layout_change.notify = on_layout_change;
    wl_signal_add(&ctx->output_layout->events.change, &ctx->layout_change);
    ctx->output_mgr = wlr_output_manager_v1_create(ctx->wl_display);
    ctx->output_mgr_apply.notify = on_output_mgr_apply;
    wl_signal_add(&ctx->output_mgr->events.apply, &ctx->output_mgr_apply);
    ctx->output_mgr_test.notify = on_output_mgr_test;
    wl_signal_add(&ctx->output_mgr->events.test, &ctx->output_mgr_test);
}

static int request_outputs(hal_ctx_t *ctx, struct output_request *r) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->init_lock);
    while (ctx->outputs_online && ctx->output_request)
        pthread_cond_wait(&ctx->init_cond, &ctx->init_lock);
    if (ctx->outputs_online) {
        ctx->output_request = r;
        uint64_t one = 1;
        ssize_t rc;
        do { rc = write(ctx->ctrl_fd, &one, sizeof(one)); } while (rc < 0 && errno == EINTR);
        if (rc < 0 && errno != EAGAIN) {
            ctx->output_request = NULL;
            pthread_cond_broadcast(&ctx->init_cond);
        }
        while (ctx->output_request == r)
            pthread_cond_wait(&ctx->init_cond, &ctx->init_lock);
    }
    pthread_mutex_unlock(&ctx->init_lock);
    return r->result;
}

int hal_apply_output_config(hal_ctx_t *ctx, const hal_output_config_t *heads, uint32_t count) {
    struct output_request r = {.heads = heads, .count = count, .result = -1};
    return request_outputs(ctx, &r);
}

int hal_probe_output(hal_ctx_t *ctx, uint32_t slot, hal_output_info_t *info,
                     hal_output_mode_t *modes, uint32_t capacity) {
    if (!info || (!modes && capacity)) return -1;
    struct output_request r = {.index = slot, .info = info, .modes = modes, .count = capacity, .result = -1};
    return request_outputs(ctx, &r);
}

int hal_set_output_power(hal_ctx_t *ctx, hal_handle_t output_id, int on) {
    struct output_request r = {.target_id = output_id, .power_op = 1, .power_on = on ? 1 : 0, .result = -1};
    return request_outputs(ctx, &r);
}

int hal_get_output_power(hal_ctx_t *ctx, hal_handle_t output_id) {
    struct output_request r = {.target_id = output_id, .power_op = 2, .result = -1};
    return request_outputs(ctx, &r);
}
