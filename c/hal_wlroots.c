#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"

#include <dirent.h>
#include <errno.h>
#include <fenv.h>
#include "hal_poll.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <unistd.h>

#include <wlr/backend.h>
#include <wlr/backend/headless.h>
#include <wlr/interfaces/wlr_keyboard.h>
#include <wlr/backend/session.h>
#include <wlr/render/allocator.h>
#include <wlr/render/wlr_renderer.h>
#include <wlr/types/wlr_compositor.h>
#include <wlr/types/wlr_cursor.h>
#include <wlr/types/wlr_data_device.h>
#include <wlr/types/wlr_fractional_scale_v1.h>
#include <wlr/types/wlr_idle_inhibit_v1.h>
#include <wlr/types/wlr_idle_notify_v1.h>
#include <wlr/types/wlr_output_management_v1.h>
#include <wlr/types/wlr_output_layout.h>
#include <wlr/types/wlr_pointer_gestures_v1.h>
#include <wlr/types/wlr_primary_selection_v1.h>
#include <wlr/types/wlr_scene.h>
#include <wlr/types/wlr_screencopy_v1.h>
#include <wlr/types/wlr_session_lock_v1.h>
#include <wlr/types/wlr_subcompositor.h>
#include <wlr/types/wlr_viewporter.h>
#include <wlr/types/wlr_xcursor_manager.h>
#include <wlr/types/wlr_xdg_activation_v1.h>
#include <wlr/util/log.h>
#include <wlr/xwayland.h>

static void notify_lisp(hal_ctx_t *ctx) {
    uint64_t one = 1;
    ssize_t r;
    do { r = write(ctx->wake_fd, &one, sizeof(one)); } while (r < 0 && errno == EINTR);
}

static void drain_wake_fd(hal_ctx_t *ctx) {
    uint64_t val = 0;
    ssize_t n;
    do { n = read(ctx->wake_fd, &val, sizeof(val)); } while (n < 0 && errno == EINTR);
    (void)n;
}

void hal_wake(hal_ctx_t *ctx) {
    if (ctx) notify_lisp(ctx);
}

void hal_priv_ring_push_string(hal_event_ring_t *ring, const char *s,
                              uint32_t *out_off, uint32_t *out_len) {
    if (!ring || !out_off || !out_len) return;
    if (!s || s[0] == '\0') {
        *out_off = 0;
        *out_len = 0;
        return;
    }
    /* Bound scan and reserve space for NUL; wrap cleanly without uint32 overflow. */
    size_t max_len = HAL_STRING_ARENA_SIZE - 1u;
    size_t len = strnlen(s, max_len);
    if (len == max_len && (((unsigned char)s[len]) & 0xC0u) == 0x80u) {
        /* Avoid splitting a multi-byte UTF-8 sequence on truncation. */
        while (len > 0 && (((unsigned char)s[len - 1u]) & 0xC0u) == 0x80u) len--;
        if (len > 0) len--;
    }
    uint32_t pos = atomic_load_explicit(&ring->str_write_pos, memory_order_relaxed);
    uint32_t need = (uint32_t)len + 1u;
    if (pos >= HAL_STRING_ARENA_SIZE || need > HAL_STRING_ARENA_SIZE - pos) {
        pos = 0;
    }
    memcpy(&ring->strings[pos], s, len);
    ring->strings[pos + len] = '\0';
    uint32_t next_pos = pos + need;
    if (next_pos >= HAL_STRING_ARENA_SIZE) next_pos = 0;
    atomic_store_explicit(&ring->str_write_pos, next_pos, memory_order_release);
    *out_off = pos;
    *out_len = (uint32_t)len;
}

bool hal_priv_ring_push_event(hal_ctx_t *ctx, const hal_event_t *ev) {
    hal_event_ring_t *ring = &ctx->ring;
    uint32_t w = atomic_load_explicit(&ring->write_idx, memory_order_relaxed);
    uint32_t r = atomic_load_explicit(&ring->read_idx, memory_order_acquire);
    if ((w - r) >= HAL_EVENT_RING_CAPACITY) {
        atomic_fetch_add_explicit(&ring->dropped_events, 1, memory_order_relaxed);
        return false;
    }
    ring->events[w & HAL_EVENT_RING_MASK] = *ev;
    atomic_store_explicit(&ring->write_idx, w + 1u, memory_order_release);
    notify_lisp(ctx);
    return true;
}

void hal_priv_signal_ctrl(hal_ctx_t *ctx) {
    uint64_t one = 1;
    ssize_t r;
    do { r = write(ctx->ctrl_fd, &one, sizeof(one)); } while (r < 0 && errno == EINTR);
    (void)r;
}

bool hal_priv_push_ctrl(hal_ctx_t *ctx, ctrl_msg_t msg) {
    /* Coalesce high-frequency texture refresh and frame commit notifications onto
     * atomic flags so they can never exhaust ctrl_q and drop critical commands. */
    if (msg.kind == CTRL_TEXTURE_REFRESH || msg.kind == CTRL_TEXTURE_DESTROY) {
        atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
        hal_priv_signal_ctrl(ctx);
        return true;
    }
    if (msg.kind == CTRL_FRAME_COMMIT) {
        atomic_store_explicit(&ctx->frame_commit_pending, true, memory_order_release);
        hal_priv_signal_ctrl(ctx);
        return true;
    }
    pthread_mutex_lock(&ctx->ctrl_lock);
    uint32_t next = (ctx->ctrl_head + 1u) % MAX_CTRL_Q;
    bool queued = next != ctx->ctrl_tail;
    if (queued) {
        ctx->ctrl_q[ctx->ctrl_head] = msg;
        ctx->ctrl_head = next;
    }
    pthread_mutex_unlock(&ctx->ctrl_lock);
    hal_priv_signal_ctrl(ctx);
    return queued;
}

struct hal_surface_slot *hal_priv_find_surface(hal_ctx_t *ctx, hal_handle_t h) {
    uint32_t idx = handle_index(h);
    if (idx >= MAX_SURFACES) return NULL;
    struct hal_surface_slot *slot = &ctx->surfaces[idx];
    if (!slot->in_use || slot->gen != handle_gen(h)) return NULL;
    return slot;
}

/* --------------------------------------------------------------------------
 * Control queue dispatch on the Wayland event loop
 * -------------------------------------------------------------------------- */
static int on_ctrl_readable(int fd, uint32_t mask, void *data) {
    (void)mask;
    hal_ctx_t *ctx = data;
    uint64_t val = 0;
    ssize_t n = read(fd, &val, sizeof(val));
    (void)n;
    if (!atomic_load(&ctx->running)) {
        wl_display_terminate(ctx->wl_display);
        return 0;
    }

    if (atomic_exchange(&ctx->tap_update_pending, false)) hal_priv_update_touchpads(ctx);
    if (atomic_exchange(&ctx->kb_repeat_update_pending, false)) hal_priv_update_keyboard_repeat(ctx);
    if (atomic_exchange(&ctx->xw_scale_update_pending, false)) hal_priv_update_xw_scale(ctx);
    hal_priv_service_output_request(ctx);
    hal_priv_shader_service(ctx);

    for (;;) {
        ctrl_msg_t msg = {0};
        bool have = false;
        pthread_mutex_lock(&ctx->ctrl_lock);
        if (ctx->ctrl_tail != ctx->ctrl_head) {
            msg = ctx->ctrl_q[ctx->ctrl_tail];
            ctx->ctrl_tail = (ctx->ctrl_tail + 1u) % MAX_CTRL_Q;
            have = true;
        }
        pthread_mutex_unlock(&ctx->ctrl_lock);
        if (!have) break;

        switch (msg.kind) {
        case CTRL_SURFACE_CONFIGURE:
        case CTRL_TAP_NAVIGATION_KEY:
        case CTRL_SURFACE_FOCUS:
        case CTRL_SURFACE_CLOSE:
            hal_priv_surface_command(ctx, msg);
            break;
        case CTRL_TEXTURE_REFRESH:
        case CTRL_TEXTURE_DESTROY:
        case CTRL_FRAME_COMMIT:
        case CTRL_CAPTURE_REQUEST:
            hal_priv_scene_command(ctx, msg);
            break;
        case CTRL_INJECT_POINTER_MOTION:
        case CTRL_INJECT_POINTER_BUTTON:
        case CTRL_INJECT_SWIPE:
        case CTRL_INJECT_KEY:
        case CTRL_CLIPBOARD_SET:
        case CTRL_CLIPBOARD_SET_DATA:
        case CTRL_CURSOR_SHAPE:
        case CTRL_SET_XKB_OPTIONS:
            hal_priv_input_command(ctx, msg);
            break;
        default:
            break;
        }
    }

    bool do_commit = atomic_exchange_explicit(&ctx->frame_commit_pending, false, memory_order_acq_rel);
    bool do_tex = atomic_exchange_explicit(&ctx->tex_refresh_pending, false, memory_order_acq_rel);
    if (do_commit) {
        hal_priv_handle_frame_commit(ctx);
    } else if (do_tex) {
        hal_priv_refresh_textures(ctx);
    }
    return 0;
}

/* --------------------------------------------------------------------------
 * Tier 0 wlroots Main Thread
 * -------------------------------------------------------------------------- */
static void signal_init(hal_ctx_t *ctx, int rc) {
    pthread_mutex_lock(&ctx->init_lock);
    ctx->init_rc = rc;
    ctx->init_done = true;
    pthread_cond_broadcast(&ctx->init_cond);
    pthread_mutex_unlock(&ctx->init_lock);
}

static bool detect_live_wayland_display(char *out, size_t cap) {
    const char *runtime_dir = getenv("XDG_RUNTIME_DIR");
    if (!runtime_dir || runtime_dir[0] == '\0' || !out || cap == 0) {
        return false;
    }
    DIR *dir = opendir(runtime_dir);
    if (!dir) return false;

    char best[64] = {0};
    struct dirent *de;
    while ((de = readdir(dir)) != NULL) {
        const char *name = de->d_name;
        if (strncmp(name, "wayland-", 8) != 0) continue;
        size_t nlen = strlen(name);
        if (nlen >= 5 && strcmp(name + nlen - 5, ".lock") == 0) continue;
        if (nlen >= sizeof(best)) continue;

        struct sockaddr_un addr;
        memset(&addr, 0, sizeof(addr));
        addr.sun_family = AF_UNIX;
        int plen = snprintf(addr.sun_path, sizeof(addr.sun_path), "%s/%s", runtime_dir, name);
        if (plen <= 0 || (size_t)plen >= sizeof(addr.sun_path)) continue;

        int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
        if (fd < 0) continue;
        int rc = connect(fd, (struct sockaddr *)&addr, sizeof(addr));
        close(fd);
        if (rc == 0) {
            if (best[0] == '\0' || strcmp(name, best) < 0) {
                snprintf(best, sizeof(best), "%s", name);
            }
        }
    }
    closedir(dir);

    if (best[0] == '\0') return false;
    snprintf(out, cap, "%s", best);
    return true;
}

static void *wlr_thread_main(void *arg) {
    hal_ctx_t *ctx = arg;
    /* SBCL enables FP exception traps (FE_DIVBYZERO / FE_INVALID / FE_OVERFLOW) in MXCSR,
     * which pthread_create inherits. Reset Tier 0 (wlroots + Mesa/Gallium + Pixman) to
     * standard IEEE-754 C semantics (all FP traps masked) before spawning any GPU threads! */
    fesetenv(FE_DFL_ENV);
    const char *wlr_dbg = getenv("GENERIX_WLR_DEBUG");
    wlr_log_init((wlr_dbg && strcmp(wlr_dbg, "1") == 0) ? WLR_DEBUG : WLR_ERROR, NULL);

    ctx->wl_display = wl_display_create();
    if (!ctx->wl_display) {
        signal_init(ctx, -1);
        return NULL;
    }
    ctx->wl_event_loop = wl_display_get_event_loop(ctx->wl_display);

    if (ctx->cfg.headless_p) {
        ctx->backend = wlr_headless_backend_create(ctx->wl_event_loop);
    } else {
        if (ctx->cfg.nested_p) {
            const char *wld = getenv("WAYLAND_DISPLAY");
            const char *x11 = getenv("DISPLAY");
            const char *wb  = getenv("WLR_BACKENDS");
            bool have_host = (wld && wld[0] != '\0') ||
                             (x11 && x11[0] != '\0') ||
                             (wb  && wb[0]  != '\0');
            if (!have_host) {
                char detected[64];
                if (detect_live_wayland_display(detected, sizeof(detected))) {
                    fprintf(stderr, "generix: WAYLAND_DISPLAY unset; auto-detected nested host socket '%s'\n",
                            detected);
                    setenv("WAYLAND_DISPLAY", detected, 0);
                    have_host = true;
                }
            }
            if (!have_host) {
                fprintf(stderr, "generix: nested mode requires WAYLAND_DISPLAY or DISPLAY; refusing to fall back to bare DRM/KMS\n");
                wl_display_destroy(ctx->wl_display);
                signal_init(ctx, -2);
                return NULL;
            }
        }
        ctx->backend = wlr_backend_autocreate(ctx->wl_event_loop, &ctx->wlr_session);
    }
    if (!ctx->backend) {
        wl_display_destroy(ctx->wl_display);
        signal_init(ctx, -2);
        return NULL;
    }
    wl_list_init(&ctx->keyboards);
    if (ctx->wlr_session) {
        ctx->session_active.notify = hal_priv_on_session_active;
        wl_signal_add(&ctx->wlr_session->events.active, &ctx->session_active);
    }

    ctx->renderer = wlr_renderer_autocreate(ctx->backend);
    if (!ctx->renderer) {
        if (ctx->wlr_session) wl_list_remove(&ctx->session_active.link);
        wlr_backend_destroy(ctx->backend);
        if (ctx->wlr_session) {
            wlr_session_destroy(ctx->wlr_session);
            ctx->wlr_session = NULL;
        }
        wl_display_destroy(ctx->wl_display);
        signal_init(ctx, -3);
        return NULL;
    }
    wlr_renderer_init_wl_display(ctx->renderer, ctx->wl_display);

    ctx->allocator = wlr_allocator_autocreate(ctx->backend, ctx->renderer);
    if (!ctx->allocator) {
        if (ctx->wlr_session) wl_list_remove(&ctx->session_active.link);
        wlr_renderer_destroy(ctx->renderer);
        wlr_backend_destroy(ctx->backend);
        if (ctx->wlr_session) {
            wlr_session_destroy(ctx->wlr_session);
            ctx->wlr_session = NULL;
        }
        wl_display_destroy(ctx->wl_display);
        signal_init(ctx, -4);
        return NULL;
    }

    hal_priv_shader_init(ctx);

    ctx->compositor = wlr_compositor_create(ctx->wl_display, 6, ctx->renderer);
    wlr_subcompositor_create(ctx->wl_display);
    wlr_data_device_manager_create(ctx->wl_display);
    wlr_primary_selection_v1_device_manager_create(ctx->wl_display);
    wlr_viewporter_create(ctx->wl_display);
    wlr_fractional_scale_manager_v1_create(ctx->wl_display, 1);
    wlr_screencopy_manager_v1_create(ctx->wl_display);
    ctx->idle_notifier = wlr_idle_notifier_v1_create(ctx->wl_display);
    ctx->idle_inhibit_mgr = wlr_idle_inhibit_v1_create(ctx->wl_display);
    ctx->pointer_gestures = wlr_pointer_gestures_v1_create(ctx->wl_display);
    ctx->session_lock_mgr = wlr_session_lock_manager_v1_create(ctx->wl_display);
    ctx->xdg_activation = wlr_xdg_activation_v1_create(ctx->wl_display);
    ctx->xdg_activation_request.notify = hal_priv_on_xdg_activation_request;
    wl_signal_add(&ctx->xdg_activation->events.request_activate, &ctx->xdg_activation_request);

    ctx->output_layout = wlr_output_layout_create(ctx->wl_display);
    hal_priv_init_xdg_output(ctx);
    ctx->scene = wlr_scene_create();
    ctx->scene_layout = wlr_scene_attach_output_layout(ctx->scene, ctx->output_layout);
    hal_priv_init_output_manager(ctx);

    float init_bg[4] = {0.08f, 0.09f, 0.12f, 1.0f};
    ctx->bg_rect = wlr_scene_rect_create(&ctx->scene->tree,
                                         (int)ctx->cfg.init_width,
                                         (int)ctx->cfg.init_height,
                                         init_bg);
    ctx->layer_windows = wlr_scene_tree_create(&ctx->scene->tree);
    ctx->layer_xw_popups = wlr_scene_tree_create(&ctx->scene->tree);

    hal_priv_init_xdg_shell(ctx);

    hal_priv_init_seat(ctx);

    /* The headless backend has no physical keyboard. Give the injected
     * input seat a keymap and keyboard focus so a regular Wayland client
     * can receive the selection through wl_data_device. */
    struct wlr_keyboard headless_keyboard;
    if (ctx->cfg.headless_p) {
        static const struct wlr_keyboard_impl impl = { .name = "generix-headless" };
        wlr_keyboard_init(&headless_keyboard, &impl, "Generix headless keyboard");
        wl_signal_emit_mutable(&ctx->backend->events.new_input, &headless_keyboard.base);
    }

    ctx->new_output.notify = hal_priv_on_new_output;
    wl_signal_add(&ctx->backend->events.new_output, &ctx->new_output);

    const char *socket = wl_display_add_socket_auto(ctx->wl_display);
    if (!socket) {
        ctx->init_rc = -5;
        goto cleanup_partial;
    }
    snprintf(ctx->display_name, sizeof(ctx->display_name), "%s", socket);

    hal_priv_init_xwayland(ctx);

    if (!wlr_backend_start(ctx->backend)) {
        ctx->init_rc = -6;
        goto cleanup_partial;
    }

    if (ctx->cfg.headless_p) {
        const char *requested = getenv("GENERIX_HEADLESS_OUTPUTS");
        long count = requested ? strtol(requested, NULL, 10) : 1;
        for (long i = 0; i < (count > 0 && count <= MAX_OUTPUTS ? count : 1); i++)
            wlr_headless_add_output(ctx->backend, ctx->cfg.init_width, ctx->cfg.init_height);
        ctx->headless_timer = wl_event_loop_add_timer(ctx->wl_event_loop, hal_priv_on_headless_timer, ctx);
        wl_event_source_timer_update(ctx->headless_timer, 16);
    }

    ctx->ctrl_source = wl_event_loop_add_fd(ctx->wl_event_loop, ctx->ctrl_fd,
                                            WL_EVENT_READABLE, on_ctrl_readable, ctx);

    if (!ctx->ctrl_source) {
        ctx->init_rc = -1;
        goto cleanup_partial;
    }
    pthread_mutex_lock(&ctx->init_lock);
    ctx->outputs_online = true;
    pthread_mutex_unlock(&ctx->init_lock);
    pthread_mutex_lock(&ctx->shader_lock);
    ctx->shader_online = true;
    pthread_mutex_unlock(&ctx->shader_lock);
    signal_init(ctx, 0);
    wl_display_run(ctx->wl_display);
    goto cleanup_full;

cleanup_partial:
    signal_init(ctx, ctx->init_rc);

cleanup_full:
    pthread_mutex_lock(&ctx->shader_lock);
    ctx->shader_online = false;
    ctx->shader_req = NULL;
    pthread_cond_broadcast(&ctx->shader_cond);
    pthread_mutex_unlock(&ctx->shader_lock);
    pthread_mutex_lock(&ctx->init_lock);
    ctx->outputs_online = false;
    ctx->output_request = NULL;
    pthread_cond_broadcast(&ctx->init_cond);
    pthread_mutex_unlock(&ctx->init_lock);
    hal_priv_stop_watching_clip(ctx);
    hal_priv_cancel_clip_writes(ctx);
    if (ctx->headless_timer) wl_event_source_remove(ctx->headless_timer);
    if (ctx->ctrl_source) wl_event_source_remove(ctx->ctrl_source);

    wl_list_remove(&ctx->request_set_selection.link);
    wl_list_remove(&ctx->request_set_primary_selection.link);
    wl_list_remove(&ctx->request_set_cursor.link);
    wl_list_remove(&ctx->request_set_cursor_shape.link);
    wl_list_remove(&ctx->xdg_activation_request.link);
    wl_list_remove(&ctx->output_mgr_apply.link);
    wl_list_remove(&ctx->output_mgr_test.link);
    if (ctx->xwayland) {
        wl_list_remove(&ctx->xw_ready.link);
        wl_list_remove(&ctx->xw_new_surface.link);
        wlr_xwayland_destroy(ctx->xwayland);
        ctx->xwayland = NULL;
    }
    if (ctx->wlr_session) {
        wl_list_remove(&ctx->session_active.link);
    }
    wl_list_remove(&ctx->new_output.link);
    wl_list_remove(&ctx->new_xdg_toplevel.link);
    wl_list_remove(&ctx->new_xdg_popup.link);
    wl_list_remove(&ctx->new_toplevel_decoration.link);
    wl_list_remove(&ctx->new_input.link);
    wl_list_remove(&ctx->cursor_motion.link);
    wl_list_remove(&ctx->cursor_motion_absolute.link);
    wl_list_remove(&ctx->cursor_button.link);
    wl_list_remove(&ctx->cursor_axis.link);

    wl_display_destroy_clients(ctx->wl_display);
    if (ctx->cfg.headless_p) wlr_keyboard_finish(&headless_keyboard);
    if (ctx->xdg_output_global) {
        wl_global_destroy(ctx->xdg_output_global);
        ctx->xdg_output_global = NULL;
    }
    hal_priv_drop_scene_buffers(ctx);
    hal_priv_shader_cleanup(ctx);
    wlr_xcursor_manager_destroy(ctx->cursor_mgr);
    wlr_cursor_destroy(ctx->cursor);
    wl_list_remove(&ctx->layout_change.link);
    wlr_scene_node_destroy(&ctx->scene->tree.node);
    wlr_allocator_destroy(ctx->allocator);
    wlr_renderer_destroy(ctx->renderer);
    wlr_backend_destroy(ctx->backend);
    if (ctx->wlr_session) {
        wlr_session_destroy(ctx->wlr_session);
        ctx->wlr_session = NULL;
    }
    wl_display_destroy(ctx->wl_display);
    return NULL;
}

/* --------------------------------------------------------------------------
 * Public C11 HAL ABI Entrypoints (matching c/hal.h)
 * -------------------------------------------------------------------------- */
uint32_t hal_abi_check(uint32_t *out_event_size,
                       uint32_t *out_op_size,
                       uint32_t *out_ring_off_write,
                       uint32_t *out_ring_off_read,
                       uint32_t *out_ring_off_events,
                       uint32_t *out_ring_off_strings,
                       uint32_t *out_swap_off_active,
                       uint32_t *out_swap_off_buf0,
                       uint32_t *out_swap_buf_stride,
                       uint32_t *out_fbuf_off_ops) {
    if (out_event_size)       *out_event_size       = (uint32_t)sizeof(hal_event_t);
    if (out_op_size)          *out_op_size          = (uint32_t)sizeof(hal_draw_op_t);
    if (out_ring_off_write)   *out_ring_off_write   = (uint32_t)offsetof(hal_event_ring_t, write_idx);
    if (out_ring_off_read)    *out_ring_off_read    = (uint32_t)offsetof(hal_event_ring_t, read_idx);
    if (out_ring_off_events)  *out_ring_off_events  = (uint32_t)offsetof(hal_event_ring_t, events);
    if (out_ring_off_strings) *out_ring_off_strings = (uint32_t)offsetof(hal_event_ring_t, strings);
    if (out_swap_off_active)  *out_swap_off_active  = (uint32_t)offsetof(hal_frame_swap_t, active_idx);
    if (out_swap_off_buf0)    *out_swap_off_buf0    = (uint32_t)offsetof(hal_frame_swap_t, buffers);
    if (out_swap_buf_stride)  *out_swap_buf_stride  = (uint32_t)sizeof(hal_frame_buffer_t);
    if (out_fbuf_off_ops)     *out_fbuf_off_ops     = (uint32_t)offsetof(hal_frame_buffer_t, ops);
    return HAL_ABI_VERSION;
}

hal_ctx_t *hal_create(const hal_config_t *cfg) {
    hal_ctx_t *ctx = NULL;
    if (posix_memalign((void **)&ctx, 64, sizeof(hal_ctx_t)) != 0 || !ctx) {
        return NULL;
    }
    memset(ctx, 0, sizeof(hal_ctx_t));
    atomic_init(&ctx->tap_enabled, true);
    atomic_init(&ctx->natural_scroll_enabled, false);
    atomic_init(&ctx->dwt_enabled, true);
    atomic_init(&ctx->pointer_accel_flat, false);
    atomic_init(&ctx->pointer_left_handed, false);
    atomic_init(&ctx->pointer_accel_micro, 0);
    atomic_init(&ctx->kb_repeat_rate, 35);
    atomic_init(&ctx->kb_repeat_delay, 250);
    atomic_init(&ctx->kb_repeat_update_pending, false);
    atomic_init(&ctx->tap_update_pending, false);
    atomic_init(&ctx->xw_native_scale, false);
    atomic_init(&ctx->xw_scale_update_pending, false);
    ctx->xw_scale = 1.0f;
    atomic_init(&ctx->tex_refresh_pending, false);
    atomic_init(&ctx->frame_commit_pending, false);
    atomic_init(&ctx->shader_supported, false);
    wl_list_init(&ctx->touchpads);
    wl_list_init(&ctx->xdg_outputs);

    if (cfg) {
        ctx->cfg = *cfg;
    } else {
        ctx->cfg.headless_p = 1;
        ctx->cfg.init_width = 1280;
        ctx->cfg.init_height = 720;
        ctx->cfg.refresh_hz = 60;
    }
    if (ctx->cfg.init_width == 0)  ctx->cfg.init_width = 1280;
    if (ctx->cfg.init_height == 0) ctx->cfg.init_height = 720;
    if (ctx->cfg.refresh_hz == 0)  ctx->cfg.refresh_hz = 60;

    ctx->ring.magic = HAL_MAGIC;
    ctx->ring.abi_version = HAL_ABI_VERSION;
    ctx->ring.capacity = HAL_EVENT_RING_CAPACITY;
    ctx->ring.string_arena_size = HAL_STRING_ARENA_SIZE;

    ctx->swap.magic = HAL_MAGIC;
    ctx->swap.abi_version = HAL_ABI_VERSION;

    ctx->wake_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    ctx->ctrl_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (ctx->wake_fd < 0 || ctx->ctrl_fd < 0) {
        if (ctx->wake_fd >= 0) close(ctx->wake_fd);
        if (ctx->ctrl_fd >= 0) close(ctx->ctrl_fd);
        free(ctx);
        return NULL;
    }

    pthread_mutex_init(&ctx->init_lock, NULL);
    pthread_cond_init(&ctx->init_cond, NULL);
    pthread_mutex_init(&ctx->ctrl_lock, NULL);
    pthread_mutex_init(&ctx->swap_lock, NULL);
    pthread_mutex_init(&ctx->tex_lock, NULL);
    pthread_mutex_init(&ctx->cap_lock, NULL);
    pthread_cond_init(&ctx->cap_cond, NULL);
    pthread_mutex_init(&ctx->shader_lock, NULL);
    pthread_cond_init(&ctx->shader_cond, NULL);
    pthread_mutex_init(&ctx->clip_lock, NULL);
    ctx->clip_read_fd = -1;
    pthread_mutex_init(&ctx->xkb_lock, NULL);
    const char *env_layout = getenv("XKB_DEFAULT_LAYOUT");
    if (env_layout && env_layout[0] != '\0') {
        snprintf(ctx->xkb_layout, sizeof(ctx->xkb_layout), "%s", env_layout);
    }
    const char *env_variant = getenv("XKB_DEFAULT_VARIANT");
    if (env_variant && env_variant[0] != '\0') {
        snprintf(ctx->xkb_variant, sizeof(ctx->xkb_variant), "%s", env_variant);
    }
    const char *env_xkb = getenv("XKB_DEFAULT_OPTIONS");
    if (env_xkb && env_xkb[0] != '\0') {
        snprintf(ctx->xkb_options, sizeof(ctx->xkb_options), "%s", env_xkb);
    }

    ctx->primary_seat = make_handle(1, 0);
    return ctx;
}

void hal_destroy(hal_ctx_t *ctx) {
    if (!ctx) return;
    hal_stop(ctx);
    pthread_mutex_lock(&ctx->tex_lock);
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        free(ctx->textures[i].argb_pixels);
        ctx->textures[i].argb_pixels = NULL;
    }
    pthread_mutex_unlock(&ctx->tex_lock);

    free(ctx->retained_rects);
    ctx->retained_rects = NULL;
    ctx->retained_rect_count = 0;
    ctx->retained_rect_cap = 0;
    free(ctx->retained_quads);
    ctx->retained_quads = NULL;
    ctx->retained_quad_count = 0;
    ctx->retained_quad_cap = 0;

    hal_clipboard_watch_external(ctx, 0);
    pthread_mutex_lock(&ctx->clip_lock);
    hal_priv_clear_clip_locked(ctx);
    pthread_mutex_unlock(&ctx->clip_lock);

    pthread_cond_destroy(&ctx->shader_cond);
    pthread_mutex_destroy(&ctx->shader_lock);
    pthread_cond_destroy(&ctx->cap_cond);
    pthread_mutex_destroy(&ctx->cap_lock);
    pthread_mutex_destroy(&ctx->clip_lock);
    pthread_mutex_destroy(&ctx->xkb_lock);
    pthread_mutex_destroy(&ctx->tex_lock);
    pthread_mutex_destroy(&ctx->swap_lock);
    pthread_mutex_destroy(&ctx->ctrl_lock);
    pthread_cond_destroy(&ctx->init_cond);
    pthread_mutex_destroy(&ctx->init_lock);
    if (ctx->wake_fd >= 0) close(ctx->wake_fd);
    if (ctx->ctrl_fd >= 0) close(ctx->ctrl_fd);
    free(ctx);
}

int hal_start(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    if (atomic_exchange(&ctx->running, true)) return 0;

    ctx->init_done = false;
    ctx->init_rc = -1;
    if (pthread_create(&ctx->wlr_thread, NULL, wlr_thread_main, ctx) != 0) {
        atomic_store(&ctx->running, false);
        return -1;
    }
    ctx->thread_started = true;

    pthread_mutex_lock(&ctx->init_lock);
    while (!ctx->init_done) {
        pthread_cond_wait(&ctx->init_cond, &ctx->init_lock);
    }
    int rc = ctx->init_rc;
    pthread_mutex_unlock(&ctx->init_lock);

    if (rc != 0) {
        pthread_join(ctx->wlr_thread, NULL);
        ctx->thread_started = false;
        atomic_store(&ctx->running, false);
    }
    return rc;
}

void hal_stop(hal_ctx_t *ctx) {
    if (!ctx) return;
    if (!atomic_exchange(&ctx->running, false)) return;
    if (ctx->thread_started) {
        uint64_t one = 1;
        while (write(ctx->ctrl_fd, &one, sizeof(one)) < 0 && errno == EINTR) {}
        /* EAGAIN also means the eventfd is already readable. */
        pthread_join(ctx->wlr_thread, NULL);
        ctx->thread_started = false;
    }
}

int hal_wait_events(hal_ctx_t *ctx, int timeout_ms) {
    return hal_wait_events_io(ctx, timeout_ms, NULL, 0);
}

int hal_wait_events_io(hal_ctx_t *ctx, int timeout_ms, const int32_t *pairs, uint32_t count) {
    if (!ctx) return -1;
    uint32_t w = atomic_load_explicit(&ctx->ring.write_idx, memory_order_acquire);
    uint32_t r = atomic_load_explicit(&ctx->ring.read_idx, memory_order_relaxed);
    if (w != r) {
        drain_wake_fd(ctx);
        return 1;
    }

    int wake_ready = 0;
    int rc = hal_poll_io(ctx->wake_fd, timeout_ms, pairs, count, &wake_ready);
    if (wake_ready) {
        drain_wake_fd(ctx);
    }
    return rc;
}

hal_event_ring_t *hal_get_event_ring(hal_ctx_t *ctx) {
    return ctx ? &ctx->ring : NULL;
}

hal_frame_swap_t *hal_get_frame_swap(hal_ctx_t *ctx) {
    return ctx ? &ctx->swap : NULL;
}

hal_frame_buffer_t *hal_begin_frame(hal_ctx_t *ctx, hal_handle_t output_id) {
    if (!ctx) return NULL;
    pthread_mutex_lock(&ctx->swap_lock);
    uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire);
    uint32_t back = (active ^ 1u) & 1u;
    pthread_mutex_unlock(&ctx->swap_lock);
    hal_frame_buffer_t *buf = &ctx->swap.buffers[back];
    buf->output_id = output_id;
    buf->op_count = 0;
    buf->glyph_count = 0;
    return buf;
}

void hal_commit_frame(hal_ctx_t *ctx, hal_frame_buffer_t *buf) {
    if (!ctx || !buf) return;
    uint32_t idx = (buf == &ctx->swap.buffers[1]) ? 1u : 0u;
    pthread_mutex_lock(&ctx->swap_lock);
    atomic_store_explicit(&ctx->swap.active_idx, idx, memory_order_release);
    atomic_fetch_add_explicit(&ctx->swap.commit_count, 1, memory_order_release);
    pthread_mutex_unlock(&ctx->swap_lock);
    atomic_store_explicit(&ctx->frame_commit_pending, true, memory_order_release);
    hal_priv_signal_ctrl(ctx);
}

void hal_surface_configure(hal_ctx_t *ctx, hal_handle_t surface_id,
                           uint32_t width, uint32_t height, uint32_t state_flags) {
    if (!ctx || !width || !height || width > INT32_MAX || height > INT32_MAX) return;
    ctrl_msg_t msg = {
        .kind = CTRL_SURFACE_CONFIGURE,
        .handle = surface_id,
        .a = width,
        .b = height,
        .c = state_flags,
    };
    hal_priv_push_ctrl(ctx, msg);
}

void hal_surface_focus(hal_ctx_t *ctx, hal_handle_t seat_id, hal_handle_t surface_id) {
    (void)seat_id;
    if (!ctx) return;
    ctrl_msg_t msg = { .kind = CTRL_SURFACE_FOCUS, .handle = surface_id };
    hal_priv_push_ctrl(ctx, msg);
}

void hal_surface_close(hal_ctx_t *ctx, hal_handle_t surface_id) {
    if (!ctx) return;
    ctrl_msg_t msg = { .kind = CTRL_SURFACE_CLOSE, .handle = surface_id };
    hal_priv_push_ctrl(ctx, msg);
}

void hal_cursor_set_shape(hal_ctx_t *ctx, hal_handle_t seat_id, uint32_t shape) {
    (void)seat_id;
    if (!ctx) return;
    ctrl_msg_t msg = { .kind = CTRL_CURSOR_SHAPE, .a = shape };
    hal_priv_push_ctrl(ctx, msg);
}

uint64_t hal_get_commit_count(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    return atomic_load_explicit(&ctx->swap.commit_count, memory_order_acquire);
}

/* Lock order: clip_lock then ctrl_lock. The consumer drops ctrl_lock before
 * dispatch. Reserve a queue slot before replacing the last accepted copy. */
void hal_priv_clear_clip_locked(hal_ctx_t *ctx) {
    if (ctx->clip_pending) wlr_data_source_destroy(ctx->clip_pending);
    ctx->clip_pending = NULL;
    free(ctx->clip_data);
    ctx->clip_data = NULL;
    ctx->clip_data_len = 0;
    ctx->clip_mime[0] = '\0';
    ctx->clip_text[0] = '\0';
    ctx->clip_len = 0;
    ++ctx->clip_generation;
}

static bool stage_clip_locked(hal_ctx_t *ctx, struct wlr_data_source *source, ctrl_kind_t kind) {
    ctrl_msg_t msg = { .kind = kind, .handle = ctx->clip_generation + 1 };
    if (!hal_priv_push_ctrl(ctx, msg)) {
        wlr_data_source_destroy(source);
        return false;
    }
    hal_priv_clear_clip_locked(ctx);
    ctx->clip_pending = source;
    return true;
}

int hal_clipboard_set_text(hal_ctx_t *ctx, const char *utf8, uint32_t len) {
    if (!ctx || !utf8 || len >= sizeof(ctx->clip_text)) return -1;
    struct wlr_data_source *source = hal_priv_clip_source(NULL, utf8, len);
    if (!source) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    bool ok = stage_clip_locked(ctx, source, CTRL_CLIPBOARD_SET);
    if (ok) {
        memcpy(ctx->clip_text, utf8, len);
        ctx->clip_text[len] = '\0';
        ctx->clip_len = len;
    }
    pthread_mutex_unlock(&ctx->clip_lock);
    return ok ? (int)len : -1;
}

int hal_clipboard_get_text(hal_ctx_t *ctx, char *out_buf, uint32_t cap) {
    if (!ctx || !out_buf || cap == 0) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    uint32_t n = ctx->clip_len < (cap - 1u) ? ctx->clip_len : (cap - 1u);
    if (n > 0) memcpy(out_buf, ctx->clip_text, n);
    out_buf[n] = '\0';
    pthread_mutex_unlock(&ctx->clip_lock);
    return (int)n;
}

int hal_clipboard_set_data(hal_ctx_t *ctx, const char *mime_type,
                           const uint8_t *data, uint32_t len) {
    if (!ctx || !mime_type || !mime_type[0] || strlen(mime_type) >= sizeof(ctx->clip_mime) ||
        (!data && len > 0)) return -1;
    const uint32_t max_bytes = 32u * 1024u * 1024u;
    if (len > max_bytes) return -1;
    uint8_t *copy = NULL;
    if (len > 0) {
        copy = malloc(len);
        if (!copy) return -1;
        memcpy(copy, data, len);
    }
    struct wlr_data_source *source = hal_priv_clip_source(mime_type, data, len);
    if (!source) {
        free(copy);
        return -1;
    }
    pthread_mutex_lock(&ctx->clip_lock);
    bool ok = stage_clip_locked(ctx, source, CTRL_CLIPBOARD_SET_DATA);
    if (ok) {
        ctx->clip_data = copy;
        ctx->clip_data_len = len;
        memcpy(ctx->clip_mime, mime_type, strlen(mime_type) + 1);
    }
    pthread_mutex_unlock(&ctx->clip_lock);
    if (!ok) free(copy);
    return ok ? (int)len : -1;
}

int hal_clipboard_get_data(hal_ctx_t *ctx, const char *mime_type,
                           uint8_t *out_buf, uint32_t cap) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    if (!ctx->clip_data || ctx->clip_data_len == 0 ||
        (mime_type && mime_type[0] && strcmp(ctx->clip_mime, mime_type) != 0)) {
        pthread_mutex_unlock(&ctx->clip_lock);
        return 0;
    }
    if (!out_buf || cap == 0) {
        uint32_t total = ctx->clip_data_len;
        pthread_mutex_unlock(&ctx->clip_lock);
        return (int)total;
    }
    uint32_t n = ctx->clip_data_len < cap ? ctx->clip_data_len : cap;
    memcpy(out_buf, ctx->clip_data, n);
    pthread_mutex_unlock(&ctx->clip_lock);
    return (int)n;
}

void hal_set_emergency_chord(hal_ctx_t *ctx, uint32_t modifiers, uint32_t keycode) {
    if (!ctx) return;
    atomic_store_explicit(&ctx->emergency_mods, modifiers, memory_order_relaxed);
    atomic_store_explicit(&ctx->emergency_keycode, keycode, memory_order_relaxed);
}

static int signal_pointer_policy_update(hal_ctx_t *ctx) {
    /* Coalesce policy changes without relying on spare control queue slots. */
    atomic_store(&ctx->tap_update_pending, true);
    uint64_t one = 1;
    ssize_t n;
    do { n = write(ctx->ctrl_fd, &one, sizeof(one)); } while (n < 0 && errno == EINTR);
    if (n < 0 && errno != EAGAIN) return -1;
    return 0;
}

int hal_get_touchpad_tap(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->tap_enabled) : -1;
}

int hal_set_touchpad_tap(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    atomic_store(&ctx->tap_enabled, enabled != 0);
    return signal_pointer_policy_update(ctx);
}

int hal_get_touchpad_natural_scroll(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->natural_scroll_enabled) : -1;
}

int hal_set_touchpad_natural_scroll(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    atomic_store(&ctx->natural_scroll_enabled, enabled != 0);
    return signal_pointer_policy_update(ctx);
}

int hal_get_touchpad_dwt(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->dwt_enabled) : -1;
}

int hal_set_touchpad_dwt(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    atomic_store(&ctx->dwt_enabled, enabled != 0);
    return signal_pointer_policy_update(ctx);
}

double hal_get_pointer_accel_speed(hal_ctx_t *ctx) {
    return ctx ? ((double)atomic_load(&ctx->pointer_accel_micro) / 1000000.0) : 0.0;
}

int hal_set_pointer_accel_speed(hal_ctx_t *ctx, double speed) {
    if (!ctx) return -1;
    if (speed != speed) speed = 0.0; /* guard NaN without requiring -lm */
    if (speed < -1.0) speed = -1.0;
    if (speed > 1.0) speed = 1.0;
    double scaled = speed * 1000000.0;
    int micro = (int)(scaled >= 0.0 ? (scaled + 0.5) : (scaled - 0.5));
    atomic_store(&ctx->pointer_accel_micro, micro);
    return signal_pointer_policy_update(ctx);
}

int hal_get_pointer_accel_profile(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->pointer_accel_flat) : -1;
}

int hal_set_pointer_accel_profile(hal_ctx_t *ctx, int flat_p) {
    if (!ctx) return -1;
    atomic_store(&ctx->pointer_accel_flat, flat_p != 0);
    return signal_pointer_policy_update(ctx);
}

int hal_get_pointer_left_handed(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->pointer_left_handed) : -1;
}

int hal_set_pointer_left_handed(hal_ctx_t *ctx, int enabled) {
    if (!ctx) return -1;
    atomic_store(&ctx->pointer_left_handed, enabled != 0);
    return signal_pointer_policy_update(ctx);
}

int hal_get_xwayland_scale(hal_ctx_t *ctx) {
    return ctx ? atomic_load(&ctx->xw_native_scale) : -1;
}

int hal_set_xwayland_scale(hal_ctx_t *ctx, int native_p) {
    if (!ctx) return -1;
    atomic_store(&ctx->xw_native_scale, native_p != 0);
    atomic_store(&ctx->xw_scale_update_pending, true);
    uint64_t one = 1;
    ssize_t n;
    do { n = write(ctx->ctrl_fd, &one, sizeof(one)); } while (n < 0 && errno == EINTR);
    if (n < 0 && errno != EAGAIN) return -1;
    return 0;
}

void hal_set_input_grab(hal_ctx_t *ctx, uint32_t grab_flags) {
    if (!ctx) return;
    atomic_store_explicit(&ctx->input_grab_flags, grab_flags, memory_order_relaxed);
}

const char *hal_get_display_name(hal_ctx_t *ctx) {
    return ctx ? ctx->display_name : "";
}

const char *hal_get_xwayland_display(hal_ctx_t *ctx) {
    return ctx ? ctx->xdisplay_name : "";
}

void hal_inject_pointer_motion(hal_ctx_t *ctx, float abs_x, float abs_y) {
    if (!ctx) return;
    ctrl_msg_t msg = { .kind = CTRL_INJECT_POINTER_MOTION, .fx = abs_x, .fy = abs_y };
    hal_priv_push_ctrl(ctx, msg);
}

void hal_inject_pointer_button(hal_ctx_t *ctx, uint32_t button, uint32_t state,
                               uint32_t modifiers) {
    if (!ctx) return;
    ctrl_msg_t msg = {
        .kind = CTRL_INJECT_POINTER_BUTTON,
        .a = button,
        .b = state,
        .c = modifiers,
    };
    hal_priv_push_ctrl(ctx, msg);
}

void hal_inject_gesture_swipe(hal_ctx_t *ctx, uint32_t phase, uint32_t fingers,
                              float dx, float dy, uint32_t cancelled) {
    if (!ctx || phase > HAL_GESTURE_END) return;
    /* The Wayland event loop is the sole producer of this backend's ring. */
    hal_priv_push_ctrl(ctx, (ctrl_msg_t){.kind = CTRL_INJECT_SWIPE, .a = phase, .b = fingers,
                                .c = !!cancelled, .fx = dx, .fy = dy});
}

void hal_inject_key(hal_ctx_t *ctx, uint32_t keycode, uint32_t keysym,
                    uint32_t modifiers, uint32_t state) {
    if (!ctx) return;
    ctrl_msg_t msg = {
        .kind = CTRL_INJECT_KEY,
        .a = keycode,
        .b = keysym,
        .c = modifiers,
        .d = state,
    };
    hal_priv_push_ctrl(ctx, msg);
}

int hal_set_xkb_options(hal_ctx_t *ctx, const char *options) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->xkb_lock);
    snprintf(ctx->xkb_options, sizeof(ctx->xkb_options), "%s", options ? options : "");
    pthread_mutex_unlock(&ctx->xkb_lock);
    ctrl_msg_t msg = { .kind = CTRL_SET_XKB_OPTIONS };
    hal_priv_push_ctrl(ctx, msg);
    return 0;
}

int hal_set_xkb_config(hal_ctx_t *ctx, const char *layout,
                       const char *variant, const char *options) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->xkb_lock);
    snprintf(ctx->xkb_layout, sizeof(ctx->xkb_layout), "%s", layout ? layout : "");
    snprintf(ctx->xkb_variant, sizeof(ctx->xkb_variant), "%s", variant ? variant : "");
    snprintf(ctx->xkb_options, sizeof(ctx->xkb_options), "%s", options ? options : "");
    pthread_mutex_unlock(&ctx->xkb_lock);
    ctrl_msg_t msg = { .kind = CTRL_SET_XKB_OPTIONS };
    hal_priv_push_ctrl(ctx, msg);
    return 0;
}

int hal_set_keyboard_repeat(hal_ctx_t *ctx, int rate_hz, int delay_ms) {
    if (!ctx) return -1;
    if (rate_hz < 5) rate_hz = 5;
    if (rate_hz > 120) rate_hz = 120;
    if (delay_ms < 100) delay_ms = 100;
    if (delay_ms > 1500) delay_ms = 1500;
    atomic_store(&ctx->kb_repeat_rate, rate_hz);
    atomic_store(&ctx->kb_repeat_delay, delay_ms);
    atomic_store(&ctx->kb_repeat_update_pending, true);
    uint64_t one = 1;
    ssize_t n;
    do { n = write(ctx->ctrl_fd, &one, sizeof(one)); } while (n < 0 && errno == EINTR);
    if (n < 0 && errno != EAGAIN) return -1;
    return 0;
}

int hal_get_keyboard_repeat(hal_ctx_t *ctx, int *out_rate_hz, int *out_delay_ms) {
    if (!ctx) return -1;
    if (out_rate_hz) *out_rate_hz = atomic_load(&ctx->kb_repeat_rate);
    if (out_delay_ms) *out_delay_ms = atomic_load(&ctx->kb_repeat_delay);
    return 0;
}

/* The standalone seat fixture embeds this file and calls private listeners.
 * Normal library builds compile each backend module separately. */
#if defined(__INCLUDE_LEVEL__) && __INCLUDE_LEVEL__ > 0
#include "hal_scene.c"
#include "hal_outputs.c"
#include "hal_xwayland.c"
#include "hal_input.c"
void hal_priv_shader_init(hal_ctx_t *ctx)    { if (ctx) atomic_store(&ctx->shader_supported, false); }
void hal_priv_shader_service(hal_ctx_t *ctx) { (void)ctx; }
void hal_priv_shader_cleanup(hal_ctx_t *ctx) { (void)ctx; }
#endif
