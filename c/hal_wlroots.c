#define _POSIX_C_SOURCE 200809L

#include "hal.h"

#include <dirent.h>
#include <drm_fourcc.h>
#include <errno.h>
#include <fcntl.h>
#include <fenv.h>
#include <poll.h>
#include <pthread.h>
#include <linux/input-event-codes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <time.h>
#include <unistd.h>

#include <wayland-server-core.h>
#include <xkbcommon/xkbcommon.h>
#include <xkbcommon/xkbcommon-keysyms.h>

#include <wlr/backend.h>
#include <wlr/backend/headless.h>
#include <wlr/backend/session.h>
#include <wlr/interfaces/wlr_buffer.h>
#include <wlr/render/allocator.h>
#include <wlr/render/wlr_renderer.h>
#include <wlr/render/wlr_texture.h>
#include <wlr/types/wlr_compositor.h>
#include <wlr/types/wlr_cursor.h>
#include <wlr/types/wlr_cursor_shape_v1.h>
#include <wlr/types/wlr_data_device.h>
#include <wlr/types/wlr_fractional_scale_v1.h>
#include <wlr/types/wlr_idle_inhibit_v1.h>
#include <wlr/types/wlr_idle_notify_v1.h>
#include <wlr/types/wlr_input_device.h>
#include <wlr/types/wlr_keyboard.h>
#include <wlr/types/wlr_output.h>
#include <wlr/types/wlr_output_layout.h>
#include <wlr/types/wlr_output_management_v1.h>
#include <wlr/types/wlr_pointer.h>
#include <wlr/types/wlr_pointer_gestures_v1.h>
#include <wlr/types/wlr_primary_selection.h>
#include <wlr/types/wlr_primary_selection_v1.h>
#include <wlr/types/wlr_scene.h>
#include <wlr/types/wlr_output_swapchain_manager.h>
#include <wlr/types/wlr_screencopy_v1.h>
#include <wlr/types/wlr_seat.h>
#include <wlr/types/wlr_session_lock_v1.h>
#include <wlr/types/wlr_subcompositor.h>
#include <wlr/types/wlr_viewporter.h>
#include <wlr/types/wlr_xcursor_manager.h>
#include <wlr/types/wlr_xdg_activation_v1.h>
#include <wlr/types/wlr_xdg_decoration_v1.h>
#include <wlr/types/wlr_xdg_output_v1.h>
#include <wlr/types/wlr_xdg_shell.h>
#include <wlr/util/edges.h>
#include <wlr/util/log.h>
#include <wlr/xwayland.h>

#define MAX_OUTPUTS  HAL_MAX_OUTPUTS
#define MAX_SURFACES 256u
#define MAX_TEXTURES 128u
#define MAX_CTRL_Q   2048u

/* --------------------------------------------------------------------------
 * Custom CPU-backed wlr_buffer for Lisp-uploaded textures (ARGB8888)
 * -------------------------------------------------------------------------- */
struct hal_wlr_buffer {
    struct wlr_buffer base;
    uint8_t          *data;
    size_t            stride;
    uint32_t          format;
};

static void hal_buf_destroy(struct wlr_buffer *wlr_buf) {
    struct hal_wlr_buffer *buf = wl_container_of(wlr_buf, buf, base);
    free(buf->data);
    free(buf);
}

static bool hal_buf_begin_data_ptr_access(struct wlr_buffer *wlr_buf,
                                          uint32_t flags,
                                          void **data,
                                          uint32_t *format,
                                          size_t *stride) {
    if (flags & WLR_BUFFER_DATA_PTR_ACCESS_WRITE) {
        return false;
    }
    struct hal_wlr_buffer *buf = wl_container_of(wlr_buf, buf, base);
    *data = buf->data;
    *format = buf->format;
    *stride = buf->stride;
    return true;
}

static void hal_buf_end_data_ptr_access(struct wlr_buffer *wlr_buf) {
    (void)wlr_buf;
}

static const struct wlr_buffer_impl hal_wlr_buffer_impl = {
    .destroy = hal_buf_destroy,
    .begin_data_ptr_access = hal_buf_begin_data_ptr_access,
    .end_data_ptr_access = hal_buf_end_data_ptr_access,
};

static struct hal_wlr_buffer *hal_wlr_buffer_create_copy(const uint8_t *argb_src,
                                                         uint32_t width,
                                                         uint32_t height) {
    struct hal_wlr_buffer *buf = calloc(1, sizeof(*buf));
    if (!buf) return NULL;
    size_t stride = (size_t)width * 4u;
    buf->data = malloc(stride * (size_t)height);
    if (!buf->data) {
        free(buf);
        return NULL;
    }
    memcpy(buf->data, argb_src, stride * (size_t)height);
    buf->stride = stride;
    buf->format = DRM_FORMAT_ARGB8888;
    wlr_buffer_init(&buf->base, &hal_wlr_buffer_impl, (int)width, (int)height);
    return buf;
}

/* --------------------------------------------------------------------------
 * Control Commands (Tier 1 Lisp -> Tier 0 wl_event_loop)
 * -------------------------------------------------------------------------- */
typedef enum ctrl_kind {
    CTRL_NONE = 0,
    CTRL_SURFACE_CONFIGURE,
    CTRL_SURFACE_FOCUS,
    CTRL_SURFACE_CLOSE,
    CTRL_TEXTURE_REFRESH,
    CTRL_TEXTURE_DESTROY,
    CTRL_FRAME_COMMIT,
    CTRL_CAPTURE_REQUEST,
    CTRL_INJECT_POINTER_MOTION,
    CTRL_INJECT_POINTER_BUTTON,
    CTRL_INJECT_KEY,
    CTRL_INJECT_SWIPE,
    CTRL_CLIPBOARD_SET,
    CTRL_CURSOR_SHAPE,
    CTRL_SET_XKB_OPTIONS
} ctrl_kind_t;

typedef struct ctrl_msg {
    ctrl_kind_t  kind;
    hal_handle_t handle;
    uint32_t     a, b, c, d;
    float        fx, fy;
} ctrl_msg_t;

/* --------------------------------------------------------------------------
 * Tracked Slots (Outputs, Foreign Surfaces, Textures, Keyboards)
 * -------------------------------------------------------------------------- */
struct hal_output_slot {
    bool                     in_use;
    uint32_t                 gen;
    hal_handle_t             handle;
    struct hal_ctx          *ctx;
    struct wlr_output       *wlr_output;
    struct wlr_scene_output *scene_output;
    struct wl_listener       frame;
    struct wl_listener       request_state;
    struct wl_listener       destroy;
    uint64_t                 frame_seq;
    bool                     announced;
    struct wlr_box           logical_box;
    uint32_t                 logical_scale;
    int32_t                  mode_w, mode_h, mode_refresh;
    enum wl_output_transform last_transform;
};

struct hal_surface_slot {
    bool                     in_use;
    bool                     mapped;
    bool                     is_xwayland;
    bool                     xw_associated;
    bool                     xw_popup; /* management policy for this map */
    struct wl_listener       xw_geometry;
    struct wl_listener       xw_override;
    struct wl_listener       xw_type;
    struct wl_listener       xw_focus_in;
    bool                     client_decorated;
    struct wl_listener       set_decorations;
    bool                     xw_has_pos;
    bool                     xw_has_size;
    int16_t                  xw_x;
    int16_t                  xw_y;
    uint16_t                 xw_w;
    uint16_t                 xw_h;
    uint32_t                 gen;
    hal_handle_t             handle;
    struct hal_ctx          *ctx;
    struct wlr_xdg_toplevel *toplevel;
    struct wlr_xwayland_surface *xsurface;
    struct wlr_scene_tree   *scene_tree;
    struct wl_listener       map;
    struct wl_listener       unmap;
    struct wl_listener       commit;
    struct wl_listener       destroy;
    struct wl_listener       set_title;
    struct wl_listener       set_app_id;
    struct wl_listener       request_maximize;
    struct wl_listener       request_fullscreen;
    struct wl_listener       request_minimize;
    struct wl_listener       request_move;
    struct wl_listener       request_resize;
    /* XWayland-specific listeners */
    struct wl_listener       xw_associate;
    struct wl_listener       xw_dissociate;
    struct wl_listener       xw_request_configure;
    struct wl_listener       xw_request_activate;
};

struct hal_texture_slot {
    bool                   in_use;
    bool                   pending_destroy;
    uint32_t               gen;
    hal_handle_t           handle;
    uint32_t               width;
    uint32_t               height;
    uint32_t               format;
    uint8_t               *argb_pixels; /* Protected by tex_lock */
    struct hal_wlr_buffer *wlr_buf;     /* Owned by Tier 0 thread */
    bool                   dirty;
};

struct hal_keyboard {
    struct wl_list       link;
    struct hal_ctx      *ctx;
    struct wlr_keyboard *wlr_keyboard;
    bool                 vt_down[12];
    /* The press decides where the whole physical key sequence is delivered. */
    enum { KEY_UP_IDLE, KEY_WM_DOWN, KEY_CLIENT_DOWN } delivery[KEY_CNT];
    struct wl_listener   modifiers;
    struct wl_listener   key;
    struct wl_listener   destroy;
};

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

struct output_request {
    const hal_output_config_t *heads;
    hal_output_info_t *info;
    hal_output_mode_t *modes;
    uint32_t index, count;
    int result;
};

struct hal_ctx {
    /* Synchronous display requests are serviced on the Wayland event loop. */
    struct output_request *output_request;
    bool outputs_online, changing_outputs;
    hal_config_t     cfg;
    hal_event_ring_t ring;
    hal_frame_swap_t swap;

    int              wake_fd;    /* Tier 0 -> Lisp event wakeup */
    int              ctrl_fd;    /* Lisp -> Tier 0 control wakeup */

    pthread_t        wlr_thread;
    _Atomic bool     running;
    bool             thread_started;

    /* Startup sync */
    pthread_mutex_t  init_lock;
    pthread_cond_t   init_cond;
    bool             init_done;
    int              init_rc;
    char             display_name[64];
    char             xdisplay_name[64];

    /* Control queue */
    pthread_mutex_t  ctrl_lock;
    ctrl_msg_t       ctrl_q[MAX_CTRL_Q];
    uint32_t         ctrl_head;
    uint32_t         ctrl_tail;

    /* Texture pixel upload lock */
    pthread_mutex_t  tex_lock;

    /* Frame capture handshake */
    pthread_mutex_t  cap_lock;
    pthread_cond_t   cap_cond;
    bool             cap_pending;
    bool             cap_in_progress;
    bool             cap_done;
    int              cap_rc;
    hal_handle_t     cap_output;
    uint8_t         *cap_dst;
    uint32_t         cap_max_bytes;
    uint32_t         cap_w;
    uint32_t         cap_h;

    /* Emergency chord & input grab */
    _Atomic uint32_t emergency_mods;
    _Atomic uint32_t emergency_keycode;
    _Atomic uint32_t input_grab_flags;

    /* Tier 0 wlroots objects (touched ONLY on wlr_thread) */
    struct wl_display           *wl_display;
    struct wl_event_loop        *wl_event_loop;
    struct wlr_session          *wlr_session;
    struct wlr_backend          *backend;
    struct wlr_renderer         *renderer;
    struct wlr_allocator        *allocator;
    struct wlr_compositor       *compositor;
    struct wlr_scene            *scene;
    struct wlr_output_layout    *output_layout;
    struct wl_listener           layout_change;
    struct wlr_scene_output_layout *scene_layout;
    struct wlr_output_manager_v1 *output_mgr;
    struct wlr_xdg_shell        *xdg_shell;
    struct wlr_xdg_decoration_manager_v1 *xdg_decor_mgr;
    struct wlr_xdg_activation_v1 *xdg_activation;
    struct wlr_idle_notifier_v1 *idle_notifier;
    struct wlr_idle_inhibit_manager_v1 *idle_inhibit_mgr;
    struct wlr_pointer_gestures_v1 *pointer_gestures;
    struct wlr_session_lock_manager_v1 *session_lock_mgr;
    struct wlr_xwayland         *xwayland;
    struct wlr_seat             *seat;
    struct wlr_cursor           *cursor;
    struct wlr_xcursor_manager  *cursor_mgr;
    struct wlr_cursor_shape_manager_v1 *cursor_shape_mgr;
    bool                         pointer_on_foreign;
    bool                         super_right_down;

    /* Unified painter's-order scene tree: bg_rect < layer_windows (tiled, floating, native & foreign) */
    struct wlr_scene_rect       *bg_rect;
    struct wlr_scene_tree       *layer_windows;
    struct wlr_scene_tree       *layer_xw_popups;

    struct wl_listener           new_output;
    struct wl_listener           output_mgr_apply;
    struct wl_listener           output_mgr_test;
    struct wl_listener           new_xdg_toplevel;
    struct wl_listener           new_xdg_popup;
    struct wl_listener           new_toplevel_decoration;
    struct wl_listener           xdg_activation_request;
    hal_handle_t                 offered_xw_focus;
    struct wl_listener           xw_ready;
    struct wl_listener           xw_new_surface;
    struct wl_listener           new_input;
    struct wl_listener           cursor_motion;
    struct wl_listener           cursor_motion_absolute;
    struct wl_listener           cursor_button;
    struct wl_listener           cursor_axis;
    struct wl_listener           request_set_selection;
    struct wl_listener           request_set_primary_selection;
    struct wl_listener           request_set_cursor;
    struct wl_listener           request_set_cursor_shape;
    struct wl_listener           session_active;
    struct wl_list               keyboards;
    pthread_mutex_t              xkb_lock;
    char                         xkb_options[256];
    struct wl_event_source      *ctrl_source;
    struct wl_event_source      *headless_timer;

    /* Bidirectional Wayland clipboard (wlr_data_device) */
    pthread_mutex_t              clip_lock;
    char                         clip_text[65536];
    uint32_t                     clip_len;
    struct wl_event_source      *clip_read_source;
    int                          clip_read_fd;
    char                         clip_read_buf[65536];
    uint32_t                     clip_read_len;

    struct hal_output_slot       outputs[MAX_OUTPUTS];
    struct hal_surface_slot      surfaces[MAX_SURFACES];
    struct hal_texture_slot      textures[MAX_TEXTURES];
    hal_handle_t                 primary_seat;
    uint64_t                     last_applied_commit;
};

/* --------------------------------------------------------------------------
 * Utilities
 * -------------------------------------------------------------------------- */
static uint64_t monotonic_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
}

static hal_handle_t make_handle(uint32_t gen, uint32_t idx) {
    return (((uint64_t)gen) << 32) | (uint64_t)(idx + 1u);
}

static uint32_t handle_index(hal_handle_t h) {
    uint32_t idx1 = (uint32_t)(h & 0xFFFFFFFFu);
    return idx1 > 0 ? (idx1 - 1u) : UINT32_MAX;
}

static uint32_t handle_gen(hal_handle_t h) {
    return (uint32_t)(h >> 32);
}

static void rgba_u32_to_float4(uint32_t rgba, float out[4]) {
    out[0] = (float)((rgba >> 24) & 0xFFu) / 255.0f;
    out[1] = (float)((rgba >> 16) & 0xFFu) / 255.0f;
    out[2] = (float)((rgba >>  8) & 0xFFu) / 255.0f;
    out[3] = (float)((rgba >>  0) & 0xFFu) / 255.0f;
}

static void notify_lisp(hal_ctx_t *ctx) {
    uint64_t one = 1;
    ssize_t r;
    do { r = write(ctx->wake_fd, &one, sizeof(one)); } while (r < 0 && errno == EINTR);
}

void hal_wake(hal_ctx_t *ctx) {
    if (ctx) notify_lisp(ctx);
}

static void ring_push_string(hal_event_ring_t *ring, const char *s,
                             uint32_t *out_off, uint32_t *out_len) {
    if (!s || s[0] == '\0') {
        *out_off = 0;
        *out_len = 0;
        return;
    }
    size_t len = strlen(s);
    if (len > HAL_STRING_ARENA_SIZE - 1u) {
        len = HAL_STRING_ARENA_SIZE - 1u;
    }
    uint32_t pos = atomic_load_explicit(&ring->str_write_pos, memory_order_relaxed);
    if (pos + (uint32_t)len + 1u > HAL_STRING_ARENA_SIZE) {
        pos = 0;
    }
    memcpy(&ring->strings[pos], s, len);
    ring->strings[pos + len] = '\0';
    atomic_store_explicit(&ring->str_write_pos, pos + (uint32_t)len + 1u, memory_order_release);
    *out_off = pos;
    *out_len = (uint32_t)len;
}

static bool ring_push_event(hal_ctx_t *ctx, const hal_event_t *ev) {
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

static void push_ctrl(hal_ctx_t *ctx, ctrl_msg_t msg) {
    pthread_mutex_lock(&ctx->ctrl_lock);
    uint32_t next = (ctx->ctrl_head + 1u) % MAX_CTRL_Q;
    if (next != ctx->ctrl_tail) {
        ctx->ctrl_q[ctx->ctrl_head] = msg;
        ctx->ctrl_head = next;
    }
    pthread_mutex_unlock(&ctx->ctrl_lock);
    uint64_t one = 1;
    ssize_t r = write(ctx->ctrl_fd, &one, sizeof(one));
    (void)r;
}

static struct hal_surface_slot *find_surface(hal_ctx_t *ctx, hal_handle_t h) {
    uint32_t idx = handle_index(h);
    if (idx >= MAX_SURFACES) return NULL;
    struct hal_surface_slot *slot = &ctx->surfaces[idx];
    if (!slot->in_use || slot->gen != handle_gen(h)) return NULL;
    return slot;
}

static struct hal_texture_slot *find_texture(hal_ctx_t *ctx, hal_handle_t h) {
    uint32_t idx = handle_index(h);
    if (idx >= MAX_TEXTURES) return NULL;
    struct hal_texture_slot *slot = &ctx->textures[idx];
    if (!slot->in_use || slot->gen != handle_gen(h)) return NULL;
    return slot;
}

/* --------------------------------------------------------------------------
 * Scene Application: Translate Lisp's hal_frame_buffer_t -> wlr_scene
 * -------------------------------------------------------------------------- */
static void clear_transient_scene_children(struct wlr_scene_tree *tree) {
    /* Persistent foreign surface subtrees have node->data != NULL; transient
     * rects and native Lisp textured quads have node->data == NULL. */
    struct wlr_scene_node *node, *tmp;
    wl_list_for_each_safe(node, tmp, &tree->children, link) {
        if (node->data == NULL) {
            wlr_scene_node_destroy(node);
        }
    }
}

static void refresh_dirty_textures_on_wlr_thread(hal_ctx_t *ctx) {
    pthread_mutex_lock(&ctx->tex_lock);
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        struct hal_texture_slot *slot = &ctx->textures[i];
        if (slot->pending_destroy) {
            if (slot->wlr_buf) {
                wlr_buffer_drop(&slot->wlr_buf->base);
                slot->wlr_buf = NULL;
            }
            free(slot->argb_pixels);
            slot->argb_pixels = NULL;
            slot->dirty = false;
            slot->pending_destroy = false;
            slot->in_use = false;
            continue;
        }
        if (slot->in_use && slot->dirty && slot->argb_pixels) {
            struct hal_wlr_buffer *nb =
                hal_wlr_buffer_create_copy(slot->argb_pixels, slot->width, slot->height);
            if (nb) {
                if (slot->wlr_buf) {
                    wlr_buffer_drop(&slot->wlr_buf->base);
                }
                slot->wlr_buf = nb;
                slot->dirty = false;
            }
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
}

static void apply_frame_packet(hal_ctx_t *ctx, bool force) {
    refresh_dirty_textures_on_wlr_thread(ctx);
    if (ctx->layer_xw_popups)
        wlr_scene_node_set_enabled(&ctx->layer_xw_popups->node,
            !(atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed) & HAL_HIDE_POPUPS));

    uint64_t commits = atomic_load_explicit(&ctx->swap.commit_count, memory_order_acquire);
    if (!force && commits == ctx->last_applied_commit) {
        return;
    }
    ctx->last_applied_commit = commits;

    uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire);
    const hal_frame_buffer_t *fb = &ctx->swap.buffers[active & 1u];

    clear_transient_scene_children(ctx->layer_windows);

    /* Track which foreign surfaces were explicitly placed this frame */
    bool surface_placed[MAX_SURFACES];
    memset(surface_placed, 0, sizeof(surface_placed));

    uint32_t count = fb->op_count;
    if (count > HAL_MAX_DRAW_OPS) count = HAL_MAX_DRAW_OPS;

    for (uint32_t i = 0; i < count; i++) {
        const hal_draw_op_t *op = &fb->ops[i];
        struct wlr_scene_tree *target_layer = ctx->layer_windows;

        switch (op->kind) {
        case HAL_OP_CLEAR: {
            float c[4];
            rgba_u32_to_float4(op->color_rgba, c);
            wlr_scene_rect_set_color(ctx->bg_rect, c);
            break;
        }
        case HAL_OP_RECT: {
            int x = (int)op->x, y = (int)op->y;
            int w = (int)op->w, h = (int)op->h;
            if (w <= 0 || h <= 0) break;

            if ((op->color_rgba & 0xFFu) > 0u) {
                float fill[4];
                rgba_u32_to_float4(op->color_rgba, fill);
                struct wlr_scene_rect *r = wlr_scene_rect_create(target_layer, w, h, fill);
                if (r) wlr_scene_node_set_position(&r->node, x, y);
            }
            int bw = (int)op->u0;
            if (bw > 0 && (op->border_rgba & 0xFFu) > 0u) {
                float bc[4];
                rgba_u32_to_float4(op->border_rgba, bc);
                struct wlr_scene_rect *top = wlr_scene_rect_create(target_layer, w, bw, bc);
                if (top) wlr_scene_node_set_position(&top->node, x, y);
                struct wlr_scene_rect *bot = wlr_scene_rect_create(target_layer, w, bw, bc);
                if (bot) wlr_scene_node_set_position(&bot->node, x, y + h - bw);
                struct wlr_scene_rect *lft = wlr_scene_rect_create(target_layer, bw, h, bc);
                if (lft) wlr_scene_node_set_position(&lft->node, x, y);
                struct wlr_scene_rect *rgt = wlr_scene_rect_create(target_layer, bw, h, bc);
                if (rgt) wlr_scene_node_set_position(&rgt->node, x + w - bw, y);
            }
            break;
        }
        case HAL_OP_FOREIGN_SURFACE: {
            struct hal_surface_slot *slot = find_surface(ctx, op->handle);
            if (slot && slot->mapped && slot->scene_tree && !(slot->is_xwayland && slot->xw_popup)) {
                uint32_t idx = handle_index(op->handle);
                surface_placed[idx] = true;
                wlr_scene_node_set_enabled(&slot->scene_tree->node, true);
                int px = (int)op->x;
                int py = (int)op->y;
                /* scene_xdg_surface_create already positions the surface relative
                 * to xdg_surface.geometry. The node origin is the window origin. */
                if (slot->is_xwayland && slot->xsurface) {
                    int16_t nx = (int16_t)px;
                    int16_t ny = (int16_t)py;
                    uint16_t nw = slot->xw_has_size ? slot->xw_w : slot->xsurface->width;
                    uint16_t nh = slot->xw_has_size ? slot->xw_h : slot->xsurface->height;
                    slot->xw_has_pos = true;
                    slot->xw_x = nx;
                    slot->xw_y = ny;
                    if (!slot->xsurface->override_redirect && nw > 0 && nh > 0 &&
                        (slot->xsurface->x != nx || slot->xsurface->y != ny)) {
                        wlr_xwayland_surface_configure(slot->xsurface, nx, ny, nw, nh);
                    }
                }
                wlr_scene_node_set_position(&slot->scene_tree->node, px, py);
                wlr_scene_node_raise_to_top(&slot->scene_tree->node);
            }
            break;
        }
        case HAL_OP_TEXTURED_QUAD: {
            struct hal_texture_slot *ts = find_texture(ctx, op->handle);
            if (ts && ts->wlr_buf) {
                struct wlr_scene_buffer *sb =
                    wlr_scene_buffer_create(target_layer, &ts->wlr_buf->base);
                if (sb) {
                    wlr_scene_node_set_position(&sb->node, (int)op->x, (int)op->y);
                    int dw = (int)op->w, dh = (int)op->h;
                    if (dw > 0 && dh > 0) {
                        wlr_scene_buffer_set_dest_size(sb, dw, dh);
                    }
                }
            }
            break;
        }
        default:
            break;
        }
    }

    /* Hide mapped surfaces not included in the current Lisp frame packet */
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        struct hal_surface_slot *slot = &ctx->surfaces[i];
        if (slot->in_use && slot->scene_tree && !(slot->is_xwayland && slot->xw_popup) && !surface_placed[i]) {
            wlr_scene_node_set_enabled(&slot->scene_tree->node, false);
        }
    }
}

/* --------------------------------------------------------------------------
 * Output Render + Optional Pixel Readback (Screenshot Capture)
 * -------------------------------------------------------------------------- */
static void render_output_slot(struct hal_output_slot *oslot) {
    hal_ctx_t *ctx = oslot->ctx;
    if (!oslot->wlr_output->enabled) return;
    apply_frame_packet(ctx, false);

    struct wlr_output *out = oslot->wlr_output;
    struct wlr_scene_output *sout = oslot->scene_output;

    uint8_t *dst = NULL;
    uint32_t capacity = 0;
    pthread_mutex_lock(&ctx->cap_lock);
    if (ctx->cap_pending && !ctx->cap_in_progress &&
        (ctx->cap_output == HAL_HANDLE_NULL || ctx->cap_output == oslot->handle)) {
        ctx->cap_in_progress = true;
        dst = ctx->cap_dst;
        capacity = ctx->cap_max_bytes;
    }
    pthread_mutex_unlock(&ctx->cap_lock);

    if (dst) {
        int rc = -1;
        uint32_t width = 0, height = 0;
        struct wlr_output_state state;
        wlr_output_state_init(&state);
        if (wlr_scene_output_build_state(sout, &state, NULL) && state.buffer) {
            int bw = state.buffer->width;
            int bh = state.buffer->height;
            uint64_t needed = (uint64_t)(uint32_t)bw * (uint32_t)bh * 4u;

            if (bw > 0 && bh > 0 && needed <= capacity) {
                struct wlr_texture *tex = wlr_texture_from_buffer(ctx->renderer, state.buffer);
                if (tex) {
                    uint8_t *tmp = malloc(needed);
                    if (tmp) {
                        struct wlr_texture_read_pixels_options opts = {
                            .data = tmp,
                            .format = DRM_FORMAT_ARGB8888,
                            .stride = (uint32_t)bw * 4u,
                            .dst_x = 0,
                            .dst_y = 0,
                        };
                        if (wlr_texture_read_pixels(tex, &opts)) {
                            /* Convert little-endian ARGB8888 (B,G,R,A bytes) -> R,G,B,A */
                            for (uint32_t p = 0; p < needed; p += 4u) {
                                dst[p + 0] = tmp[p + 2];
                                dst[p + 1] = tmp[p + 1];
                                dst[p + 2] = tmp[p + 0];
                                dst[p + 3] = tmp[p + 3];
                            }
                            width = (uint32_t)bw;
                            height = (uint32_t)bh;
                            rc = 0;
                        }
                        free(tmp);
                    }
                    wlr_texture_destroy(tex);
                }
            }
            wlr_output_commit_state(out, &state);
        }
        pthread_mutex_lock(&ctx->cap_lock);
        ctx->cap_rc = rc;
        ctx->cap_w = width;
        ctx->cap_h = height;
        ctx->cap_pending = false;
        ctx->cap_done = true;
        ctx->cap_in_progress = false;
        pthread_cond_broadcast(&ctx->cap_cond);
        pthread_mutex_unlock(&ctx->cap_lock);
        wlr_output_state_finish(&state);
    } else {
        wlr_scene_output_commit(sout, NULL);
    }

    struct timespec now_ts;
    clock_gettime(CLOCK_MONOTONIC, &now_ts);
    wlr_scene_output_send_frame_done(sout, &now_ts);

    atomic_fetch_add_explicit(&ctx->swap.scanout_count, 1, memory_order_release);

    uint64_t now = monotonic_ns();
    uint32_t hz = ctx->cfg.refresh_hz ? ctx->cfg.refresh_hz : 60u;
    oslot->frame_seq++;

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_FRAME_TICK;
    ev.time_ns = now;
    ev.target = oslot->handle;
    ev.u.frame.frame_seq = oslot->frame_seq;
    ev.u.frame.present_time_ns = now;
    ev.u.frame.next_deadline_ns = now + (1000000000ULL / (uint64_t)hz);
    ring_push_event(ctx, &ev);
}

static void on_output_frame(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_output_slot *oslot = wl_container_of(listener, oslot, frame);
    render_output_slot(oslot);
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
    ring_push_event(slot->ctx, &ev);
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
}

static void update_output_manager_config(hal_ctx_t *ctx);

static void on_output_request_state(struct wl_listener *listener, void *data) {
    struct hal_output_slot *slot = wl_container_of(listener, slot, request_state);
    const struct wlr_output_event_request_state *event = data;
    if (wlr_output_commit_state(slot->wlr_output, event->state)) {
        publish_output_geometry(slot);
        update_output_manager_config(slot->ctx);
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
    ring_push_event(ctx, &ev);
    oslot->announced = false;
    wl_list_remove(&oslot->frame.link);
    wl_list_remove(&oslot->request_state.link);
    wl_list_remove(&oslot->destroy.link);
    oslot->in_use = false;
    oslot->wlr_output = NULL;
    update_output_manager_config(ctx);
}

static void on_new_output(struct wl_listener *listener, void *data) {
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
}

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
    ring_push_string(&ctx->ring, slot->toplevel->app_id, &app_off, &app_len);
    ring_push_string(&ctx->ring, slot->toplevel->title, &title_off, &title_len);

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
    ev.u.surface_map.app_id_off = app_off;
    ev.u.surface_map.app_id_len = app_len;
    ev.u.surface_map.title_off = title_off;
    ev.u.surface_map.title_len = title_len;
    ring_push_event(ctx, &ev);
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
    ring_push_event(slot->ctx, &ev);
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
        hal_event_t ev;
        memset(&ev, 0, sizeof(ev));
        ev.kind = HAL_EV_SURFACE_COMMIT;
        ev.time_ns = monotonic_ns();
        ev.target = slot->handle;
        ev.u.surface_commit.buf_w = (uint32_t)slot->toplevel->base->surface->current.width;
        ev.u.surface_commit.buf_h = (uint32_t)slot->toplevel->base->surface->current.height;
        ring_push_event(slot->ctx, &ev);
    }
}

static void emit_surface_meta(struct hal_surface_slot *slot) {
    hal_ctx_t *ctx = slot->ctx;
    uint32_t app_off = 0, app_len = 0, title_off = 0, title_len = 0;
    ring_push_string(&ctx->ring, slot->toplevel->app_id, &app_off, &app_len);
    ring_push_string(&ctx->ring, slot->toplevel->title, &title_off, &title_len);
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
    ring_push_event(ctx, &ev);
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
    ring_push_event(slot->ctx, &ev);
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
    popup->base->data = wlr_scene_xdg_surface_create(parent_tree, popup->base);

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
 * xdg_activation_v1, Primary Selection & Lazy XWayland Support (Tier B)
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

static void on_xdg_activation_request(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, xdg_activation_request);
    struct wlr_xdg_activation_v1_request_activate_event *ev = data;
    struct hal_surface_slot *slot = find_surface_by_wlr_surface(ctx, ev->surface);
    if (slot) {
        emit_surface_request(slot, HAL_REQ_ACTIVATE, 1u, 0u);
    }
}

static void on_request_set_primary_selection(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, request_set_primary_selection);
    struct wlr_seat_request_set_primary_selection_event *ev = data;
    wlr_seat_set_primary_selection(ctx->seat, ev->source, ev->serial);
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

    if (slot->xw_popup) {
        if (slot->scene_tree) wlr_scene_node_set_position(&slot->scene_tree->node, xs->x, xs->y);
        return;
    }

    uint32_t app_off = 0, app_len = 0, title_off = 0, title_len = 0;
    ring_push_string(&ctx->ring, xs->class ? xs->class : "xwayland", &app_off, &app_len);
    ring_push_string(&ctx->ring, xs->title ? xs->title : "", &title_off, &title_len);

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_MAP;
    ev.flags = (xs->parent != NULL || xs->modal) ? 1u : 0u;
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    ev.flags |= decoration_flags(slot);
    ev.u.surface_map.kind = HAL_SURFACE_TOPLEVEL;
    ev.u.surface_map.init_w = xs->width ? xs->width : 640u;
    ev.u.surface_map.init_h = xs->height ? xs->height : 480u;
    ev.u.surface_map.app_id_off = app_off;
    ev.u.surface_map.app_id_len = app_len;
    ev.u.surface_map.title_off = title_off;
    ev.u.surface_map.title_len = title_len;
    ring_push_event(ctx, &ev);
    if (xs->maximized_horz && xs->maximized_vert) emit_surface_request(slot, HAL_REQ_MAXIMIZE, 1u, 0u);
}

static void on_xw_surface_unmap(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_surface_slot *slot = wl_container_of(listener, slot, unmap);
    if (slot->ctx->offered_xw_focus == slot->handle) slot->ctx->offered_xw_focus = HAL_HANDLE_NULL;
    slot->mapped = false;
    slot->xw_has_pos = false;
    slot->xw_has_size = false;
    if (slot->scene_tree) {
        wlr_scene_node_destroy(&slot->scene_tree->node);
        slot->scene_tree = NULL;
    }
    if (slot->xw_popup) return;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_SURFACE_UNMAP;
    ev.time_ns = monotonic_ns();
    ev.target = slot->handle;
    ring_push_event(slot->ctx, &ev);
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
    if (slot->xw_associated) {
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
    if (slot->mapped && slot->xw_popup && slot->scene_tree)
        wlr_scene_node_set_position(&slot->scene_tree->node, slot->xsurface->x, slot->xsurface->y);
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
    int16_t cx = slot->xw_has_pos ? slot->xw_x : 0;
    int16_t cy = slot->xw_has_pos ? slot->xw_y : 0;
    uint16_t cw = slot->xw_has_size ? slot->xw_w : ev->width;
    uint16_t ch = slot->xw_has_size ? slot->xw_h : ev->height;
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
    ring_push_string(&ctx->ring, slot->xsurface->class ? slot->xsurface->class : "xwayland", &app_off, &app_len);
    ring_push_string(&ctx->ring, slot->xsurface->title ? slot->xsurface->title : "", &title_off, &title_len);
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
    ring_push_event(ctx, &ev);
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
    if (slot->xw_associated) {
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

/* --------------------------------------------------------------------------
 * Input Listeners (Keyboard)
 * -------------------------------------------------------------------------- */
static void apply_xkb_keymap_to_keyboard(hal_ctx_t *ctx, struct hal_keyboard *kb) {
    if (!ctx || !kb || !kb->wlr_keyboard) return;
    char opts[256];
    pthread_mutex_lock(&ctx->xkb_lock);
    snprintf(opts, sizeof(opts), "%s", ctx->xkb_options);
    pthread_mutex_unlock(&ctx->xkb_lock);

    struct xkb_rule_names rules = {0};
    if (opts[0] != '\0') {
        rules.options = opts;
    }
    struct xkb_context *xkb_ctx = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
    if (!xkb_ctx) return;
    struct xkb_keymap *keymap =
        xkb_keymap_new_from_names(xkb_ctx, &rules, XKB_KEYMAP_COMPILE_NO_FLAGS);
    if (!keymap) {
        keymap = xkb_keymap_new_from_names(xkb_ctx, NULL, XKB_KEYMAP_COMPILE_NO_FLAGS);
    }
    if (keymap) {
        wlr_keyboard_set_keymap(kb->wlr_keyboard, keymap);
        xkb_keymap_unref(keymap);
    }
    xkb_context_unref(xkb_ctx);
}

static void on_session_active(struct wl_listener *listener, void *data) {
    (void)data;
    hal_ctx_t *ctx = wl_container_of(listener, ctx, session_active);
    if (ctx->wlr_session && ctx->wlr_session->active) {
        for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use && ctx->outputs[i].wlr_output) {
                wlr_output_schedule_frame(ctx->outputs[i].wlr_output);
            }
        }
    }
}

static void on_keyboard_modifiers(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_keyboard *kb = wl_container_of(listener, kb, modifiers);
    wlr_seat_set_keyboard(kb->ctx->seat, kb->wlr_keyboard);
    wlr_seat_keyboard_notify_modifiers(kb->ctx->seat, &kb->wlr_keyboard->modifiers);
}

static uint32_t combined_keyboard_modifiers(hal_ctx_t *ctx, struct wlr_keyboard *primary) {
    uint32_t mods = primary ? wlr_keyboard_get_modifiers(primary) : 0u;
    struct hal_keyboard *k;
    wl_list_for_each(k, &ctx->keyboards, link) {
        if (k->wlr_keyboard) {
            mods |= wlr_keyboard_get_modifiers(k->wlr_keyboard);
        }
    }
    return mods;
}

static void on_keyboard_key(struct wl_listener *listener, void *data) {
    struct hal_keyboard *kb = wl_container_of(listener, kb, key);
    struct wlr_keyboard_key_event *kev = data;
    hal_ctx_t *ctx = kb->ctx;

    uint32_t mods = combined_keyboard_modifiers(ctx, kb->wlr_keyboard);
    uint32_t keycode = kev->keycode + 8u;
    const xkb_keysym_t *syms = NULL;
    int nsyms = xkb_state_key_get_syms(kb->wlr_keyboard->xkb_state, keycode, &syms);
    uint32_t keysym = (nsyms > 0 && syms) ? (uint32_t)syms[0] : 0u;
    /* Normalize Space (evdev 57) & Escape (evdev 1) when Super is held so XKB shift-levels never break WM chords */
    if (mods & WLR_MODIFIER_LOGO) {
        if (kev->keycode == 57u) keysym = XKB_KEY_space;
        else if (kev->keycode == 1u) keysym = XKB_KEY_Escape;
    }
    uint32_t state = (kev->state == WL_KEYBOARD_KEY_STATE_PRESSED) ? HAL_KEY_PRESSED : HAL_KEY_RELEASED;

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;

    if (ctx->idle_notifier && ctx->seat) {
        wlr_idle_notifier_v1_notify_activity(ctx->idle_notifier, ctx->seat);
    }

    /* XKB options can translate an arbitrary key to XF86Switch_VT_n. Only a
     * physical function key with Ctrl+Alt is a seat-switch gesture. */
    unsigned vt = 0;
    if (kev->keycode >= KEY_F1 && kev->keycode <= KEY_F10) vt = kev->keycode - KEY_F1 + 1;
    else if (kev->keycode == KEY_F11 || kev->keycode == KEY_F12) vt = kev->keycode - KEY_F11 + 11;
    uint32_t chord = mods & (WLR_MODIFIER_SHIFT | WLR_MODIFIER_CTRL | WLR_MODIFIER_ALT | WLR_MODIFIER_LOGO);
    if (vt && ctx->wlr_session) {
        if (state == HAL_KEY_RELEASED && kb->vt_down[vt - 1]) {
            kb->vt_down[vt - 1] = false;
            return;
        }
        if (state == HAL_KEY_PRESSED && chord == (WLR_MODIFIER_CTRL | WLR_MODIFIER_ALT)) {
            kb->vt_down[vt - 1] = true;
            wlr_session_change_vt(ctx->wlr_session, vt);
            return;
        }
    }
    /* Modern XKB keymaps can assign a VT keysym to Logo+arrow. Deliver the
     * physical direction to the WM and consume its release even if Logo is up. */
    unsigned arrow = 4;
    switch (kev->keycode) {
    case KEY_LEFT: arrow = 0; break;
    case KEY_RIGHT: arrow = 1; break;
    case KEY_UP: arrow = 2; break;
    case KEY_DOWN: arrow = 3; break;
    }
    bool reserved_arrow = arrow < 4 && ((mods & WLR_MODIFIER_LOGO) ||
                                       kb->delivery[kev->keycode] == KEY_WM_DOWN);
    if (reserved_arrow) {
        static const uint32_t arrows[] = { XKB_KEY_Left, XKB_KEY_Right, XKB_KEY_Up, XKB_KEY_Down };
        keysym = arrows[arrow];
    }

    uint32_t em_code = atomic_load_explicit(&ctx->emergency_keycode, memory_order_relaxed);
    uint32_t em_mods = atomic_load_explicit(&ctx->emergency_mods, memory_order_relaxed);
    if (state == HAL_KEY_PRESSED && em_code != 0u && kev->keycode == em_code && mods == em_mods) {
        ev.kind = HAL_EV_EMERGENCY_RESET;
    } else {
        ev.kind = HAL_EV_KEY;
        ev.u.key.keycode = kev->keycode;
        ev.u.key.keysym = keysym;
        ev.u.key.modifiers = mods;
        ev.u.key.state = state;
    }
    ring_push_event(ctx, &ev);

    /* Route the press once. Modifier and grab changes cannot split a key pair. */
    uint32_t grab = atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed);
    bool is_super = (mods & WLR_MODIFIER_LOGO) != 0;
    bool switch_chord = kev->keycode == KEY_TAB && (mods & WLR_MODIFIER_ALT);
    bool forward = !(is_super || reserved_arrow || switch_chord || (grab & HAL_GRAB_KEYBOARD));
    if (kev->keycode < KEY_CNT) {
        if (state == HAL_KEY_PRESSED && kb->delivery[kev->keycode] == KEY_UP_IDLE)
            kb->delivery[kev->keycode] = forward ? KEY_CLIENT_DOWN : KEY_WM_DOWN;
        forward = kb->delivery[kev->keycode] == KEY_CLIENT_DOWN;
        if (state == HAL_KEY_RELEASED) kb->delivery[kev->keycode] = KEY_UP_IDLE;
    }
    if (forward) {
        wlr_seat_set_keyboard(ctx->seat, kb->wlr_keyboard);
        wlr_seat_keyboard_notify_key(ctx->seat, kev->time_msec, kev->keycode, kev->state);
    }
}

static void on_keyboard_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_keyboard *kb = wl_container_of(listener, kb, destroy);
    wl_list_remove(&kb->link);
    wl_list_remove(&kb->modifiers.link);
    wl_list_remove(&kb->key.link);
    wl_list_remove(&kb->destroy.link);
    free(kb);
}

static void emit_pointer_motion(hal_ctx_t *ctx, float dx, float dy, float abs_x, float abs_y) {
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_MOTION;
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    ev.u.pointer_motion.dx = dx;
    ev.u.pointer_motion.dy = dy;
    ev.u.pointer_motion.abs_x = abs_x;
    ev.u.pointer_motion.abs_y = abs_y;
    ring_push_event(ctx, &ev);
}

static const char *hal_cursor_shape_to_xcursor(uint32_t shape) {
    switch (shape) {
    case HAL_CURSOR_POINTER: return "pointer";
    case HAL_CURSOR_TEXT:    return "text";
    case HAL_CURSOR_PROBE:   return "crosshair";
    case HAL_CURSOR_RESIZE:  return "grabbing";
    case HAL_CURSOR_DEFAULT:
    default:                 return "default";
    }
}

static void on_request_set_cursor(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, request_set_cursor);
    struct wlr_seat_pointer_request_set_cursor_event *ev = data;
    if (ctx->seat->pointer_state.focused_client == ev->seat_client) {
        wlr_cursor_set_surface(ctx->cursor, ev->surface, ev->hotspot_x, ev->hotspot_y);
    }
}

static void on_request_set_cursor_shape(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, request_set_cursor_shape);
    struct wlr_cursor_shape_manager_v1_request_set_shape_event *ev = data;
    if (ev->device_type == WLR_CURSOR_SHAPE_MANAGER_V1_DEVICE_TYPE_POINTER &&
        ctx->seat->pointer_state.focused_client == ev->seat_client) {
        const char *name = wlr_cursor_shape_v1_name(ev->shape);
        wlr_cursor_set_xcursor(ctx->cursor, ctx->cursor_mgr, name ? name : "default");
    }
}

static void forward_pointer_to_surfaces(hal_ctx_t *ctx, uint32_t time_msec) {
    uint32_t grab = atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed);
    if (grab & HAL_GRAB_POINTER) {
        wlr_seat_pointer_clear_focus(ctx->seat);
        ctx->pointer_on_foreign = false;
        return;
    }
    /* Unified painter's-order hit-test: topmost node (foreign or native) wins! */
    double sx = 0.0, sy = 0.0;
    struct wlr_scene_node *node =
        wlr_scene_node_at(&ctx->layer_windows->node, ctx->cursor->x, ctx->cursor->y, &sx, &sy);
    if (node && node->type == WLR_SCENE_NODE_BUFFER) {
        struct wlr_scene_buffer *sbuf = wlr_scene_buffer_from_node(node);
        struct wlr_scene_surface *ssurf = wlr_scene_surface_try_from_buffer(sbuf);
        if (ssurf && ssurf->surface) {
            ctx->pointer_on_foreign = true;
            wlr_seat_pointer_notify_enter(ctx->seat, ssurf->surface, sx, sy);
            wlr_seat_pointer_notify_motion(ctx->seat, time_msec, sx, sy);
            wlr_seat_pointer_notify_frame(ctx->seat);
            return;
        }
    }
    if (ctx->pointer_on_foreign) {
        ctx->pointer_on_foreign = false;
        wlr_cursor_set_xcursor(ctx->cursor, ctx->cursor_mgr, "default");
    }
    wlr_seat_pointer_clear_focus(ctx->seat);
}

static void on_cursor_motion(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, cursor_motion);
    struct wlr_pointer_motion_event *ev = data;
    if (ctx->idle_notifier && ctx->seat) {
        wlr_idle_notifier_v1_notify_activity(ctx->idle_notifier, ctx->seat);
    }
    wlr_cursor_move(ctx->cursor, &ev->pointer->base, ev->delta_x, ev->delta_y);
    emit_pointer_motion(ctx, (float)ev->delta_x, (float)ev->delta_y,
                        (float)ctx->cursor->x, (float)ctx->cursor->y);
    forward_pointer_to_surfaces(ctx, ev->time_msec);
}

static void on_cursor_motion_absolute(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, cursor_motion_absolute);
    struct wlr_pointer_motion_absolute_event *ev = data;
    double old_x = ctx->cursor->x, old_y = ctx->cursor->y;
    wlr_cursor_warp_absolute(ctx->cursor, &ev->pointer->base, ev->x, ev->y);
    emit_pointer_motion(ctx, (float)(ctx->cursor->x - old_x), (float)(ctx->cursor->y - old_y),
                        (float)ctx->cursor->x, (float)ctx->cursor->y);
    forward_pointer_to_surfaces(ctx, ev->time_msec);
}

static void on_cursor_button(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, cursor_button);
    struct wlr_pointer_button_event *bev = data;
    struct wlr_keyboard *kb = wlr_seat_get_keyboard(ctx->seat);
    uint32_t mods = kb ? wlr_keyboard_get_modifiers(kb) : 0u;

    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_BUTTON;
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    ev.u.pointer_button.button = bev->button;
    ev.u.pointer_button.state = (bev->state == WL_POINTER_BUTTON_STATE_PRESSED) ? 1u : 0u;
    ev.u.pointer_button.modifiers = mods;
    ring_push_event(ctx, &ev);

    uint32_t grab = atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed);
    bool pressed = bev->state == WL_POINTER_BUTTON_STATE_PRESSED;
    if (bev->button == BTN_RIGHT && (pressed ? (mods & WLR_MODIFIER_LOGO) : ctx->super_right_down)) {
        ctx->super_right_down = pressed;
        return;
    }
    if (!(grab & HAL_GRAB_POINTER)) {
        forward_pointer_to_surfaces(ctx, bev->time_msec);
        if (ctx->seat->pointer_state.focused_surface) {
            wlr_seat_pointer_notify_button(ctx->seat, bev->time_msec, bev->button, bev->state);
            wlr_seat_pointer_notify_frame(ctx->seat);
        }
    }
}

static void on_cursor_axis(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, cursor_axis);
    struct wlr_pointer_axis_event *aev = data;
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = HAL_EV_POINTER_AXIS;
    ev.time_ns = monotonic_ns();
    ev.target = ctx->primary_seat;
    ev.u.pointer_axis.source = (uint32_t)aev->source;
    /* wlroots 0.20 reports delta_discrete in 120ths of a wheel detent (WLR_POINTER_AXIS_DISCRETE_STEP).
     * Normalize to whole detents for Lisp while forwarding the raw value120 untouched to Wayland clients. */
    int32_t steps = 0;
    if (aev->delta_discrete != 0) {
        steps = aev->delta_discrete / WLR_POINTER_AXIS_DISCRETE_STEP;
        if (steps == 0) steps = (aev->delta_discrete > 0) ? 1 : -1;
    }
    ev.u.pointer_axis.discrete = steps;
    ev.u.pointer_axis.dx = (aev->orientation == WL_POINTER_AXIS_HORIZONTAL_SCROLL) ? (float)aev->delta : 0.0f;
    ev.u.pointer_axis.dy = (aev->orientation == WL_POINTER_AXIS_VERTICAL_SCROLL) ? (float)aev->delta : 0.0f;
    ring_push_event(ctx, &ev);

    uint32_t grab = atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed);
    if (!(grab & HAL_GRAB_POINTER) && ctx->seat->pointer_state.focused_surface) {
        wlr_seat_pointer_notify_axis(ctx->seat, aev->time_msec, aev->orientation,
                                     aev->delta, aev->delta_discrete, aev->source,
                                     aev->relative_direction);
        wlr_seat_pointer_notify_frame(ctx->seat);
    }
}

/* End events omit the finger count. Keep it on the originating pointer
 * so simultaneous gestures on different touchpads cannot overwrite it. */
struct hal_touchpad {
    hal_ctx_t *ctx;
    uint32_t swipe_fingers, pinch_fingers;
    struct wl_listener swipe_begin, swipe_update, swipe_end;
    struct wl_listener pinch_begin, pinch_update, pinch_end;
    struct wl_listener destroy;
};

static void emit_gesture(hal_ctx_t *ctx, hal_event_kind_t kind, hal_gesture_phase_t phase,
                         uint32_t fingers, float dx, float dy, float scale, float rotation,
                         bool cancelled) {
    hal_event_t ev = {.kind = kind, .time_ns = monotonic_ns(), .target = ctx->primary_seat,
                      .u.gesture = {phase, fingers, cancelled, dx, dy, scale, rotation}};
    ring_push_event(ctx, &ev);
}

static void on_swipe_begin(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, swipe_begin);
    const struct wlr_pointer_swipe_begin_event *ev = data;
    pad->swipe_fingers = ev->fingers;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_BEGIN,
                 ev->fingers, 0, 0, 1, 0, false);
}

static void on_swipe_update(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, swipe_update);
    const struct wlr_pointer_swipe_update_event *ev = data;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_UPDATE,
                 ev->fingers, ev->dx, ev->dy, 1, 0, false);
}

static void on_swipe_end(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, swipe_end);
    const struct wlr_pointer_swipe_end_event *ev = data;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_END,
                 pad->swipe_fingers, 0, 0, 1, 0, ev->cancelled);
    pad->swipe_fingers = 0;
}

static void on_pinch_begin(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, pinch_begin);
    const struct wlr_pointer_pinch_begin_event *ev = data;
    pad->pinch_fingers = ev->fingers;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_BEGIN,
                 ev->fingers, 0, 0, 1, 0, false);
}

static void on_pinch_update(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, pinch_update);
    const struct wlr_pointer_pinch_update_event *ev = data;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_UPDATE,
                 ev->fingers, ev->dx, ev->dy, ev->scale, ev->rotation, false);
}

static void on_pinch_end(struct wl_listener *listener, void *data) {
    struct hal_touchpad *pad = wl_container_of(listener, pad, pinch_end);
    const struct wlr_pointer_pinch_end_event *ev = data;
    emit_gesture(pad->ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_END,
                 pad->pinch_fingers, 0, 0, 1, 0, ev->cancelled);
    pad->pinch_fingers = 0;
}

static void on_touchpad_destroy(struct wl_listener *listener, void *data) {
    (void)data;
    struct hal_touchpad *pad = wl_container_of(listener, pad, destroy);
    if (pad->swipe_fingers)
        emit_gesture(pad->ctx, HAL_EV_GESTURE_SWIPE, HAL_GESTURE_END,
                     pad->swipe_fingers, 0, 0, 1, 0, true);
    if (pad->pinch_fingers)
        emit_gesture(pad->ctx, HAL_EV_GESTURE_PINCH, HAL_GESTURE_END,
                     pad->pinch_fingers, 0, 0, 1, 0, true);
    wl_list_remove(&pad->swipe_begin.link);
    wl_list_remove(&pad->swipe_update.link);
    wl_list_remove(&pad->swipe_end.link);
    wl_list_remove(&pad->pinch_begin.link);
    wl_list_remove(&pad->pinch_update.link);
    wl_list_remove(&pad->pinch_end.link);
    wl_list_remove(&pad->destroy.link);
    free(pad);
}

static void listen_for_gestures(hal_ctx_t *ctx, struct wlr_pointer *pointer) {
    struct hal_touchpad *pad = calloc(1, sizeof(*pad));
    if (!pad) return;
    pad->ctx = ctx;
    pad->swipe_begin.notify = on_swipe_begin;
    wl_signal_add(&pointer->events.swipe_begin, &pad->swipe_begin);
    pad->swipe_update.notify = on_swipe_update;
    wl_signal_add(&pointer->events.swipe_update, &pad->swipe_update);
    pad->swipe_end.notify = on_swipe_end;
    wl_signal_add(&pointer->events.swipe_end, &pad->swipe_end);
    pad->pinch_begin.notify = on_pinch_begin;
    wl_signal_add(&pointer->events.pinch_begin, &pad->pinch_begin);
    pad->pinch_update.notify = on_pinch_update;
    wl_signal_add(&pointer->events.pinch_update, &pad->pinch_update);
    pad->pinch_end.notify = on_pinch_end;
    wl_signal_add(&pointer->events.pinch_end, &pad->pinch_end);
    pad->destroy.notify = on_touchpad_destroy;
    wl_signal_add(&pointer->base.events.destroy, &pad->destroy);
}

static void on_new_input(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, new_input);
    struct wlr_input_device *device = data;
    if (device->type == WLR_INPUT_DEVICE_POINTER) {
        listen_for_gestures(ctx, wlr_pointer_from_input_device(device));
        wlr_cursor_attach_input_device(ctx->cursor, device);
        wlr_seat_set_capabilities(ctx->seat, WL_SEAT_CAPABILITY_KEYBOARD | WL_SEAT_CAPABILITY_POINTER);
    } else if (device->type == WLR_INPUT_DEVICE_KEYBOARD) {
        struct wlr_keyboard *wlr_kb = wlr_keyboard_from_input_device(device);
        struct hal_keyboard *kb = calloc(1, sizeof(*kb));
        if (!kb) return;
        kb->ctx = ctx;
        kb->wlr_keyboard = wlr_kb;
        wl_list_insert(&ctx->keyboards, &kb->link);

        apply_xkb_keymap_to_keyboard(ctx, kb);
        wlr_keyboard_set_repeat_info(wlr_kb, 25, 600);

        kb->modifiers.notify = on_keyboard_modifiers;
        wl_signal_add(&wlr_kb->events.modifiers, &kb->modifiers);
        kb->key.notify = on_keyboard_key;
        wl_signal_add(&wlr_kb->events.key, &kb->key);
        kb->destroy.notify = on_keyboard_destroy;
        wl_signal_add(&device->events.destroy, &kb->destroy);

        wlr_seat_set_keyboard(ctx->seat, wlr_kb);
        wlr_seat_set_capabilities(ctx->seat, WL_SEAT_CAPABILITY_KEYBOARD | WL_SEAT_CAPABILITY_POINTER);
    }
}

/* --------------------------------------------------------------------------
 * Control Queue & Headless Frame Timer on wl_event_loop
 * -------------------------------------------------------------------------- */
static void set_selection_from_lisp_on_wlr_thread(hal_ctx_t *ctx);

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

    pthread_mutex_lock(&ctx->init_lock);
    struct output_request *r = ctx->output_request;
    if (r) {
        r->result = r->info ? probe_output(ctx, r) : apply_heads(ctx, r->heads, r->count);
        ctx->output_request = NULL;
        pthread_cond_broadcast(&ctx->init_cond);
    }
    pthread_mutex_unlock(&ctx->init_lock);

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
        case CTRL_SURFACE_CONFIGURE: {
            struct hal_surface_slot *slot = find_surface(ctx, msg.handle);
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
                    int16_t cx = slot->xw_has_pos ? slot->xw_x : 0;
                    int16_t cy = slot->xw_has_pos ? slot->xw_y : 0;
                    uint16_t cw = (uint16_t)msg.a;
                    uint16_t ch = (uint16_t)msg.b;
                    slot->xw_has_size = true;
                    slot->xw_w = cw;
                    slot->xw_h = ch;
                    wlr_xwayland_surface_configure(slot->xsurface, cx, cy, cw, ch);
                }
                /* X activation changes X input focus. A geometry transaction
                 * for a background window must not redirect keyboard input. */
                wlr_xwayland_surface_set_fullscreen(slot->xsurface, fullscreen);
                wlr_xwayland_surface_set_maximized(slot->xsurface, maximized, maximized);
            }
            break;
        }
        case CTRL_SURFACE_FOCUS: {
            if (!msg.handle) {
                ctx->offered_xw_focus = HAL_HANDLE_NULL;
                wlr_seat_keyboard_notify_clear_focus(ctx->seat);
                break;
            }
            struct hal_surface_slot *slot = find_surface(ctx, msg.handle);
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
            struct hal_surface_slot *slot = find_surface(ctx, msg.handle);
            if (slot && !slot->is_xwayland && slot->toplevel) {
                wlr_xdg_toplevel_send_close(slot->toplevel);
            } else if (slot && slot->is_xwayland && !slot->xw_popup && slot->xsurface) {
                wlr_xwayland_surface_close(slot->xsurface);
            }
            break;
        }
        case CTRL_TEXTURE_REFRESH:
        case CTRL_TEXTURE_DESTROY:
            apply_frame_packet(ctx, true);
            break;
        case CTRL_FRAME_COMMIT:
            apply_frame_packet(ctx, false);
            for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
                if (ctx->outputs[i].in_use) {
                    if (ctx->cfg.headless_p) {
                        render_output_slot(&ctx->outputs[i]);
                    } else {
                        wlr_output_schedule_frame(ctx->outputs[i].wlr_output);
                    }
                }
            }
            break;
        case CTRL_CAPTURE_REQUEST:
            for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
                if (ctx->outputs[i].in_use) {
                    render_output_slot(&ctx->outputs[i]);
                    break;
                }
            }
            break;
        case CTRL_INJECT_POINTER_MOTION:
            emit_pointer_motion(ctx, 0.0f, 0.0f, msg.fx, msg.fy);
            break;
        case CTRL_INJECT_POINTER_BUTTON: {
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_POINTER_BUTTON;
            ev.time_ns = monotonic_ns();
            ev.target = ctx->primary_seat;
            ev.u.pointer_button.button = msg.a;
            ev.u.pointer_button.state = msg.b;
            ev.u.pointer_button.modifiers = msg.c;
            ring_push_event(ctx, &ev);
            break;
        }
        case CTRL_INJECT_SWIPE:
            emit_gesture(ctx, HAL_EV_GESTURE_SWIPE, msg.a, msg.b, msg.fx, msg.fy, 1, 0, msg.c);
            break;
        case CTRL_INJECT_KEY: {
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.time_ns = monotonic_ns();
            ev.target = ctx->primary_seat;
            uint32_t em_code = atomic_load_explicit(&ctx->emergency_keycode, memory_order_relaxed);
            uint32_t em_mods = atomic_load_explicit(&ctx->emergency_mods, memory_order_relaxed);
            if (msg.d == HAL_KEY_PRESSED && em_code != 0u && msg.a == em_code && msg.c == em_mods) {
                ev.kind = HAL_EV_EMERGENCY_RESET;
            } else {
                ev.kind = HAL_EV_KEY;
                ev.u.key.keycode = msg.a;
                ev.u.key.keysym = msg.b;
                ev.u.key.modifiers = msg.c;
                ev.u.key.state = msg.d;
            }
            ring_push_event(ctx, &ev);
            break;
        }
        case CTRL_CLIPBOARD_SET:
            set_selection_from_lisp_on_wlr_thread(ctx);
            break;
        case CTRL_CURSOR_SHAPE:
            if (!ctx->pointer_on_foreign && ctx->cursor && ctx->cursor_mgr) {
                wlr_cursor_set_xcursor(ctx->cursor, ctx->cursor_mgr,
                                       hal_cursor_shape_to_xcursor(msg.a));
            }
            break;
        case CTRL_SET_XKB_OPTIONS: {
            struct wlr_keyboard *active = wlr_seat_get_keyboard(ctx->seat);
            struct hal_keyboard *kb;
            wl_list_for_each(kb, &ctx->keyboards, link) {
                apply_xkb_keymap_to_keyboard(ctx, kb);
            }
            /* Refresh the selected device without replacing it with the last
             * keyboard enumerated (often an idle consumer-control interface). */
            if (active) {
                wlr_seat_set_keyboard(ctx->seat, active);
                wlr_seat_keyboard_notify_modifiers(ctx->seat, &active->modifiers);
            }
            break;
        }
        default:
            break;
        }
    }
    return 0;
}

static int on_headless_timer(void *data);

/* --------------------------------------------------------------------------
 * Wayland Clipboard (wlr_data_device): Lisp <-> Foreign Wayland Clients
 * -------------------------------------------------------------------------- */
struct hal_clip_source {
    struct wlr_data_source base;
    char                  *text;
    uint32_t               len;
};

static void hal_clip_source_send(struct wlr_data_source *wlr_src,
                                 const char *mime_type, int32_t fd) {
    (void)mime_type;
    struct hal_clip_source *src = wl_container_of(wlr_src, src, base);
    if (src->text && src->len > 0) {
        size_t off = 0;
        while (off < src->len) {
            ssize_t w = write(fd, src->text + off, src->len - off);
            if (w <= 0) break;
            off += (size_t)w;
        }
    }
    close(fd);
}

static void hal_clip_source_destroy(struct wlr_data_source *wlr_src) {
    struct hal_clip_source *src = wl_container_of(wlr_src, src, base);
    free(src->text);
    free(src);
}

static const struct wlr_data_source_impl hal_clip_source_impl = {
    .send = hal_clip_source_send,
    .destroy = hal_clip_source_destroy,
};

static void set_selection_from_lisp_on_wlr_thread(hal_ctx_t *ctx) {
    if (!ctx->seat) return;
    struct hal_clip_source *src = calloc(1, sizeof(*src));
    if (!src) return;

    pthread_mutex_lock(&ctx->clip_lock);
    uint32_t len = ctx->clip_len;
    src->text = malloc((size_t)len + 1u);
    if (src->text) {
        if (len > 0) memcpy(src->text, ctx->clip_text, len);
        src->text[len] = '\0';
        src->len = len;
    }
    pthread_mutex_unlock(&ctx->clip_lock);

    if (!src->text) {
        free(src);
        return;
    }

    wlr_data_source_init(&src->base, &hal_clip_source_impl);
    char **m1 = wl_array_add(&src->base.mime_types, sizeof(char *));
    if (m1) *m1 = strdup("text/plain;charset=utf-8");
    char **m2 = wl_array_add(&src->base.mime_types, sizeof(char *));
    if (m2) *m2 = strdup("text/plain");
    char **m3 = wl_array_add(&src->base.mime_types, sizeof(char *));
    if (m3) *m3 = strdup("UTF8_STRING");

    uint32_t serial = wl_display_next_serial(ctx->wl_display);
    wlr_seat_set_selection(ctx->seat, &src->base, serial);
}

static void cancel_clip_reader(hal_ctx_t *ctx) {
    if (ctx->clip_read_source) {
        wl_event_source_remove(ctx->clip_read_source);
        ctx->clip_read_source = NULL;
    }
    if (ctx->clip_read_fd >= 0) {
        close(ctx->clip_read_fd);
        ctx->clip_read_fd = -1;
    }
    ctx->clip_read_len = 0;
}

static int on_clip_pipe_readable(int fd, uint32_t mask, void *data) {
    hal_ctx_t *ctx = data;
    bool done = false;
    while (ctx->clip_read_len < sizeof(ctx->clip_read_buf) - 1u) {
        ssize_t n = read(fd, ctx->clip_read_buf + ctx->clip_read_len,
                         sizeof(ctx->clip_read_buf) - 1u - ctx->clip_read_len);
        if (n > 0) {
            ctx->clip_read_len += (uint32_t)n;
        } else if (n == 0) {
            done = true;
            break;
        } else {
            if (errno != EAGAIN && errno != EWOULDBLOCK) done = true;
            break;
        }
    }
    if (done || (mask & (WL_EVENT_HANGUP | WL_EVENT_ERROR)) ||
        ctx->clip_read_len >= sizeof(ctx->clip_read_buf) - 1u) {
        pthread_mutex_lock(&ctx->clip_lock);
        uint32_t n = ctx->clip_read_len;
        if (n > sizeof(ctx->clip_text) - 1u) n = (uint32_t)(sizeof(ctx->clip_text) - 1u);
        if (n > 0) memcpy(ctx->clip_text, ctx->clip_read_buf, n);
        ctx->clip_text[n] = '\0';
        ctx->clip_len = n;
        pthread_mutex_unlock(&ctx->clip_lock);
        cancel_clip_reader(ctx);
    }
    return 0;
}

static void on_request_set_selection(struct wl_listener *listener, void *data) {
    hal_ctx_t *ctx = wl_container_of(listener, ctx, request_set_selection);
    struct wlr_seat_request_set_selection_event *ev = data;
    wlr_seat_set_selection(ctx->seat, ev->source, ev->serial);

    cancel_clip_reader(ctx);
    if (!ev->source) {
        pthread_mutex_lock(&ctx->clip_lock);
        ctx->clip_text[0] = '\0';
        ctx->clip_len = 0;
        pthread_mutex_unlock(&ctx->clip_lock);
        return;
    }
    /* Skip reading back our own Lisp-originated selection */
    if (ev->source->impl == &hal_clip_source_impl) {
        return;
    }
    const char *chosen_mime = NULL;
    char **p;
    wl_array_for_each(p, &ev->source->mime_types) {
        if (*p && (strcmp(*p, "text/plain;charset=utf-8") == 0 ||
                   strcmp(*p, "UTF8_STRING") == 0 ||
                   strcmp(*p, "text/plain") == 0)) {
            chosen_mime = *p;
            if (strcmp(*p, "text/plain;charset=utf-8") == 0) break;
        }
    }
    if (!chosen_mime) return;

    int fds[2];
    if (pipe(fds) != 0) return;
    int fl = fcntl(fds[0], F_GETFL, 0);
    if (fl >= 0) fcntl(fds[0], F_SETFL, fl | O_NONBLOCK);
    fcntl(fds[0], F_SETFD, FD_CLOEXEC);
    fcntl(fds[1], F_SETFD, FD_CLOEXEC);

    wlr_data_source_send(ev->source, chosen_mime, fds[1]);
    /* wlr_data_source_send takes ownership / closes fds[1] */
    ctx->clip_read_fd = fds[0];
    ctx->clip_read_len = 0;
    ctx->clip_read_source = wl_event_loop_add_fd(ctx->wl_event_loop, fds[0],
                                                 WL_EVENT_READABLE, on_clip_pipe_readable, ctx);
}

static int on_headless_timer(void *data) {
    hal_ctx_t *ctx = data;
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use) {
            render_output_slot(&ctx->outputs[i]);
        }
    }
    uint32_t hz = ctx->cfg.refresh_hz ? ctx->cfg.refresh_hz : 60u;
    int ms = (int)(1000u / hz);
    if (ms < 1) ms = 1;
    wl_event_source_timer_update(ctx->headless_timer, ms);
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
        ctx->session_active.notify = on_session_active;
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
    ctx->xdg_activation_request.notify = on_xdg_activation_request;
    wl_signal_add(&ctx->xdg_activation->events.request_activate, &ctx->xdg_activation_request);

    ctx->output_layout = wlr_output_layout_create(ctx->wl_display);
    wlr_xdg_output_manager_v1_create(ctx->wl_display, ctx->output_layout);
    ctx->scene = wlr_scene_create();
    ctx->scene_layout = wlr_scene_attach_output_layout(ctx->scene, ctx->output_layout);
    ctx->layout_change.notify = on_layout_change;
    wl_signal_add(&ctx->output_layout->events.change, &ctx->layout_change);
    ctx->output_mgr = wlr_output_manager_v1_create(ctx->wl_display);
    ctx->output_mgr_apply.notify = on_output_mgr_apply;
    wl_signal_add(&ctx->output_mgr->events.apply, &ctx->output_mgr_apply);
    ctx->output_mgr_test.notify = on_output_mgr_test;
    wl_signal_add(&ctx->output_mgr->events.test, &ctx->output_mgr_test);

    float init_bg[4] = {0.08f, 0.09f, 0.12f, 1.0f};
    ctx->bg_rect = wlr_scene_rect_create(&ctx->scene->tree,
                                         (int)ctx->cfg.init_width,
                                         (int)ctx->cfg.init_height,
                                         init_bg);
    ctx->layer_windows = wlr_scene_tree_create(&ctx->scene->tree);
    ctx->layer_xw_popups = wlr_scene_tree_create(&ctx->scene->tree);

    ctx->xdg_shell = wlr_xdg_shell_create(ctx->wl_display, 5);
    ctx->new_xdg_toplevel.notify = on_new_xdg_toplevel;
    wl_signal_add(&ctx->xdg_shell->events.new_toplevel, &ctx->new_xdg_toplevel);
    ctx->new_xdg_popup.notify = on_new_xdg_popup;
    wl_signal_add(&ctx->xdg_shell->events.new_popup, &ctx->new_xdg_popup);

    ctx->xdg_decor_mgr = wlr_xdg_decoration_manager_v1_create(ctx->wl_display);
    ctx->new_toplevel_decoration.notify = on_new_toplevel_decoration;
    wl_signal_add(&ctx->xdg_decor_mgr->events.new_toplevel_decoration,
                  &ctx->new_toplevel_decoration);

    ctx->seat = wlr_seat_create(ctx->wl_display, "seat0");
    ctx->request_set_selection.notify = on_request_set_selection;
    wl_signal_add(&ctx->seat->events.request_set_selection, &ctx->request_set_selection);
    ctx->request_set_primary_selection.notify = on_request_set_primary_selection;
    wl_signal_add(&ctx->seat->events.request_set_primary_selection, &ctx->request_set_primary_selection);
    ctx->request_set_cursor.notify = on_request_set_cursor;
    wl_signal_add(&ctx->seat->events.request_set_cursor, &ctx->request_set_cursor);
    ctx->cursor = wlr_cursor_create();
    wlr_cursor_attach_output_layout(ctx->cursor, ctx->output_layout);
    ctx->cursor_mgr = wlr_xcursor_manager_create(NULL, 24);
    wlr_cursor_set_xcursor(ctx->cursor, ctx->cursor_mgr, "default");
    ctx->cursor_shape_mgr = wlr_cursor_shape_manager_v1_create(ctx->wl_display, 1);
    ctx->request_set_cursor_shape.notify = on_request_set_cursor_shape;
    wl_signal_add(&ctx->cursor_shape_mgr->events.request_set_shape, &ctx->request_set_cursor_shape);

    ctx->cursor_motion.notify = on_cursor_motion;
    wl_signal_add(&ctx->cursor->events.motion, &ctx->cursor_motion);
    ctx->cursor_motion_absolute.notify = on_cursor_motion_absolute;
    wl_signal_add(&ctx->cursor->events.motion_absolute, &ctx->cursor_motion_absolute);
    ctx->cursor_button.notify = on_cursor_button;
    wl_signal_add(&ctx->cursor->events.button, &ctx->cursor_button);
    ctx->cursor_axis.notify = on_cursor_axis;
    wl_signal_add(&ctx->cursor->events.axis, &ctx->cursor_axis);

    ctx->new_input.notify = on_new_input;
    wl_signal_add(&ctx->backend->events.new_input, &ctx->new_input);

    ctx->new_output.notify = on_new_output;
    wl_signal_add(&ctx->backend->events.new_output, &ctx->new_output);

    const char *socket = wl_display_add_socket_auto(ctx->wl_display);
    if (!socket) {
        ctx->init_rc = -5;
        goto cleanup_partial;
    }
    snprintf(ctx->display_name, sizeof(ctx->display_name), "%s", socket);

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

    if (!wlr_backend_start(ctx->backend)) {
        ctx->init_rc = -6;
        goto cleanup_partial;
    }

    if (ctx->cfg.headless_p) {
        const char *requested = getenv("GENERIX_HEADLESS_OUTPUTS");
        long count = requested ? strtol(requested, NULL, 10) : 1;
        for (long i = 0; i < (count > 0 && count <= MAX_OUTPUTS ? count : 1); i++)
            wlr_headless_add_output(ctx->backend, ctx->cfg.init_width, ctx->cfg.init_height);
        ctx->headless_timer = wl_event_loop_add_timer(ctx->wl_event_loop, on_headless_timer, ctx);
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
    signal_init(ctx, 0);
    wl_display_run(ctx->wl_display);
    goto cleanup_full;

cleanup_partial:
    signal_init(ctx, ctx->init_rc);

cleanup_full:
    pthread_mutex_lock(&ctx->init_lock);
    ctx->outputs_online = false;
    ctx->output_request = NULL;
    pthread_cond_broadcast(&ctx->init_cond);
    pthread_mutex_unlock(&ctx->init_lock);
    cancel_clip_reader(ctx);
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
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        if (ctx->textures[i].wlr_buf) {
            wlr_buffer_drop(&ctx->textures[i].wlr_buf->base);
            ctx->textures[i].wlr_buf = NULL;
        }
    }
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
    pthread_mutex_init(&ctx->tex_lock, NULL);
    pthread_mutex_init(&ctx->cap_lock, NULL);
    pthread_cond_init(&ctx->cap_cond, NULL);
    pthread_mutex_init(&ctx->clip_lock, NULL);
    ctx->clip_read_fd = -1;
    pthread_mutex_init(&ctx->xkb_lock, NULL);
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

    pthread_cond_destroy(&ctx->cap_cond);
    pthread_mutex_destroy(&ctx->cap_lock);
    pthread_mutex_destroy(&ctx->clip_lock);
    pthread_mutex_destroy(&ctx->xkb_lock);
    pthread_mutex_destroy(&ctx->tex_lock);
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

int hal_wait_events(hal_ctx_t *ctx, int timeout_ms) {
    if (!ctx) return -1;
    uint32_t w = atomic_load_explicit(&ctx->ring.write_idx, memory_order_acquire);
    uint32_t r = atomic_load_explicit(&ctx->ring.read_idx, memory_order_relaxed);
    if (w != r) return 1;

    struct pollfd pfd = { .fd = ctx->wake_fd, .events = POLLIN, .revents = 0 };
    int rc = poll(&pfd, 1, timeout_ms);
    if (rc > 0) {
        uint64_t val = 0;
        ssize_t n = read(ctx->wake_fd, &val, sizeof(val));
        (void)n;
        return 1;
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
    uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire);
    uint32_t back = (active ^ 1u) & 1u;
    hal_frame_buffer_t *buf = &ctx->swap.buffers[back];
    buf->output_id = output_id;
    buf->op_count = 0;
    buf->glyph_count = 0;
    return buf;
}

void hal_commit_frame(hal_ctx_t *ctx, hal_frame_buffer_t *buf) {
    if (!ctx || !buf) return;
    uint32_t idx = (buf == &ctx->swap.buffers[1]) ? 1u : 0u;
    atomic_store_explicit(&ctx->swap.active_idx, idx, memory_order_release);
    atomic_fetch_add_explicit(&ctx->swap.commit_count, 1, memory_order_release);
    ctrl_msg_t msg = { .kind = CTRL_FRAME_COMMIT };
    push_ctrl(ctx, msg);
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
    push_ctrl(ctx, msg);
}

void hal_surface_focus(hal_ctx_t *ctx, hal_handle_t seat_id, hal_handle_t surface_id) {
    (void)seat_id;
    if (!ctx) return;
    ctrl_msg_t msg = { .kind = CTRL_SURFACE_FOCUS, .handle = surface_id };
    push_ctrl(ctx, msg);
}

void hal_surface_close(hal_ctx_t *ctx, hal_handle_t surface_id) {
    if (!ctx) return;
    ctrl_msg_t msg = { .kind = CTRL_SURFACE_CLOSE, .handle = surface_id };
    push_ctrl(ctx, msg);
}

void hal_cursor_set_shape(hal_ctx_t *ctx, hal_handle_t seat_id, uint32_t shape) {
    (void)seat_id;
    if (!ctx) return;
    ctrl_msg_t msg = { .kind = CTRL_CURSOR_SHAPE, .a = shape };
    push_ctrl(ctx, msg);
}

hal_handle_t hal_texture_create(hal_ctx_t *ctx, uint32_t width, uint32_t height, uint32_t format) {
    if (!ctx || width == 0 || height == 0) return HAL_HANDLE_NULL;
    pthread_mutex_lock(&ctx->tex_lock);
    hal_handle_t h = HAL_HANDLE_NULL;
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        if (!ctx->textures[i].in_use && !ctx->textures[i].pending_destroy) {
            struct hal_texture_slot *s = &ctx->textures[i];
            s->argb_pixels = calloc((size_t)width * (size_t)height, 4u);
            if (!s->argb_pixels) break;
            s->in_use = true;
            s->pending_destroy = false;
            s->gen++;
            s->handle = make_handle(s->gen, i);
            s->width = width;
            s->height = height;
            s->format = format;
            s->wlr_buf = NULL;
            s->dirty = true;
            h = s->handle;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    return h;
}

void hal_texture_upload_region(hal_ctx_t *ctx, hal_handle_t texture_id,
                               uint32_t x, uint32_t y, uint32_t w, uint32_t h,
                               const void *pixels, uint32_t stride) {
    if (!ctx || !pixels || w == 0 || h == 0) return;
    const uint8_t *src = pixels;
    pthread_mutex_lock(&ctx->tex_lock);
    struct hal_texture_slot *s = find_texture(ctx, texture_id);
    if (s && !s->pending_destroy && s->argb_pixels && x + w <= s->width && y + h <= s->height) {
        if (s->format == HAL_TEX_FMT_BGRA8888_PREMUL) {
            /* Zero-swizzle fast path: already premultiplied little-endian ARGB8888 (B,G,R,A) */
            size_t row_bytes = (size_t)w * 4u;
            for (uint32_t row = 0; row < h; row++) {
                const uint8_t *sr = src + (size_t)row * (size_t)stride;
                uint8_t *dr = s->argb_pixels + ((size_t)(y + row) * (size_t)s->width + (size_t)x) * 4u;
                memcpy(dr, sr, row_bytes);
            }
        } else {
            for (uint32_t row = 0; row < h; row++) {
                const uint8_t *sr = src + (size_t)row * (size_t)stride;
                uint8_t *dr = s->argb_pixels + ((size_t)(y + row) * (size_t)s->width + (size_t)x) * 4u;
                /* Convert RGBA8 (straight alpha) -> premultiplied little-endian ARGB8888 (B,G,R,A) */
                for (uint32_t col = 0; col < w; col++) {
                    uint32_t r = sr[col * 4u + 0];
                    uint32_t g = sr[col * 4u + 1];
                    uint32_t b = sr[col * 4u + 2];
                    uint32_t a = sr[col * 4u + 3];
                    dr[col * 4u + 0] = (uint8_t)((b * a + 127u) / 255u);
                    dr[col * 4u + 1] = (uint8_t)((g * a + 127u) / 255u);
                    dr[col * 4u + 2] = (uint8_t)((r * a + 127u) / 255u);
                    dr[col * 4u + 3] = (uint8_t)a;
                }
            }
        }
        s->dirty = true;
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    ctrl_msg_t msg = { .kind = CTRL_TEXTURE_REFRESH, .handle = texture_id };
    push_ctrl(ctx, msg);
}

void hal_texture_destroy(hal_ctx_t *ctx, hal_handle_t texture_id) {
    if (!ctx) return;
    bool queued = false;
    pthread_mutex_lock(&ctx->tex_lock);
    struct hal_texture_slot *s = find_texture(ctx, texture_id);
    if (s) {
        if (s->wlr_buf == NULL) {
            /* Never materialized as a wlroots buffer yet: reclaim slot immediately. */
            free(s->argb_pixels);
            s->argb_pixels = NULL;
            s->dirty = false;
            s->pending_destroy = false;
            s->in_use = false;
        } else {
            s->pending_destroy = true;
            s->dirty = false;
            queued = true;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (queued) {
        ctrl_msg_t msg = { .kind = CTRL_TEXTURE_DESTROY, .handle = texture_id };
        push_ctrl(ctx, msg);
    }
}

uint64_t hal_get_commit_count(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    return atomic_load_explicit(&ctx->swap.commit_count, memory_order_acquire);
}

int hal_clipboard_set_text(hal_ctx_t *ctx, const char *utf8, uint32_t len) {
    if (!ctx || !utf8) return -1;
    pthread_mutex_lock(&ctx->clip_lock);
    uint32_t n = len < (uint32_t)(sizeof(ctx->clip_text) - 1u)
                 ? len : (uint32_t)(sizeof(ctx->clip_text) - 1u);
    if (n > 0) memcpy(ctx->clip_text, utf8, n);
    ctx->clip_text[n] = '\0';
    ctx->clip_len = n;
    pthread_mutex_unlock(&ctx->clip_lock);

    ctrl_msg_t msg = { .kind = CTRL_CLIPBOARD_SET };
    push_ctrl(ctx, msg);
    return (int)n;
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

void hal_set_emergency_chord(hal_ctx_t *ctx, uint32_t modifiers, uint32_t keycode) {
    if (!ctx) return;
    atomic_store_explicit(&ctx->emergency_mods, modifiers, memory_order_relaxed);
    atomic_store_explicit(&ctx->emergency_keycode, keycode, memory_order_relaxed);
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

int hal_capture_rgba(hal_ctx_t *ctx, hal_handle_t output_id,
                     uint8_t *out_rgba, uint32_t max_bytes,
                     uint32_t *out_width, uint32_t *out_height) {
    if (!ctx || !out_rgba || !atomic_load(&ctx->running)) return -1;

    pthread_mutex_lock(&ctx->cap_lock);
    if (ctx->cap_dst || ctx->cap_in_progress) {
        pthread_mutex_unlock(&ctx->cap_lock);
        return -1;
    }
    ctx->cap_output = output_id;
    ctx->cap_dst = out_rgba;
    ctx->cap_max_bytes = max_bytes;
    ctx->cap_w = 0;
    ctx->cap_h = 0;
    ctx->cap_rc = -1;
    ctx->cap_done = false;
    ctx->cap_pending = true;
    pthread_mutex_unlock(&ctx->cap_lock);

    ctrl_msg_t msg = { .kind = CTRL_CAPTURE_REQUEST };
    push_ctrl(ctx, msg);

    struct timespec deadline;
    clock_gettime(CLOCK_REALTIME, &deadline);
    deadline.tv_sec += 2;

    pthread_mutex_lock(&ctx->cap_lock);
    while (!ctx->cap_done) {
        if (pthread_cond_timedwait(&ctx->cap_cond, &ctx->cap_lock, &deadline) == ETIMEDOUT && !ctx->cap_done) {
            ctx->cap_pending = false;
            ctx->cap_dst = NULL;
            while (ctx->cap_in_progress)
                pthread_cond_wait(&ctx->cap_cond, &ctx->cap_lock);
            pthread_mutex_unlock(&ctx->cap_lock);
            return -2;
        }
    }
    int rc = ctx->cap_rc;
    if (out_width) *out_width = ctx->cap_w;
    if (out_height) *out_height = ctx->cap_h;
    ctx->cap_dst = NULL;
    pthread_mutex_unlock(&ctx->cap_lock);
    return rc;
}

void hal_inject_pointer_motion(hal_ctx_t *ctx, float abs_x, float abs_y) {
    if (!ctx) return;
    ctrl_msg_t msg = { .kind = CTRL_INJECT_POINTER_MOTION, .fx = abs_x, .fy = abs_y };
    push_ctrl(ctx, msg);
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
    push_ctrl(ctx, msg);
}

void hal_inject_gesture_swipe(hal_ctx_t *ctx, uint32_t phase, uint32_t fingers,
                              float dx, float dy, uint32_t cancelled) {
    if (!ctx || phase > HAL_GESTURE_END) return;
    /* The Wayland event loop is the sole producer of this backend's ring. */
    push_ctrl(ctx, (ctrl_msg_t){.kind = CTRL_INJECT_SWIPE, .a = phase, .b = fingers,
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
    push_ctrl(ctx, msg);
}

int hal_set_xkb_options(hal_ctx_t *ctx, const char *options) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->xkb_lock);
    snprintf(ctx->xkb_options, sizeof(ctx->xkb_options), "%s", options ? options : "");
    pthread_mutex_unlock(&ctx->xkb_lock);
    ctrl_msg_t msg = { .kind = CTRL_SET_XKB_OPTIONS };
    push_ctrl(ctx, msg);
    return 0;
}
