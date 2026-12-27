#ifndef GENERIX_HAL_WLROOTS_PRIV_H
#define GENERIX_HAL_WLROOTS_PRIV_H

#include "hal.h"
#include <linux/input-event-codes.h>
#include <pthread.h>
#include <time.h>
#include <wayland-server-protocol.h>
#include <wayland-server-core.h>
#include <wlr/util/box.h>

#define MAX_OUTPUTS  HAL_MAX_OUTPUTS
#define MAX_SURFACES 256u
#define MAX_TEXTURES 512u
#define MAX_SHADERS  256u
#define MAX_CTRL_Q   2048u

#define HAL_RETAINED_RECT_SOFT_CAP 256u
#define HAL_RETAINED_QUAD_SOFT_CAP 128u

struct wlr_buffer;
struct wlr_scene_rect;
struct wlr_scene_buffer;
struct hal_wlr_buffer;

/* --------------------------------------------------------------------------
 * Control Commands (Tier 1 Lisp -> Tier 0 wl_event_loop)
 * -------------------------------------------------------------------------- */
typedef enum ctrl_kind {
    CTRL_NONE = 0,
    CTRL_SURFACE_CONFIGURE,
    CTRL_SURFACE_FOCUS,
    CTRL_TAP_NAVIGATION_KEY,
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
    CTRL_CLIPBOARD_SET_DATA,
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
    bool                     xw_commit_bound;
    bool                     xw_popup; /* management policy for this map */
    struct wl_listener       xw_geometry;
    struct wl_listener       xw_override;
    struct wl_listener       xw_type;
    struct wl_listener       xw_focus_in;
    bool                     client_decorated;
    struct wl_listener       set_decorations;
    uint32_t                 last_buf_w;
    uint32_t                 last_buf_h;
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
    uint8_t               *argb_pixels;     /* Protected by tex_lock */
    struct hal_wlr_buffer *wlr_buf;         /* Active buffer alias (wlr_bufs[active_buf]), Tier 0 */
    struct hal_wlr_buffer *wlr_bufs[2];     /* Ping-pong buffer pool, owned by Tier 0 */
    int                    active_buf;      /* 0 or 1: active slot in wlr_bufs[] */
    bool                   buf_dirty[2];    /* Per-buffer dirty flag since last sync, Tier 0 */
    uint32_t               buf_dirty_x0[2]; /* Per-buffer accumulated dirty bounds */
    uint32_t               buf_dirty_y0[2];
    uint32_t               buf_dirty_x1[2];
    uint32_t               buf_dirty_y1[2];
    bool                   dirty;           /* Protected by tex_lock */
    bool                   dirty_box_valid; /* Protected by tex_lock */
    uint32_t               dirty_x0;        /* Protected by tex_lock */
    uint32_t               dirty_y0;        /* Protected by tex_lock */
    uint32_t               dirty_x1;        /* Protected by tex_lock */
    uint32_t               dirty_y1;        /* Protected by tex_lock */
    bool                   is_gpu_target;   /* True for FBO-backed Tier 0 shader target */
    struct wlr_buffer     *gpu_bufs[2];     /* Ping-pong GPU buffers, owned by Tier 0 */
    struct wlr_buffer     *gpu_current_buf; /* Currently active GPU buffer for scene scanout */
    int                    gpu_active;      /* 0 or 1: active slot in gpu_bufs[] */
    bool                   gpu_dirty;       /* Set by hal_shader_render; cleared on refresh */
};

#define HAL_SHADER_MAX_CACHED_UNIFS 32u

struct hal_shader_unif_cache_entry {
    const char *ptr_hint;
    char        name[64];
    int32_t     loc;
};

struct hal_shader_slot {
    bool                               in_use;
    uint32_t                           gen;
    hal_handle_t                       handle;
    uint32_t                           program;      /* GLuint shader program (Tier 0 only) */
    int32_t                            u_resolution;
    int32_t                            u_time;
    int32_t                            u_scale;
    uint32_t                           unif_cache_count;
    struct hal_shader_unif_cache_entry unif_cache[HAL_SHADER_MAX_CACHED_UNIFS];
};

typedef enum hal_shader_op {
    SHADER_OP_NONE = 0,
    SHADER_OP_CREATE,
    SHADER_OP_DESTROY,
    SHADER_OP_TARGET_CREATE,
    SHADER_OP_RENDER,
    SHADER_OP_IMPORT_DMABUF,
    SHADER_OP_CREATE_PIPELINE,
    SHADER_OP_UPLOAD_ATLAS,
    SHADER_OP_DRAW_UI_BATCH
} hal_shader_op_t;

struct hal_shader_req {
    hal_shader_op_t             op;
    const char                 *vert_glsl;
    const char                 *frag_glsl;
    char                       *err_buf;
    uint32_t                    err_cap;
    hal_handle_t                shader_id;
    hal_handle_t                target_tex_id;
    uint32_t                    width;
    uint32_t                    height;
    float                       time_sec;
    float                       scale;
    const hal_shader_uniform_t *uniforms;
    uint32_t                    uniform_count;
    int                         dmabuf_fd;
    uint32_t                    drm_format;
    uint32_t                    stride;
    uint32_t                    offset;
    uint64_t                    modifier;
    uint32_t                    atlas_tex;
    const uint8_t              *atlas_pixels;
    const float                *ui_instances;
    uint32_t                    ui_count;
    uint32_t                    ui_flags;
    float                       clear_rgba[4];
    hal_handle_t                out_handle;
    uint32_t                    out_u32;
    int                         out_rc;
};

struct hal_tex_update {
    hal_handle_t           tex_handle;
    struct wlr_buffer     *prev_buf;     /* Previously active buffer (not dropped unless in drop_bufs) */
    struct wlr_buffer     *new_buf;      /* Newly active buffer */
    struct wlr_buffer     *drop_bufs[2]; /* Displaced/destroyed buffers to drop outside tex_lock */
    uint8_t               *old_pixels;   /* Destroyed argb_pixels to free outside tex_lock */
    uint32_t               dx0, dy0, dx1, dy1;
    uint32_t               width, height;
    bool                   dirty_box_valid;
    bool                   destroyed;
};

struct hal_retained_rect {
    struct wlr_scene_rect *rect;
    int                    x, y, w, h;
    float                  rgba[4];
    bool                   used;
};

struct hal_retained_quad {
    struct wlr_scene_buffer *sbuf;
    hal_handle_t             tex_handle;
    struct wlr_buffer       *attached_buf;
    int                      x, y, w, h;
    float                    opacity;
    bool                     used;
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

/* End events omit the finger count. Keep it on the originating pointer
 * so simultaneous gestures on different touchpads cannot overwrite it. */
struct hal_touchpad {
    hal_ctx_t *ctx;
    struct wl_list tap_link;
    struct libinput_device *tap_device; /* borrowed until pointer destroy */
    uint32_t swipe_fingers, pinch_fingers;
    struct wl_listener swipe_begin, swipe_update, swipe_end;
    struct wl_listener pinch_begin, pinch_update, pinch_end;
    struct wl_listener destroy;
};

struct output_request {
    const hal_output_config_t *heads;
    hal_output_info_t *info;
    hal_output_mode_t *modes;
    hal_handle_t target_id;
    uint32_t index, count;
    int power_op; /* 0 = none, 1 = set_power, 2 = get_power */
    int power_on;
    int result;
};

#define MAX_CLIP_HISTORY 8u

struct hal_ctx {
    struct wl_list touchpads; /* Wayland thread only */
    _Atomic bool tap_enabled, natural_scroll_enabled, dwt_enabled;
    _Atomic bool pointer_accel_flat, pointer_left_handed, tap_update_pending;
    _Atomic int pointer_accel_micro; /* clamped [-1000000, 1000000] = [-1.0, 1.0] */
    _Atomic int kb_repeat_rate;      /* clamped [5, 120] Hz */
    _Atomic int kb_repeat_delay;     /* clamped [100, 1500] ms */
    _Atomic bool kb_repeat_update_pending;
    _Atomic bool xw_native_scale, xw_scale_update_pending;
    float xw_scale; /* Wayland thread only: 1.0f when :scaled, max output scale when :native */
    struct wl_global *xdg_output_global;
    struct wl_list xdg_outputs; /* Wayland thread only: hal_xdg_output_res.link */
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
    _Atomic bool     tex_refresh_pending;
    _Atomic bool     frame_commit_pending;

    /* Frame swap reader synchronization & snapshot (eliminates double-buffer race) */
    pthread_mutex_t  swap_lock;
    hal_draw_op_t    frame_ops_snap[HAL_MAX_DRAW_OPS]; /* Owned by Tier 0 thread */

    /* Texture pixel upload lock & Tier 0 update scratch */
    pthread_mutex_t  tex_lock;
    struct hal_tex_update tex_updates[MAX_TEXTURES];   /* Owned by Tier 0 thread */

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

    /* Persistent retained transient scene node pools (Tier 0 thread only) */
    struct hal_retained_rect    *retained_rects;
    uint32_t                     retained_rect_count;
    uint32_t                     retained_rect_cap;
    struct hal_retained_quad    *retained_quads;
    uint32_t                     retained_quad_count;
    uint32_t                     retained_quad_cap;
    bool                         bg_color_valid;
    float                        bg_color[4];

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
    char                         xkb_layout[64];
    char                         xkb_variant[64];
    char                         xkb_options[256];
    struct wl_event_source      *ctrl_source;
    struct wl_event_source      *headless_timer;

    /* Bidirectional Wayland clipboard (wlr_data_device) */
    pthread_mutex_t              clip_lock;
    uint64_t                     clip_generation;
    struct wlr_data_source      *clip_pending; /* private until handed to the seat */
    struct wl_list               clip_writes;  /* Wayland thread only */
    struct wl_listener           clip_destroy; /* foreign text source only */
    uint64_t                     clip_read_generation;
    bool                         clip_history_enabled;
    bool                         clip_read_collect;
    unsigned                     clip_history_count;
    char                        *clip_history[MAX_CLIP_HISTORY];
    char                         clip_text[65536];
    uint32_t                     clip_len;
    char                         clip_mime[128];
    uint8_t                     *clip_data;
    uint32_t                     clip_data_len;
    struct wl_event_source      *clip_read_source;
    int                          clip_read_fd;
    char                         clip_read_buf[65536];
    uint32_t                     clip_read_len;

    struct hal_output_slot       outputs[MAX_OUTPUTS];
    struct hal_surface_slot      surfaces[MAX_SURFACES];
    struct hal_texture_slot      textures[MAX_TEXTURES];
    hal_handle_t                 primary_seat;
    uint64_t                     last_applied_commit;

    /* Tier 0 GPU shader pipeline (GLES2-gated, serviced on wlr_thread) */
    _Atomic bool                 shader_supported;
    bool                         shader_online;   /* Protected by shader_lock */
    pthread_mutex_t              shader_lock;
    pthread_cond_t               shader_cond;
    struct hal_shader_req       *shader_req;      /* Protected by shader_lock */
    uint32_t                     shader_quad_vbo; /* GLuint VBO (Tier 0 only) */
    uint32_t                     shader_ui_quad_vbo;
    uint32_t                     shader_ui_inst_vbo;
    float                       *shader_ui_gles2_buf;
    uint32_t                     shader_ui_gles2_cap;
    float                        shader_ui_env[4]; /* (pointer_x, pointer_y, mat_mode, mat_strength) */
    float                        shader_ui_ptr[4]; /* (ptr_style, ptr_radius_px, ptr_intensity, flags) */
    _Atomic bool                 shader_gles3;    /* GLES >= 3.0 detected on Tier 0 */
    struct hal_shader_slot       shaders[MAX_SHADERS];
};

static inline uint64_t monotonic_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
}

static inline hal_handle_t make_handle(uint32_t gen, uint32_t idx) {
    return (((uint64_t)gen) << 32) | (uint64_t)(idx + 1u);
}

static inline uint32_t handle_index(hal_handle_t h) {
    uint32_t idx1 = (uint32_t)(h & 0xFFFFFFFFu);
    return idx1 > 0 ? (idx1 - 1u) : UINT32_MAX;
}

static inline uint32_t handle_gen(hal_handle_t h) {
    return (uint32_t)(h >> 32);
}

static inline int hal_roundf_int(float f) {
    return (int)(f >= 0.0f ? (f + 0.5f) : (f - 0.5f));
}

static inline int hal_scale_to_xw(int v, float s) {
    if (s <= 1.001f) return v;
    return hal_roundf_int((float)v * s);
}

static inline int hal_scale_from_xw(int v, float s) {
    if (s <= 1.001f) return v;
    return hal_roundf_int((float)v / s);
}

static inline int hal_scale_dim_to_xw(int v, float s) {
    if (v <= 0) return 0;
    int r = hal_scale_to_xw(v, s);
    return r > 0 ? r : 1;
}

static inline int hal_scale_dim_from_xw(int v, float s) {
    if (v <= 0) return 0;
    int r = hal_scale_from_xw(v, s);
    return r > 0 ? r : 1;
}

/* Cross-unit interfaces of the wlroots backend, outside the public HAL ABI. */
#pragma GCC visibility push(hidden)

/* Scene rendering and readback */
void hal_priv_render_output_slot(struct hal_output_slot *oslot);
int hal_priv_on_headless_timer(void *data);
void hal_priv_drop_scene_buffers(hal_ctx_t *ctx);
void hal_priv_refresh_textures(hal_ctx_t *ctx);
void hal_priv_handle_frame_commit(hal_ctx_t *ctx);
void hal_priv_scene_command(hal_ctx_t *ctx, ctrl_msg_t msg);
struct wlr_buffer *hal_priv_find_texture_buffer(hal_ctx_t *ctx, hal_handle_t h);

/* Tier 0 GPU shader pipeline (c/hal_shader.c) */
void hal_priv_shader_init(hal_ctx_t *ctx);
void hal_priv_shader_service(hal_ctx_t *ctx);
void hal_priv_shader_cleanup(hal_ctx_t *ctx);

/* Output discovery and configuration */
void hal_priv_on_new_output(struct wl_listener *listener, void *data);
void hal_priv_service_output_request(hal_ctx_t *ctx);
void hal_priv_init_output_manager(hal_ctx_t *ctx);
void hal_priv_init_xdg_output(hal_ctx_t *ctx);
void hal_priv_send_xdg_outputs(hal_ctx_t *ctx);

/* Foreign window protocols */
void hal_priv_on_xdg_activation_request(struct wl_listener *listener, void *data);
void hal_priv_init_xdg_shell(hal_ctx_t *ctx);
void hal_priv_init_xwayland(hal_ctx_t *ctx);
void hal_priv_update_xw_scale(hal_ctx_t *ctx);
void hal_priv_surface_command(hal_ctx_t *ctx, ctrl_msg_t msg);

/* Seat, input devices and clipboard */
void hal_priv_on_session_active(struct wl_listener *listener, void *data);
struct wlr_data_source *hal_priv_clip_source(const char *mime, const void *bytes, uint32_t len);
void hal_priv_clear_clip_locked(hal_ctx_t *ctx);
void hal_priv_init_clipboard(hal_ctx_t *ctx);
void hal_priv_stop_watching_clip(hal_ctx_t *ctx);
void hal_priv_cancel_clip_writes(hal_ctx_t *ctx);
void hal_priv_update_touchpads(hal_ctx_t *ctx);
void hal_priv_update_keyboard_repeat(hal_ctx_t *ctx);
void hal_priv_init_seat(hal_ctx_t *ctx);
void hal_priv_input_command(hal_ctx_t *ctx, ctrl_msg_t msg);

/* Event ring and control queue */
void hal_priv_ring_push_string(hal_event_ring_t *ring, const char *s,
                              uint32_t *out_off, uint32_t *out_len);
bool hal_priv_ring_push_event(hal_ctx_t *ctx, const hal_event_t *ev);
void hal_priv_signal_ctrl(hal_ctx_t *ctx);
bool hal_priv_push_ctrl(hal_ctx_t *ctx, ctrl_msg_t msg);
struct hal_surface_slot *hal_priv_find_surface(hal_ctx_t *ctx, hal_handle_t h);

#pragma GCC visibility pop

#endif
