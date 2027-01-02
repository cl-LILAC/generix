/*
 * c/hal_kms_priv.h — Internal definitions for build/libhal_kms.so
 *
 * Phase B Direct Bare-Metal Backend: DRM/KMS + GBM + EGL/GLES2/3 + libseat +
 * libinput + libxkbcommon implementing Generix c/hal.h ABI v1 with ZERO Wayland
 * and ZERO wlroots dependencies.
 *
 * Supports two runtime modes:
 *   - Bare-metal DRM/KMS (cfg->headless_p == 0): libseat + libdrm + libgbm +
 *     EGL/GLES scanout + hardware DRM cursor + libinput + udev hotplug + VRR.
 *   - Headless surfaceless EGL (cfg->headless_p != 0): offscreen FBO scanout
 *     exercising the exact same GLES compositor, Tier 0 GPU-UI shader batcher,
 *     event ring, clipboard, and glReadPixels capture without needing a VT.
 */

#ifndef GENERIX_HAL_KMS_PRIV_H
#define GENERIX_HAL_KMS_PRIV_H

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "hal.h"
#include "hal_poll.h"

#include <EGL/egl.h>
#include <EGL/eglext.h>
#include <GLES2/gl2.h>
#include <GLES2/gl2ext.h>

#include <gbm.h>
#include <libinput.h>
#include <libseat.h>
#include <libudev.h>
#include <pthread.h>
#include <stdbool.h>
#include <stdint.h>
#include <time.h>
#include <xf86drm.h>
#include <xf86drmMode.h>
#include <xkbcommon/xkbcommon.h>

#define KMS_MAX_OUTPUTS          HAL_MAX_OUTPUTS
#define KMS_MAX_TEXTURES         2048u
#define KMS_MAX_SHADERS          256u
#define KMS_MAX_FOREIGN_SURFACES 256u
#define KMS_MAX_BRIDGE_PEERS     16u
#define KMS_MAX_UNIFORMS         32u
#define KMS_MAX_CLIP_STACK       32u
#define KMS_MAX_MODES_CACHE      64u
#define KMS_MAX_CLIP_EXT_HISTORY 16u

struct kms_bridge_peer {
    bool     active;
    int      fd;
    uint32_t peer_kind;
    uint32_t capabilities;
    char     host_label[64];
};

struct kms_fb {
    int      drm_fd;
    uint32_t fb_id;
};

struct kms_output {
    bool                 in_use;
    bool                 enabled;
    bool                 dpms_on;
    bool                 announced;
    bool                 modeset_done;
    bool                 flip_pending;
    bool                 vrr_supported;
    bool                 vrr_enabled;
    bool                 hw_cursor_failed;
    bool                 use_sw_cursor;
    uint32_t             gen;
    hal_handle_t         handle;

    /* DRM/KMS hardware handles (0 in headless mode) */
    uint32_t             conn_id;
    uint32_t             crtc_id;
    uint32_t             vrr_prop_id;
    uint32_t             dpms_prop_id;
    drmModeModeInfo      mode;
    drmModeCrtcPtr       saved_crtc;

    /* Logical position (x, y) & physical mode dimensions (width, height) */
    int32_t              x;
    int32_t              y;
    uint32_t             width;
    uint32_t             height;
    uint32_t             refresh_mhz;
    float                scale;
    uint32_t             transform;

    char                 name[128];
    char                 make[128];
    char                 model[128];
    char                 serial[128];

    /* Cached connector modes for hal_probe_output & live mode switching */
    hal_output_mode_t    modes[KMS_MAX_MODES_CACHE];
    drmModeModeInfo      drm_modes[KMS_MAX_MODES_CACHE];
    uint32_t             mode_count;

    /* GBM + EGL scanout surface (bare-metal mode) */
    struct gbm_surface  *gbm_surf;
    EGLSurface           egl_surf;
    struct gbm_bo       *cur_bo;
    struct gbm_bo       *next_bo;

    /* Headless offscreen scanout FBO (headless mode) */
    GLuint               headless_fbo;
    GLuint               headless_tex;
    uint64_t             last_presented_commit;

    /* Lazy whole-output display emulation post-process FBOs (0 when :off) */
    bool                 filter_overridden;
    hal_display_filter_cfg_t filter;
    GLuint               pp_scene_fbo;
    GLuint               pp_scene_tex;
    GLuint               pp_temp_fbo[2];
    GLuint               pp_temp_tex[2];
    uint8_t              pp_temp_idx;
    bool                 pp_temp_valid;
    GLuint               pp_bloom_fbo[2];
    GLuint               pp_bloom_tex[2];
    uint32_t             pp_w;
    uint32_t             pp_h;
    uint64_t             decay_tail_until_ns;
    uint64_t             last_decay_present_ns;

    /* Hardware DRM cursor BO (64x64 ARGB8888) */
    struct gbm_bo       *cursor_bo;
    bool                 cursor_visible;
    uint32_t             cursor_shape;
    float                cursor_scale;
};

struct kms_texture_slot {
    bool                 in_use;
    bool                 is_gpu_target;
    bool                 is_bgra_premul;
    bool                 is_dmabuf;
    bool                 pending_destroy;
    bool                 dirty;
    uint32_t             gen;
    hal_handle_t         handle;
    uint32_t             width;
    uint32_t             height;
    uint32_t             format;

    /* CPU staging buffer for hal_texture_upload_region (protected by tex_lock) */
    uint8_t             *cpu_pixels;
    uint32_t             dirty_x0;
    uint32_t             dirty_y0;
    uint32_t             dirty_x1;
    uint32_t             dirty_y1;

    /* GLES resources (owned exclusively by render thread) */
    GLuint               gl_tex;        /* active scanout texture (for GPU targets, == gpu_tex[gpu_active]) */
    GLuint               gl_fbo;        /* active FBO (for GPU targets, == gpu_fbo[gpu_active]) */
    GLuint               gpu_tex[2];    /* ping-pong RGBA textures for tear-free GPU-UI / shader targets */
    GLuint               gpu_fbo[2];    /* ping-pong FBOs matching gpu_tex[0..1] */
    uint8_t              gpu_active;    /* index (0 or 1) currently published to compositor */
    EGLImageKHR          egl_image;
    int                  dmabuf_fd;
};

struct kms_shader_slot {
    bool                 in_use;
    bool                 is_ui_pipeline;
    uint32_t             gen;
    hal_handle_t         handle;
    GLuint               program;
    GLint                u_resolution;
    GLint                u_time;
    GLint                u_scale;
    GLint                u_ui_env;
    GLint                u_ui_ptr;
    GLint                u_atlas;
    /* Small cached uniform name -> location table */
    char                 ucache_names[KMS_MAX_UNIFORMS][64];
    GLint                ucache_locs[KMS_MAX_UNIFORMS];
    uint32_t             ucache_count;
};

enum kms_gl_op {
    KMS_GL_OP_NONE = 0,
    KMS_GL_OP_SHADER_CREATE,
    KMS_GL_OP_SHADER_DESTROY,
    KMS_GL_OP_TARGET_CREATE,
    KMS_GL_OP_SHADER_RENDER,
    KMS_GL_OP_IMPORT_DMABUF,
    KMS_GL_OP_CREATE_PIPELINE,
    KMS_GL_OP_UPLOAD_ATLAS,
    KMS_GL_OP_DRAW_UI_BATCH,
    KMS_GL_OP_CAPTURE_RGBA,
    KMS_GL_OP_DESTROY_TEX,
    KMS_GL_OP_APPLY_OUTPUT_CONFIG,
    KMS_GL_OP_SET_OUTPUT_POWER
};

struct kms_gl_req {
    enum kms_gl_op              op;
    bool                        done;
    int                         out_rc;
    hal_handle_t                out_handle;
    uint32_t                    out_u32;
    uint32_t                    out_w;
    uint32_t                    out_h;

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

    hal_handle_t                output_id;
    uint8_t                    *capture_out;
    uint32_t                    capture_cap;

    const hal_output_config_t  *output_heads;
    uint32_t                    output_head_count;
    int                         power_on;
};

struct hal_ctx {
    hal_config_t                cfg;
    char                        display_name[64];

    /* Shared lock-free ABI v1 buffers */
    hal_event_ring_t            ring;
    hal_frame_swap_t            swap;
    int                         wake_fd;
    int                         cmd_fd;          /* wakes render/DRM thread */

    /* Threading & lifecycle */
    pthread_t                   render_thread;
    bool                        thread_started;
    _Atomic bool                running;
    _Atomic bool                seat_active;
    _Atomic bool                render_ready;
    _Atomic bool                render_failed;

    /* DRM + GBM + libseat + udev */
    struct libseat             *seat;
    int                         seat_fd;
    int                         drm_fd;
    int                         drm_dev_id;
    struct gbm_device          *gbm_dev;
    struct udev                *udev;
    struct udev_monitor        *udev_mon;
    int                         udev_fd;

    /* libinput + XKB */
    struct libinput            *li;
    int                         li_fd;
    struct xkb_context         *xkb_ctx;
    struct xkb_keymap          *xkb_keymap;
    struct xkb_state           *xkb_state;
    pthread_mutex_t             input_lock;
    uint32_t                    modifiers;
    uint32_t                    kb_leds;
    float                       pointer_x;
    float                       pointer_y;
    uint32_t                    cursor_shape;
    uint32_t                    input_grab;
    uint32_t                    emergency_mods;
    uint32_t                    emergency_keycode;
    int                         repeat_rate_hz;
    int                         repeat_delay_ms;
    char                        xkb_layout[64];
    char                        xkb_variant[64];
    char                        xkb_options[128];

    /* libinput touchpad / pointer policy */
    int                         tp_tap;
    int                         tp_natural_scroll;
    int                         tp_dwt;
    double                      ptr_accel_speed;
    int                         ptr_accel_flat;
    int                         ptr_left_handed;

    /* EGL + GLES shared context */
    EGLDisplay                  egl_dpy;
    EGLContext                  egl_ctx;
    EGLConfig                   egl_cfg;
    uint32_t                    gbm_format;
    bool                        egl_surfaceless_p;
    _Atomic bool                shader_supported;
    _Atomic int                 gles_version;    /* 2 or 3 */

    /* Built-in GLES scene compositor pipelines */
    GLuint                      prog_rect;
    GLint                       rect_u_res;
    GLint                       rect_u_rect;
    GLint                       rect_u_fill;
    GLint                       rect_u_border;
    GLint                       rect_u_bw;
    GLint                       rect_u_xform;

    GLuint                      prog_quad;
    GLint                       quad_u_res;
    GLint                       quad_u_rect;
    GLint                       quad_u_uv;
    GLint                       quad_u_tex;
    GLint                       quad_u_bgra;
    GLint                       quad_u_xform;

    GLuint                      unit_quad_vbo;
    GLuint                      ui_inst_vbo;
    float                      *ui_gles2_buf;
    uint32_t                    ui_gles2_cap;
    float                       ui_env[4];
    float                       ui_ptr[4];

    /* Whole-output display emulation post-process state (0=bypass) */
    hal_display_filter_cfg_t    disp_cfg;
    _Atomic uint32_t            disp_gen;
    _Atomic bool                disp_dirty;
    GLuint                      prog_disp_light;
    GLuint                      prog_disp_full;
    GLuint                      prog_disp_temporal;
    GLuint                      prog_disp_blur;
    bool                        disp_progs_tried;

    /* Synchronized GL request mailbox (Lisp -> render thread) */
    pthread_mutex_t             gl_lock;
    pthread_cond_t              gl_cond;
    bool                        gl_online;
    struct kms_gl_req          *gl_req;

    /* Outputs, textures, shaders */
    pthread_mutex_t             out_lock;
    struct kms_output           outputs[KMS_MAX_OUTPUTS];
    uint32_t                    output_gen;

    pthread_mutex_t             tex_lock;
    struct kms_texture_slot     textures[KMS_MAX_TEXTURES];
    uint32_t                    tex_gen;

    struct kms_shader_slot      shaders[KMS_MAX_SHADERS];
    uint32_t                    shader_gen;

    uint64_t                    last_applied_commit;
    uint64_t                    frame_seq;
    _Atomic uint32_t            pending_cursor_shape;
    _Atomic bool                cursor_dirty;
    _Atomic bool                sw_cursor_active;
    bool                        sw_cursor_forced;
    GLuint                      sw_cursor_tex;
    uint32_t                    sw_cursor_shape;
    float                       sw_cursor_scale;

    /* In-process clipboard (text + binary MIME) + external bridge history */
    pthread_mutex_t             clip_lock;
    char                        clip_text[65536];
    uint32_t                    clip_text_len;
    char                        clip_mime[128];
    uint8_t                    *clip_data;
    uint32_t                    clip_data_len;
    bool                        clip_ext_enabled;
    char                       *clip_ext_history[KMS_MAX_CLIP_EXT_HISTORY];
    uint32_t                    clip_ext_count;

    /* Out-of-process multi-peer foreign-surface bridge server (Phase C + GXBR v2, zero Wayland!) */
    int                         bridge_listen_fd;
    struct kms_bridge_peer      bridge_peers[KMS_MAX_BRIDGE_PEERS];
    char                        bridge_sock_path[256];
    char                        bridge_wayland_display[64];
    char                        bridge_xwayland_display[64];
    int                         xw_scale_native;
    pthread_mutex_t             foreign_lock;
    uint32_t                    foreign_gen;
    int                         focused_foreign_peer_idx;
    uint32_t                    focused_foreign_bridge_id;
    int                         hovered_foreign_peer_idx;
    uint32_t                    hovered_foreign_bridge_id;
    int                         pressed_foreign_peer_idx;
    uint32_t                    pressed_foreign_bridge_id;
    uint32_t                    pressed_buttons_mask;
    struct kms_foreign_surface *foreign_surfaces; /* heap array [KMS_MAX_FOREIGN_SURFACES] */
    _Atomic bool                foreign_repaint_pending;
};

struct kms_foreign_surface {
    bool         in_use;
    bool         pending_destroy;
    bool         is_popup;
    bool         has_buffer;
    bool         buffer_is_dmabuf;
    bool         buffer_opaque;
    bool         dirty;
    bool         pointer_locked;
    int          peer_idx;
    uint32_t     gen;
    hal_handle_t handle;
    uint32_t     bridge_id;
    uint32_t     parent_bridge_id;
    int32_t      popup_rel_x;
    int32_t      popup_rel_y;
    uint32_t     buf_w;
    uint32_t     buf_h;
    uint32_t     logical_w;
    uint32_t     logical_h;

    /* Pending zero-copy multi-plane DMA-BUF import (render thread imports & closes fds) */
    uint32_t     pending_dmabuf_n_planes;
    int          pending_dmabuf_fds[4];
    uint32_t     pending_dmabuf_w;
    uint32_t     pending_dmabuf_h;
    uint32_t     pending_dmabuf_fmt;
    uint32_t     pending_dmabuf_strides[4];
    uint32_t     pending_dmabuf_offsets[4];
    uint64_t     pending_dmabuf_mod;

    /* Zero-socket-copy memfd SHM mapping (reused across frames!) */
    int          shm_fd;
    uint8_t     *shm_map;
    size_t       shm_size;
    uint32_t     shm_stride;
    uint32_t     shm_w;
    uint32_t     shm_h;

    /* GLES resources (owned exclusively by render thread) */
    GLuint       gl_tex;
    EGLImageKHR  egl_image;

    /* Last composited desktop rectangle (for reverse-painter pointer hit-testing) */
    bool         placed;
    float        place_x;
    float        place_y;
    float        place_w;
    float        place_h;
    uint32_t     place_z;
    bool         pos_sent;
    int32_t      last_sent_x;
    int32_t      last_sent_y;
};

static inline uint64_t kms_monotonic_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000ULL + (uint64_t)ts.tv_nsec;
}

/* The default and overrides share out_lock with the output lifecycle.
 * Rendering, temporal scheduling and input must see the same selection. */
static inline const hal_display_filter_cfg_t *
kms_output_filter(const hal_ctx_t *ctx, const struct kms_output *out) {
    return out->filter_overridden ? &out->filter : &ctx->disp_cfg;
}

static inline hal_handle_t kms_make_handle(uint32_t gen, uint32_t idx) {
    return (((uint64_t)gen) << 32) | (uint64_t)(idx + 1u);
}

static inline uint32_t kms_handle_index(hal_handle_t h) {
    uint32_t idx1 = (uint32_t)(h & 0xFFFFFFFFu);
    return idx1 > 0 ? (idx1 - 1u) : UINT32_MAX;
}

static inline uint32_t kms_handle_gen(hal_handle_t h) {
    return (uint32_t)(h >> 32);
}

static inline void kms_output_logical_size(const struct kms_output *o,
                                           uint32_t *out_w, uint32_t *out_h) {
    float sc = (o && o->scale > 0.1f) ? o->scale : 1.0f;
    uint32_t pw = o ? o->width : 0u;
    uint32_t ph = o ? o->height : 0u;
    if (o && (o->transform & 1u)) {
        uint32_t tmp = pw; pw = ph; ph = tmp;
    }
    uint32_t lw = pw ? (uint32_t)((float)pw / sc + 0.5f) : 0u;
    uint32_t lh = ph ? (uint32_t)((float)ph / sc + 0.5f) : 0u;
    if (out_w) *out_w = lw ? lw : 1u;
    if (out_h) *out_h = lh ? lh : 1u;
}

/* Shared ring/wake & libseat device helpers (hal_kms.c) */
void kms_push_event(hal_ctx_t *ctx, const hal_event_t *ev);
void kms_ring_push_string(hal_ctx_t *ctx, const char *s, uint32_t *out_off, uint32_t *out_len);
void kms_wake_render_thread(hal_ctx_t *ctx);
bool kms_gl_submit_req(hal_ctx_t *ctx, struct kms_gl_req *req);
int  kms_seat_open_dev(hal_ctx_t *ctx, const char *path);
void kms_seat_close_dev(hal_ctx_t *ctx, int fd);
void kms_get_desktop_bounds(hal_ctx_t *ctx, float *min_x, float *min_y, float *max_x, float *max_y);
int  kms_apply_output_config_on_render_thread(hal_ctx_t *ctx,
                                              const hal_output_config_t *heads, uint32_t count);
int  kms_set_output_power_on_render_thread(hal_ctx_t *ctx, hal_handle_t output_id, int on);
void kms_wake_outputs_if_blanked(hal_ctx_t *ctx);

/* GLES compositor & shader engine (hal_kms_gl.c) */
bool kms_gl_init(hal_ctx_t *ctx);
void kms_gl_shutdown(hal_ctx_t *ctx);
EGLSurface kms_gl_create_window_surface(hal_ctx_t *ctx, struct gbm_surface *gbm_surf);
bool kms_gl_activate_first_output(hal_ctx_t *ctx);
bool kms_gl_create_headless_output(hal_ctx_t *ctx, struct kms_output *out, uint32_t w, uint32_t h);
void kms_gl_destroy_headless_output(hal_ctx_t *ctx, struct kms_output *out);
void kms_gl_destroy_output_postprocess(hal_ctx_t *ctx, struct kms_output *out);
void kms_warp_pointer_for_display(hal_ctx_t *ctx, float in_x, float in_y, float *out_x, float *out_y);
void kms_gl_sync_textures(hal_ctx_t *ctx);
void kms_gl_sync_foreign_surfaces(hal_ctx_t *ctx);
void kms_gl_destroy_foreign_gl(hal_ctx_t *ctx, struct kms_foreign_surface *fs);
void kms_gl_render_output(hal_ctx_t *ctx, struct kms_output *out, const hal_frame_buffer_t *fb);
void kms_gl_exec_req(hal_ctx_t *ctx, struct kms_gl_req *req);

/* Input, libseat & XKB (hal_kms_input.c) */
bool kms_input_init(hal_ctx_t *ctx);
void kms_input_shutdown(hal_ctx_t *ctx);
void kms_input_dispatch(hal_ctx_t *ctx);
void kms_input_on_seat_active(hal_ctx_t *ctx, bool active);
void kms_input_apply_xkb(hal_ctx_t *ctx);
void kms_input_apply_pointer_policy(hal_ctx_t *ctx);
void kms_input_sync_leds(hal_ctx_t *ctx);
void kms_cursor_paint_pixels(uint32_t *argb_64x64, uint32_t shape, float scale);
void kms_cursor_render_bo(struct gbm_bo *bo, uint32_t shape, float scale);

/* Out-of-process multi-peer foreign-surface bridge server (hal_kms_bridge.c) */
bool kms_bridge_init(hal_ctx_t *ctx);
void kms_bridge_shutdown(hal_ctx_t *ctx);
void kms_bridge_accept(hal_ctx_t *ctx);
void kms_bridge_dispatch_peer(hal_ctx_t *ctx, int peer_idx);
void kms_bridge_disconnect_peer(hal_ctx_t *ctx, int peer_idx);
void kms_bridge_disconnect_all(hal_ctx_t *ctx);
void kms_bridge_send_output_info(hal_ctx_t *ctx);
void kms_bridge_send_surface_position(hal_ctx_t *ctx, int peer_idx,
                                      uint32_t bridge_id, int32_t x, int32_t y,
                                      uint32_t z_order);
void kms_bridge_forward_key(hal_ctx_t *ctx, uint32_t keycode, uint32_t keysym,
                            uint32_t modifiers, uint32_t state);
void kms_bridge_forward_pointer_motion(hal_ctx_t *ctx, float abs_x, float abs_y);
void kms_bridge_sync_hover(hal_ctx_t *ctx);
void kms_bridge_forward_pointer_rel(hal_ctx_t *ctx, float dx, float dy,
                                    float unaccel_dx, float unaccel_dy);
void kms_bridge_forward_pointer_button(hal_ctx_t *ctx, uint32_t button, uint32_t state,
                                       uint32_t modifiers);
void kms_bridge_forward_pointer_axis(hal_ctx_t *ctx, uint32_t source, int32_t discrete,
                                     float dx, float dy);
void kms_bridge_forward_clipboard_text(hal_ctx_t *ctx, const char *utf8, uint32_t len);
void kms_bridge_forward_clipboard_data(hal_ctx_t *ctx, const char *mime_type,
                                       const uint8_t *data, uint32_t len);
void kms_bridge_forward_xkb(hal_ctx_t *ctx);
void kms_bridge_forward_xwayland_scale(hal_ctx_t *ctx, int native_p);
const char *hal_kms_get_bridge_socket(hal_ctx_t *ctx);

#endif /* GENERIX_HAL_KMS_PRIV_H */
