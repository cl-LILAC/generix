#ifndef LISP_DE_HAL_H
#define LISP_DE_HAL_H

#include <stdatomic.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

#define HAL_ABI_VERSION          1u
#define HAL_MAGIC                0x4C444548u /* "LDEH" */

#define HAL_EVENT_RING_CAPACITY  4096u       /* Must be power of 2 */
#define HAL_EVENT_RING_MASK      (HAL_EVENT_RING_CAPACITY - 1u)
#define HAL_STRING_ARENA_SIZE    65536u      /* Ring-backed UTF-8 pool; no per-event malloc */

#define HAL_MAX_DRAW_OPS         4096u
#define HAL_MAX_GLYPHS           16384u

/* 64-bit generational opaque handle: low 32 bits = index, high 32 bits = generation */
typedef uint64_t hal_handle_t;
#define HAL_HANDLE_NULL          ((hal_handle_t)0)

/* --------------------------------------------------------------------------
 * Event Types (Tier 0 -> Tier 1)
 * -------------------------------------------------------------------------- */
typedef enum hal_event_kind {
    HAL_EV_NONE            = 0,
    HAL_EV_OUTPUT_ADDED    = 1,
    HAL_EV_OUTPUT_CHANGED  = 2,
    HAL_EV_OUTPUT_REMOVED  = 3,
    HAL_EV_FRAME_TICK      = 4,

    HAL_EV_KEY             = 16,
    HAL_EV_POINTER_MOTION  = 17,
    HAL_EV_POINTER_BUTTON  = 18,
    HAL_EV_POINTER_AXIS    = 19,
    HAL_EV_GESTURE_SWIPE   = 20,
    HAL_EV_GESTURE_PINCH   = 21,

    HAL_EV_SURFACE_MAP     = 32,
    HAL_EV_SURFACE_UNMAP   = 33,
    HAL_EV_SURFACE_COMMIT  = 34,
    HAL_EV_SURFACE_META    = 35,
    HAL_EV_SURFACE_REQUEST = 36,

    HAL_EV_EMERGENCY_RESET = 255
} hal_event_kind_t;

typedef enum hal_gesture_phase {
    HAL_GESTURE_BEGIN, HAL_GESTURE_UPDATE, HAL_GESTURE_END
} hal_gesture_phase_t;

typedef enum hal_key_state {
    HAL_KEY_RELEASED = 0,
    HAL_KEY_PRESSED  = 1,
    HAL_KEY_REPEAT   = 2
} hal_key_state_t;

typedef enum hal_surface_kind {
    HAL_SURFACE_TOPLEVEL = 1,
    HAL_SURFACE_POPUP    = 2
} hal_surface_kind_t;

typedef enum hal_surface_request_kind {
    HAL_REQ_MOVE       = 1,
    HAL_REQ_RESIZE     = 2,
    HAL_REQ_MAXIMIZE   = 3,
    HAL_REQ_FULLSCREEN = 4,
    HAL_REQ_CLOSE      = 5,
    HAL_REQ_ACTIVATE   = 6
} hal_surface_request_kind_t;

/* Fixed 64-byte event record (single cache line, zero heap pointers) */
typedef struct hal_event {
    uint32_t     kind;      /* offset 0  */
    uint32_t     flags;     /* offset 4  */
    uint64_t     time_ns;   /* offset 8  */
    hal_handle_t target;    /* offset 16 (output_id, seat_id, or surface_id) */
    union {
        struct {
            int32_t  x;
            int32_t  y;
            uint32_t width;
            uint32_t height;
            uint32_t refresh_mhz;
            uint32_t scale_fp;    /* 16.16 fixed-point HiDPI scale */
        } output;
        struct {
            uint64_t frame_seq;
            uint64_t present_time_ns;
            uint64_t next_deadline_ns;
        } frame;
        struct {
            uint32_t keycode;
            uint32_t keysym;
            uint32_t modifiers;
            uint32_t state;
        } key;
        struct {
            float dx;
            float dy;
            float abs_x;
            float abs_y;
        } pointer_motion;
        struct {
            uint32_t button;
            uint32_t state;
            uint32_t modifiers;
        } pointer_button;
        struct {
            uint32_t source;
            int32_t  discrete;
            float    dx;
            float    dy;
        } pointer_axis;
        struct {
            uint32_t phase, fingers, cancelled; /* hal_gesture_phase_t; cancelled is 0/1 */
            float dx, dy;                       /* delta since the previous update */
            float scale, rotation;              /* scale since begin, clockwise delta in degrees */
        } gesture;
        struct {
            hal_handle_t parent;
            uint32_t kind;
            uint32_t init_w;
            uint32_t init_h;
            uint32_t app_id_off;
            uint32_t app_id_len;
            uint32_t title_off;
            uint32_t title_len;
        } surface_map;
        struct {
            uint32_t buf_w;
            uint32_t buf_h;
            int32_t  damage_x;
            int32_t  damage_y;
            uint32_t damage_w;
            uint32_t damage_h;
        } surface_commit;
        struct {
            uint32_t title_off;
            uint32_t title_len;
            uint32_t app_id_off;
            uint32_t app_id_len;
            uint32_t urgent;
        } surface_meta;
        struct {
            uint32_t request_kind;
            uint32_t edges;
        } surface_request;
        uint8_t raw[40];
    } u;                    /* offset 24..63 */
} hal_event_t;

_Static_assert(sizeof(hal_event_t) == 64, "hal_event_t must be exactly 64 bytes");
_Static_assert(offsetof(hal_event_t, u.gesture.rotation) == 48, "gesture fields must match the Lisp ABI");
_Static_assert(offsetof(hal_event_t, target) == 16, "hal_event_t.target offset must be 16");
_Static_assert(offsetof(hal_event_t, u) == 24, "hal_event_t.u offset must be 24");

/* Lock-free SPSC event ring + ring-backed UTF-8 string arena */
typedef struct hal_event_ring {
    uint32_t magic;
    uint32_t abi_version;
    uint32_t capacity;
    uint32_t string_arena_size;

    _Alignas(64) _Atomic uint32_t write_idx;       /* Written by Tier 0 */
    _Atomic uint64_t              dropped_events;  /* Written by Tier 0 */
    _Atomic uint32_t              str_write_pos;   /* Monotonic offset mod HAL_STRING_ARENA_SIZE */

    _Alignas(64) _Atomic uint32_t read_idx;        /* Written by Tier 1 (Lisp) */

    _Alignas(64) hal_event_t      events[HAL_EVENT_RING_CAPACITY];
    _Alignas(64) uint8_t          strings[HAL_STRING_ARENA_SIZE];
} hal_event_ring_t;

/* --------------------------------------------------------------------------
 * Draw Ops & Double-Buffered Frame Packet (Tier 1 -> Tier 0)
 * -------------------------------------------------------------------------- */
typedef enum hal_draw_op_kind {
    HAL_OP_NONE            = 0,
    HAL_OP_CLEAR           = 1,
    HAL_OP_PUSH_CLIP       = 2,
    HAL_OP_POP_CLIP        = 3,
    HAL_OP_RECT            = 4,
    HAL_OP_TEXTURED_QUAD   = 5,
    HAL_OP_GLYPH_RUN       = 6,
    HAL_OP_FOREIGN_SURFACE = 7
} hal_draw_op_kind_t;

/* Fixed 64-byte draw command */
typedef struct hal_draw_op {
    uint32_t     kind;        /* offset 0  */
    uint32_t     flags;       /* offset 4  */
    hal_handle_t handle;      /* offset 8  (texture_id or surface_id) */
    float        x;           /* offset 16 */
    float        y;           /* offset 20 */
    float        w;           /* offset 24 */
    float        h;           /* offset 28 */
    float        u0;          /* offset 32 (src rect or border_w/radius) */
    float        v0;          /* offset 36 */
    float        u1;          /* offset 40 */
    float        v1;          /* offset 44 */
    uint32_t     color_rgba;  /* offset 48 (0xRRGGBBAA) */
    uint32_t     border_rgba; /* offset 52 (0xRRGGBBAA) */
    uint32_t     aux0;        /* offset 56 (glyph offset / extra) */
    uint32_t     aux1;        /* offset 60 (glyph count / extra) */
} hal_draw_op_t;

_Static_assert(sizeof(hal_draw_op_t) == 64, "hal_draw_op_t must be exactly 64 bytes");

typedef struct hal_glyph_instance {
    float x, y, w, h;
    float u0, v0, u1, v1;
} hal_glyph_instance_t;

_Static_assert(sizeof(hal_glyph_instance_t) == 32, "hal_glyph_instance_t must be 32 bytes");

typedef struct hal_frame_buffer {
    uint64_t             frame_seq;
    hal_handle_t         output_id;
    uint32_t             op_count;
    uint32_t             glyph_count;
    uint32_t             reserved0;
    uint32_t             reserved1;
    _Alignas(64) hal_draw_op_t        ops[HAL_MAX_DRAW_OPS];
    _Alignas(64) hal_glyph_instance_t glyphs[HAL_MAX_GLYPHS];
} hal_frame_buffer_t;

typedef struct hal_frame_swap {
    uint32_t         magic;
    uint32_t         abi_version;
    _Alignas(64) _Atomic uint32_t active_idx;    /* 0 or 1: published to Tier 0 */
    _Atomic uint64_t              commit_count;  /* Incremented by Tier 1 */
    _Alignas(64) _Atomic uint64_t scanout_count; /* Incremented by Tier 0 */
    _Alignas(64) hal_frame_buffer_t buffers[2];
} hal_frame_swap_t;

/* --------------------------------------------------------------------------
 * Configuration & Control API
 * -------------------------------------------------------------------------- */
typedef enum hal_cursor_shape {
    HAL_CURSOR_DEFAULT = 0,
    HAL_CURSOR_POINTER = 1,
    HAL_CURSOR_TEXT    = 2,
    HAL_CURSOR_PROBE   = 3,
    HAL_CURSOR_RESIZE  = 4,
    HAL_CURSOR_HIDDEN  = 5
} hal_cursor_shape_t;

typedef struct hal_config {
    uint32_t nested_p;
    uint32_t headless_p;
    uint32_t init_width;
    uint32_t init_height;
    uint32_t refresh_hz;   /* Target tick rate for mock/headless backends */
} hal_config_t;

typedef struct hal_ctx hal_ctx_t;

#define HAL_MAX_OUTPUTS 16
typedef struct {
    hal_handle_t id;
    int32_t x, y, width, height, refresh_mhz;
    float scale;
    uint32_t transform, enabled;
} hal_output_config_t;

typedef struct {
    hal_output_config_t config;
    char name[128], make[128], model[128], serial[128];
} hal_output_info_t;

typedef struct {
    int32_t width, height, refresh_mhz, preferred;
} hal_output_mode_t;

/* Probe a connected slot (also when disabled). Returns mode count, or -1 for
 * an empty slot. If capacity is insufficient, repeat with a larger array. */
int hal_probe_output(hal_ctx_t *ctx, uint32_t slot, hal_output_info_t *info,
                     hal_output_mode_t *modes, uint32_t capacity);
/* Synchronous complete-head transaction. Zero on success. */
int hal_apply_output_config(hal_ctx_t *ctx, const hal_output_config_t *heads, uint32_t count);
/* Display power management (DPMS). output_id == HAL_HANDLE_NULL applies to all outputs.
 * hal_get_output_power returns 1 when powered on, 0 when blanked, or -1 if unsupported/invalid. */
int hal_set_output_power(hal_ctx_t *ctx, hal_handle_t output_id, int on);
int hal_get_output_power(hal_ctx_t *ctx, hal_handle_t output_id);


/* Runtime ABI verification (returns HAL_ABI_VERSION) */
uint32_t hal_abi_check(uint32_t *out_event_size,
                       uint32_t *out_op_size,
                       uint32_t *out_ring_off_write,
                       uint32_t *out_ring_off_read,
                       uint32_t *out_ring_off_events,
                       uint32_t *out_ring_off_strings,
                       uint32_t *out_swap_off_active,
                       uint32_t *out_swap_off_buf0,
                       uint32_t *out_swap_buf_stride,
                       uint32_t *out_fbuf_off_ops);

/* Lifecycle */
hal_ctx_t *hal_create(const hal_config_t *cfg);
void       hal_destroy(hal_ctx_t *ctx);
int        hal_start(hal_ctx_t *ctx);
void       hal_stop(hal_ctx_t *ctx);

/* Event & Frame Access */
/* Wake a waiting event consumer from any thread. The caller owns a live context. */
void                hal_wake(hal_ctx_t *ctx);
int                 hal_wait_events(hal_ctx_t *ctx, int timeout_ms);
/* Pairs of (read fd, also watch writes) borrowed for this call only. */
int                 hal_wait_events_io(hal_ctx_t *ctx, int timeout_ms,
                                       const int32_t *pairs, uint32_t count);
hal_event_ring_t   *hal_get_event_ring(hal_ctx_t *ctx);
hal_frame_swap_t   *hal_get_frame_swap(hal_ctx_t *ctx);
hal_frame_buffer_t *hal_begin_frame(hal_ctx_t *ctx, hal_handle_t output_id);
void                hal_commit_frame(hal_ctx_t *ctx, hal_frame_buffer_t *buf);

/* Texture pixel formats */
#define HAL_TEX_FMT_RGBA8888        0u  /* Straight alpha R,G,B,A bytes (C converts to premul ARGB) */
#define HAL_TEX_FMT_BGRA8888_PREMUL 1u  /* Premultiplied B,G,R,A bytes (zero-swizzle memcpy fast path) */

/* Surface, Cursor, Texture & Emergency Control */
void         hal_surface_configure(hal_ctx_t *ctx, hal_handle_t surface_id,
                                   uint32_t width, uint32_t height, uint32_t state_flags);
/* Optional. Queue one unmodified PageUp/PageDown/Home/End tap, rechecking focus on delivery. */
int          hal_tap_navigation_key(hal_ctx_t *ctx, hal_handle_t surface_id, uint32_t keysym);
void         hal_surface_focus(hal_ctx_t *ctx, hal_handle_t seat_id, hal_handle_t surface_id);
void         hal_surface_close(hal_ctx_t *ctx, hal_handle_t surface_id);
void         hal_cursor_set_shape(hal_ctx_t *ctx, hal_handle_t seat_id, uint32_t shape);
hal_handle_t hal_texture_create(hal_ctx_t *ctx, uint32_t width, uint32_t height, uint32_t format);
void         hal_texture_upload_region(hal_ctx_t *ctx, hal_handle_t texture_id,
                                       uint32_t x, uint32_t y, uint32_t w, uint32_t h,
                                       const void *pixels, uint32_t stride);
void         hal_texture_destroy(hal_ctx_t *ctx, hal_handle_t texture_id);
void         hal_set_emergency_chord(hal_ctx_t *ctx, uint32_t modifiers, uint32_t keycode);

/* Input routing grab flags (bit 0 = keyboard to Lisp only, bit 1 = pointer to Lisp only) */
#define HAL_GRAB_NONE     0u
#define HAL_GRAB_KEYBOARD 1u
#define HAL_GRAB_POINTER  2u
#define HAL_HIDE_POPUPS   4u
/* Tap & pointer/touchpad policy for current and future libinput pointers.
 * Boolean setters accept nonzero/0 and return 0 on acceptance, getters return 0/1,
 * errors return -1. Accel speed is clamped to [-1.0, 1.0]. Profile: 0 = adaptive, 1 = flat. */
int          hal_set_touchpad_tap(hal_ctx_t *ctx, int enabled);
int          hal_get_touchpad_tap(hal_ctx_t *ctx);
int          hal_set_touchpad_natural_scroll(hal_ctx_t *ctx, int enabled);
int          hal_get_touchpad_natural_scroll(hal_ctx_t *ctx);
int          hal_set_touchpad_dwt(hal_ctx_t *ctx, int enabled);
int          hal_get_touchpad_dwt(hal_ctx_t *ctx);
int          hal_set_pointer_accel_speed(hal_ctx_t *ctx, double speed);
double       hal_get_pointer_accel_speed(hal_ctx_t *ctx);
int          hal_set_pointer_accel_profile(hal_ctx_t *ctx, int flat_p);
int          hal_get_pointer_accel_profile(hal_ctx_t *ctx);
int          hal_set_pointer_left_handed(hal_ctx_t *ctx, int enabled);
int          hal_get_pointer_left_handed(hal_ctx_t *ctx);
/* XWayland HiDPI scaling policy: 0 = :scaled (compositor upscales legacy X11),
 * 1 = :native (unscaled 1:1 physical XWayland pixels on HiDPI outputs).
 * Setter returns 0 on acceptance, getter returns 0/1, errors return -1. */
int          hal_set_xwayland_scale(hal_ctx_t *ctx, int native_p);
int          hal_get_xwayland_scale(hal_ctx_t *ctx);
void         hal_set_input_grab(hal_ctx_t *ctx, uint32_t grab_flags);

/* Display socket name (e.g. "wayland-2"), XWayland DISPLAY (e.g. ":0"), and RGBA readback */
const char  *hal_get_display_name(hal_ctx_t *ctx);
const char  *hal_get_xwayland_display(hal_ctx_t *ctx);
int          hal_capture_rgba(hal_ctx_t *ctx, hal_handle_t output_id,
                              uint8_t *out_rgba, uint32_t max_bytes,
                              uint32_t *out_width, uint32_t *out_height);

/* Synthetic Input Injection (for headless automation & scripted replay; safe on all backends) */
void         hal_inject_pointer_motion(hal_ctx_t *ctx, float abs_x, float abs_y);
void         hal_inject_pointer_button(hal_ctx_t *ctx, uint32_t button, uint32_t state,
                                       uint32_t modifiers);
void         hal_inject_gesture_swipe(hal_ctx_t *ctx, uint32_t phase, uint32_t fingers,
                                      float dx, float dy, uint32_t cancelled);
void         hal_inject_key(hal_ctx_t *ctx, uint32_t keycode, uint32_t keysym,
                            uint32_t modifiers, uint32_t state);

/* Mock/Test Injection Helpers (only exported by libhal_mock.so) */
hal_handle_t hal_mock_inject_surface_map(hal_ctx_t *ctx, const char *app_id,
                                         const char *title, uint32_t w, uint32_t h);
void         hal_mock_inject_key(hal_ctx_t *ctx, uint32_t keycode, uint32_t keysym,
                                 uint32_t modifiers, uint32_t state);
uint64_t     hal_mock_get_scanout_count(hal_ctx_t *ctx);
uint32_t     hal_mock_get_last_op_count(hal_ctx_t *ctx);

/* Frame commit telemetry (available on all backends for idle 0-commit verification) */
uint64_t     hal_get_commit_count(hal_ctx_t *ctx);

/* One clipboard selection. Successful setters return the byte count and
 * replace the previous format. Rejection returns -1 without changing it.
 * Native writes accept up to 65535 UTF-8 bytes or 32 MiB of binary data.
 * Wayland publication is asynchronous. Only text is imported from clients. */
int          hal_clipboard_set_text(hal_ctx_t *ctx, const char *utf8, uint32_t len);
int          hal_clipboard_get_text(hal_ctx_t *ctx, char *out_buf, uint32_t cap);
int          hal_clipboard_set_data(hal_ctx_t *ctx, const char *mime_type,
                                    const uint8_t *data, uint32_t len);
int          hal_clipboard_get_data(hal_ctx_t *ctx, const char *mime_type,
                                    uint8_t *out_buf, uint32_t cap);

/* Optional external text history. Watch starts a fresh consent interval,
 * dropping queued and in-flight history without changing paste. Returns 0
 * on success. Take consumes one complete offer (raw byte count, no NUL),
 * 0 for none. Both return -1 on error or when unsupported. */
int          hal_clipboard_watch_external(hal_ctx_t *ctx, int enabled);
int          hal_clipboard_take_external(hal_ctx_t *ctx, char *out_buf, uint32_t cap);

/* Live XKB keyboard config (layout, variant, options) and repeat policy */
int          hal_set_xkb_options(hal_ctx_t *ctx, const char *options);
int          hal_set_xkb_config(hal_ctx_t *ctx, const char *layout,
                                const char *variant, const char *options);
int          hal_set_keyboard_repeat(hal_ctx_t *ctx, int rate_hz, int delay_ms);
int          hal_get_keyboard_repeat(hal_ctx_t *ctx, int *out_rate_hz, int *out_delay_ms);

/* --------------------------------------------------------------------------
 * Optional Tier 0 GPU Shader Pipeline (GLES2/3 FBO -> wlr_scene_buffer)
 * Strictly additive; HAL_ABI_VERSION remains 1 and all existing structs are unchanged.
 * -------------------------------------------------------------------------- */
typedef enum hal_shader_uniform_kind {
    HAL_UNIFORM_FLOAT = 1,
    HAL_UNIFORM_INT   = 2,
    HAL_UNIFORM_VEC2  = 3,
    HAL_UNIFORM_VEC3  = 4,
    HAL_UNIFORM_VEC4  = 5,
    HAL_UNIFORM_TEX   = 6,
    HAL_UNIFORM_BOOL  = 7,
    HAL_UNIFORM_IVEC2 = 8,
    HAL_UNIFORM_IVEC3 = 9,
    HAL_UNIFORM_IVEC4 = 10,
    HAL_UNIFORM_UINT  = 11,
    HAL_UNIFORM_UVEC2 = 12,
    HAL_UNIFORM_UVEC3 = 13,
    HAL_UNIFORM_UVEC4 = 14
} hal_shader_uniform_kind_t;

typedef struct hal_shader_uniform {
    const char *name;
    uint32_t    kind;
    uint32_t    pad;
    union {
        float        f[4];
        int32_t      i[4];
        uint32_t     u[4];
        hal_handle_t tex_handle;
    } v;
} hal_shader_uniform_t;

_Static_assert(sizeof(hal_shader_uniform_t) == 32, "hal_shader_uniform_t must be 32 bytes");

int          hal_shader_supported(hal_ctx_t *ctx);
int          hal_shader_gles_version(hal_ctx_t *ctx);
hal_handle_t hal_shader_create(hal_ctx_t *ctx, const char *frag_glsl,
                               char *err_buf, uint32_t err_cap);
void         hal_shader_destroy(hal_ctx_t *ctx, hal_handle_t shader_id);
hal_handle_t hal_shader_target_create(hal_ctx_t *ctx, uint32_t width, uint32_t height);
int          hal_shader_render(hal_ctx_t *ctx, hal_handle_t shader_id,
                               hal_handle_t target_tex_id,
                               float time_sec, float scale,
                               const hal_shader_uniform_t *uniforms, uint32_t uniform_count);
/* Import a Linux DMA-BUF (e.g. exported from glisp/egl) as a zero-copy Tier 0
 * GPU texture handle, or update/touch an existing imported handle:
 *   - existing_tex_id == HAL_HANDLE_NULL && dmabuf_fd >= 0: allocate a new handle.
 *   - existing_tex_id != HAL_HANDLE_NULL && dmabuf_fd >= 0: swap in a new DMA-BUF.
 *   - existing_tex_id != HAL_HANDLE_NULL && dmabuf_fd < 0: mark existing handle dirty.
 * Clones dmabuf_fd internally (F_DUPFD_CLOEXEC); caller keeps ownership of dmabuf_fd. */
hal_handle_t hal_shader_import_dmabuf(hal_ctx_t *ctx, hal_handle_t existing_tex_id,
                                      int dmabuf_fd, uint32_t width, uint32_t height,
                                      uint32_t drm_format, uint32_t stride,
                                      uint32_t offset, uint64_t modifier);

/* Shared-context Tier 0 GPU UI instanced batch pipeline (reuses wlroots' GLES
 * context directly: zero second Mesa EGL context, zero DMA-BUF sync). */
#define HAL_UI_FLAG_CLEAR  1u
#define HAL_UI_FLAG_SWAP   2u
#define HAL_UI_FLAG_LINEAR 4u

hal_handle_t hal_shader_create_pipeline(hal_ctx_t *ctx,
                                        const char *vert_glsl,
                                        const char *frag_glsl,
                                        char *err_buf, uint32_t err_cap);
uint32_t     hal_shader_upload_atlas(hal_ctx_t *ctx, uint32_t existing_tex,
                                     uint32_t width, uint32_t height,
                                     const uint8_t *rgba_pixels);
int          hal_shader_draw_ui_batch(hal_ctx_t *ctx, hal_handle_t pipe_id,
                                      hal_handle_t target_tex_id,
                                      uint32_t atlas_tex,
                                      const float *instances,
                                      uint32_t instance_count,
                                      uint32_t flags,
                                      float cr, float cg, float cb, float ca);
void         hal_shader_set_ui_env(hal_ctx_t *ctx,
                                   float x, float y, float z, float w);
void         hal_shader_set_ui_ptr(hal_ctx_t *ctx,
                                   float style, float radius_px,
                                   float intensity, float flags);

/* Whole-output display emulation post-process configuration (KMS-first).
 * When family == 0 (:off), the compositor bypasses all intermediate FBOs
 * with zero per-frame overhead. */
typedef struct hal_display_filter_cfg {
    uint32_t family;      /* 0=off/bypass, 1=CRT, 2=LCD, 3=DotMatrix, 4=E-Ink */
    uint32_t mask_type;   /* sub-mask variant per family (0..2) */
    uint32_t quality;     /* 0=light (GLES2), 1=rich (1-pass), 2=ultra (multi-pass FBO) */
    uint32_t mono;        /* 0=color, 1=monochrome phosphor/ink tint map */
    float    scanline;    /* 0.0 .. 1.0 */
    float    mask;        /* 0.0 .. 1.0 */
    float    pitch;       /* 1.5 .. 6.0 */
    float    curvature;   /* 0.0 .. 0.10 (flat 0.0 by default) */
    float    convergence; /* 0.0 .. 1.0 */
    float    bloom;       /* 0.0 .. 1.0 */
    float    persistence; /* 0.0 .. 0.92 */
    float    vignette;    /* 0.0 .. 1.0 */
    float    tint_amt;    /* 0.0 .. 1.0 */
    float    ab_split;    /* 0.0 .. 1.0 (0=full emulated, >0=A/B split compare) */
    float    tint_rgb[3]; /* primary phosphor / paper / backlight RGB */
    float    bg_rgb[3];   /* unlit phosphor / dark ink RGB */
} hal_display_filter_cfg_t;

int          hal_set_display_filter(hal_ctx_t *ctx,
                                    const hal_display_filter_cfg_t *cfg);
/* Optional on KMS. Override one live output handle. NULL restores inheritance
 * from hal_set_display_filter; a non-NULL family 0 explicitly bypasses it.
 * A stale or missing handle returns -1 without changing any output. */
int          hal_set_output_display_filter(hal_ctx_t *ctx, hal_handle_t output,
                                           const hal_display_filter_cfg_t *cfg);

#ifdef __cplusplus
}
#endif

#endif /* LISP_DE_HAL_H */
