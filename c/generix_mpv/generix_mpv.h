/*
 * c/generix_mpv/generix_mpv.h — Out-of-process libmpv -> GXBR v2 video daemon.
 *
 * Streams decoded video frames directly into Generix's Tier 0 KMS compositor
 * over AF_UNIX SOCK_SEQPACKET GXBR v2:
 *   - Fast path (:dmabuf): headless DRM/GBM/EGL + libmpv OpenGL FBO -> zero-copy
 *     DMA-BUF SCM_RIGHTS (2-slot ring, zero CPU pixel copies, zero Wayland).
 *   - Universal fallback (:shm): libmpv SW renderer ("bgr0") -> persistent memfd
 *     KMS_B2K_SURFACE_COMMIT_SHM (works on llvmpipe, ARM64/Reform, headless tests).
 *
 * Control plane: 4-byte big-endian uint32 length + flat UTF-8 S-expression plist
 * over AF_UNIX SOCK_STREAM (matching voyager-wpe's VYGR framing).
 *
 * ZERO Wayland / ZERO wlroots / ZERO GTK / ZERO GLib / ZERO libhal_* linkage.
 */

#ifndef GENERIX_MPV_H
#define GENERIX_MPV_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#include <mpv/client.h>
#include <mpv/render.h>

#include "../hal_kms_bridge_proto.h"

#ifdef GMPV_HAVE_GL_DMABUF
#include <EGL/egl.h>
#include <EGL/eglext.h>
#include <GLES2/gl2.h>
#include <GLES2/gl2ext.h>
#include <gbm.h>
#endif

#define GMPV_MAX_HEADERS     16
#define GMPV_DMABUF_SLOTS    2
#define GMPV_DEFAULT_W       854u
#define GMPV_DEFAULT_H       480u
#define GMPV_MIN_DIM         32u
#define GMPV_MAX_W           7680u
#define GMPV_MAX_H           4320u
#define GMPV_MAX_FRAME_LEN   (1024u * 1024u)

typedef enum gmpv_render_mode {
    GMPV_RENDER_NONE     = 0,
    GMPV_RENDER_DMABUF   = 1,
    GMPV_RENDER_SHM      = 2,
    GMPV_RENDER_HEADLESS = 3
} gmpv_render_mode_t;

#ifdef GMPV_HAVE_GL_DMABUF
typedef struct gmpv_dmabuf_slot {
    struct gbm_bo *bo;
    int            fds[KMS_BRIDGE_MAX_FDS];
    uint32_t       strides[KMS_BRIDGE_MAX_FDS];
    uint32_t       offsets[KMS_BRIDGE_MAX_FDS];
    uint32_t       n_planes;
    uint32_t       drm_format;
    uint64_t       modifier;
    EGLImageKHR    egl_image;
    GLuint         tex;
    GLuint         fbo;
    uint32_t       width;
    uint32_t       height;
} gmpv_dmabuf_slot_t;
#endif

typedef struct gmpv_load_req {
    char  *url;
    char  *audio_url;
    char  *title;
    char  *sub_url;
    char  *chapters_file;
    char  *user_agent;
    char  *headers[GMPV_MAX_HEADERS];
    int    n_headers;
    double start_sec;
    double volume;
    double speed;
    bool   has_volume;
    bool   has_speed;
    bool   has_muted;
    bool   muted;
    bool   has_loop;
    bool   loop;
} gmpv_load_req_t;

typedef struct gmpv_sub_style {
    double font_size;
    double border_size;
    int    pos;
    char   color[32];
    char   back_color[32];
    char   border_color[32];
    char   border_style[32];
    char   font[128];
} gmpv_sub_style_t;

typedef struct gmpv_daemon {
    volatile bool      running;
    int                ctrl_listen_fd;
    int                ctrl_client_fd;
    char               ctrl_sock_path[256];
    uint8_t           *ctrl_rx;
    size_t             ctrl_rx_len;
    size_t             ctrl_rx_cap;

    int                gxbr_fd;
    char               gxbr_sock_path[256];
    bool               gxbr_mapped;
    uint32_t           bridge_id;

    int                mpv_wakeup_efd;
    int                render_wakeup_efd;

    char               surface_token[128];
    char               surface_tag[256];
    uint32_t           width;
    uint32_t           height;
    bool               visible;
    bool               force_shm;
    bool               headless_mode;
    bool               no_audio;
    bool               debug;
    gmpv_render_mode_t render_mode;

#ifdef GMPV_HAVE_GL_DMABUF
    int                            drm_fd;
    struct gbm_device             *gbm;
    EGLDisplay                     egl_dpy;
    EGLContext                     egl_ctx;
    PFNEGLGETPLATFORMDISPLAYEXTPROC fn_eglGetPlatformDisplayEXT;
    PFNEGLCREATEIMAGEKHRPROC        fn_eglCreateImageKHR;
    PFNEGLDESTROYIMAGEKHRPROC       fn_eglDestroyImageKHR;
    PFNGLEGLIMAGETARGETTEXTURE2DOESPROC fn_glEGLImageTargetTexture2DOES;
    gmpv_dmabuf_slot_t             ring[GMPV_DMABUF_SLOTS];
    int                            ring_idx;
#endif

    int                shm_fd;
    uint8_t           *shm_map;
    size_t             shm_size;
    uint32_t           shm_w;
    uint32_t           shm_h;
    bool               shm_fd_sent;

    mpv_handle        *mpv;
    mpv_render_context *mpv_rc;
    char               mpv_version[64];

    bool               playing;
    bool               paused;
    bool               idle_active;
    bool               eof_reached;
    bool               muted;
    bool               sub_vis;
    bool               has_sub_track;
    bool               loop_file;
    gmpv_sub_style_t   sub_style;
    double             pos;
    double             dur;
    double             vol;
    double             speed;
    int64_t            video_w;
    int64_t            video_h;
    uint64_t           frames_rendered;
    uint64_t           last_state_push_ms;
    bool               state_dirty;
    char               current_title[256];
    uint32_t           last_top_rgb;
    uint32_t           last_bot_rgb;
    char               last_error[256];
} gmpv_daemon_t;

/* Utility */
uint64_t gmpv_monotonic_ms(void);
const char *gmpv_render_mode_kw(gmpv_render_mode_t mode);
void gmpv_load_req_free(gmpv_load_req_t *req);

/* Control protocol (ctrl_proto.c) */
bool gmpv_ctrl_start(gmpv_daemon_t *d, const char *sock_path);
void gmpv_ctrl_stop(gmpv_daemon_t *d);
void gmpv_ctrl_accept(gmpv_daemon_t *d);
void gmpv_ctrl_on_readable(gmpv_daemon_t *d);
void gmpv_ctrl_send_raw(gmpv_daemon_t *d, const char *sexp, size_t len);
void gmpv_ctrl_sendf(gmpv_daemon_t *d, const char *fmt, ...);
void gmpv_ctrl_send_ready(gmpv_daemon_t *d);
void gmpv_ctrl_send_state(gmpv_daemon_t *d, bool force);
void gmpv_ctrl_send_eof(gmpv_daemon_t *d, const char *reason);
void gmpv_ctrl_send_error(gmpv_daemon_t *d, const char *message);
void gmpv_ctrl_send_track_loaded(gmpv_daemon_t *d);
char *gmpv_sexp_quote(const char *s);

/* GXBR v2 + DRM/GBM/EGL DMA-BUF / SHM surface adapter (surface_gxbr.c) */
bool gmpv_surface_init(gmpv_daemon_t *d);
void gmpv_surface_shutdown(gmpv_daemon_t *d);
bool gmpv_surface_map(gmpv_daemon_t *d);
void gmpv_surface_unmap(gmpv_daemon_t *d);
void gmpv_surface_resize(gmpv_daemon_t *d, uint32_t w, uint32_t h);
void gmpv_surface_set_visible(gmpv_daemon_t *d, bool visible);
void gmpv_surface_on_gxbr_readable(gmpv_daemon_t *d);
bool gmpv_surface_render_frame(gmpv_daemon_t *d);

/* libmpv engine (mpv_engine.c) */
bool gmpv_engine_init(gmpv_daemon_t *d);
void gmpv_engine_shutdown(gmpv_daemon_t *d);
void gmpv_engine_drain_events(gmpv_daemon_t *d);
void gmpv_engine_load(gmpv_daemon_t *d, const gmpv_load_req_t *req);
void gmpv_engine_play(gmpv_daemon_t *d);
void gmpv_engine_pause(gmpv_daemon_t *d);
void gmpv_engine_toggle_pause(gmpv_daemon_t *d);
void gmpv_engine_stop(gmpv_daemon_t *d);
void gmpv_engine_seek(gmpv_daemon_t *d, double seconds, bool relative_p);
void gmpv_engine_set_volume(gmpv_daemon_t *d, double value);
void gmpv_engine_set_mute(gmpv_daemon_t *d, bool muted);
void gmpv_engine_set_speed(gmpv_daemon_t *d, double speed);
void gmpv_engine_set_loop(gmpv_daemon_t *d, bool loop_p);
void gmpv_engine_cycle_sub(gmpv_daemon_t *d);
void gmpv_engine_set_sub_vis(gmpv_daemon_t *d, bool vis);
void gmpv_engine_load_sub(gmpv_daemon_t *d, const char *path, bool show_p);
void gmpv_engine_apply_sub_style(gmpv_daemon_t *d);

#endif /* GENERIX_MPV_H */
