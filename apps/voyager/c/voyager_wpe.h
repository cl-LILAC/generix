/*
 * voyager_wpe.h — Shared internal types for the standalone voyager-wpe daemon.
 *
 * Strictly zero link-time dependency on Generix core, libhal_*, or GTK.
 * Communicates with Generix via two clean, replaceable seams:
 *   1. Control plane: length-prefixed S-expr RPC over AF_UNIX SOCK_STREAM (VYGR v1)
 *   2. Surface plane: pluggable WPEPlatform backend (wayland | gxbr | headless)
 */

#ifndef VOYAGER_WPE_H
#define VOYAGER_WPE_H

#define _GNU_SOURCE
#include <glib.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <wpe/webkit.h>
#include <wpe/wpe-platform.h>

typedef enum {
    VOYAGER_SURFACE_HEADLESS = 0,
    VOYAGER_SURFACE_WAYLAND  = 1,
    VOYAGER_SURFACE_GXBR     = 2
} VoyagerSurfaceMode;

typedef struct VoyagerDaemon  VoyagerDaemon;
typedef struct VoyagerProfile VoyagerProfile;
typedef struct VoyagerTab     VoyagerTab;

typedef struct {
    const char *name;
    gboolean (*init)(VoyagerDaemon *d, const char *target_sock, GError **err);
    void     (*attach_tab)(VoyagerDaemon *d, VoyagerTab *tab);
    void     (*detach_tab)(VoyagerDaemon *d, VoyagerTab *tab);
    void     (*resize_tab)(VoyagerDaemon *d, VoyagerTab *tab, int w, int h, double scale);
    void     (*set_visible)(VoyagerDaemon *d, VoyagerTab *tab, gboolean visible);
    void     (*set_clipboard)(VoyagerDaemon *d, const char *text);
    void     (*shutdown)(VoyagerDaemon *d);
} VoyagerSurfaceOps;

struct VoyagerProfile {
    char                         *id;
    char                         *data_dir;
    char                         *cache_dir;
    char                         *filter_dir;
    gboolean                      ephemeral;
    WebKitNetworkSession         *session;
    WebKitUserContentManager     *ucm;
    WebKitUserContentFilterStore *filter_store;
    GHashTable                   *filters; /* filter_id -> WebKitUserContentFilter* */
};

struct VoyagerTab {
    uint32_t             id;
    VoyagerDaemon       *daemon;
    VoyagerProfile      *profile;
    WebKitWebView       *web_view;
    WebKitSettings      *settings;
    WPEView             *wpe_view;
    WPEToplevel         *toplevel;
    char                 surface_tag[128];
    int                  width;
    int                  height;
    double               scale;
    gboolean             visible;
    gboolean             js_markup;
    gboolean             images;
    gboolean             autoplay;
    gboolean             muted;
    double               zoom;
    char                *last_hover_url;

    /* GXBR per-tab SHM fallback state (used only in surface_gxbr.c) */
    int                  shm_fd;
    size_t               shm_size;
    uint8_t             *shm_map;
    uint32_t             shm_w;
    uint32_t             shm_h;
    uint32_t             shm_stride;
    gboolean             shm_has_frame;
    gboolean             gxbr_mapped;
    double               last_px;
    double               last_py;
    WPEModifiers         last_mods;

    /* Pending file chooser request */
    WebKitFileChooserRequest *pending_fc;
    uint32_t                  pending_fc_req;

    /* Pending JS alert/confirm/prompt dialog */
    WebKitScriptDialog       *pending_dialog;
    uint32_t                  pending_dialog_req;

    /* Pending TLS certificate exception (scoped to exact cert + host) */
    GTlsCertificate          *pending_tls_cert;
    char                     *pending_tls_host;
    char                     *pending_tls_url;
    char                     *pending_tls_fp;
    gboolean                  load_failed;
};

typedef struct {
    uint32_t        id;
    VoyagerDaemon  *daemon;
    WebKitDownload *download;
    char           *dest_path;
} VoyagerDownload;

struct VoyagerDaemon {
    GMainLoop               *loop;
    VoyagerSurfaceMode       surface_mode;
    const VoyagerSurfaceOps *surface_ops;
    WPEDisplay              *display;
    WebKitWebContext        *web_context;
    gboolean                 reform_mode;
    gboolean                 force_shm;
    uint32_t                 mem_limit_mb;
    char                     surface_token[64];
    char                     base_data_dir[256];

    /* Control socket (AF_UNIX SOCK_STREAM) */
    char                     ctrl_sock_path[256];
    int                      ctrl_listen_fd;
    int                      ctrl_client_fd;
    GSource                 *ctrl_listen_src;
    GSource                 *ctrl_client_src;
    GByteArray              *ctrl_rx_buf;

    /* GXBR socket (used only in surface_gxbr.c) */
    char                     gxbr_sock_path[256];
    int                      gxbr_fd;
    GSource                 *gxbr_src;

    /* Live tables */
    GHashTable              *profiles;  /* char* id -> VoyagerProfile* */
    GHashTable              *tabs;      /* GUINT_TO_POINTER(tab_id) -> VoyagerTab* */
    GHashTable              *downloads; /* GUINT_TO_POINTER(dl_id) -> VoyagerDownload* */
    GHashTable              *tls_pins;  /* char* "host\nsha256" -> GINT_TO_POINTER(1) */
    uint32_t                 next_popup_tab_id;
    uint32_t                 next_download_id;
    uint32_t                 next_fc_req_id;
    uint32_t                 next_dialog_req_id;
    gboolean                 dark_mode;
    gboolean                 syncing_clipboard_from_host;
};

/* Surface backends */
extern const VoyagerSurfaceOps voyager_surface_wayland_ops;
extern const VoyagerSurfaceOps voyager_surface_headless_ops;
extern const VoyagerSurfaceOps voyager_surface_gxbr_ops;

/* Control protocol (ctrl_proto.c) */
gboolean voyager_ctrl_start(VoyagerDaemon *d, const char *sock_path);
void     voyager_ctrl_stop(VoyagerDaemon *d);
void     voyager_ctrl_send_raw(VoyagerDaemon *d, const char *sexp, size_t len);
void     voyager_ctrl_sendf(VoyagerDaemon *d, const char *fmt, ...) G_GNUC_PRINTF(2, 3);
char    *voyager_sexp_quote(const char *s);

/* Engine commands (engine_wpe.c) */
gboolean        voyager_engine_init(VoyagerDaemon *d);
void            voyager_engine_shutdown(VoyagerDaemon *d);
VoyagerProfile *voyager_engine_open_profile(VoyagerDaemon *d, const char *id,
                                            const char *data_dir, const char *cache_dir,
                                            gboolean ephemeral);
void            voyager_engine_set_filter_json(VoyagerDaemon *d, const char *profile_id,
                                               const char *filter_id, const char *json_str);
void            voyager_engine_set_filter_file(VoyagerDaemon *d, const char *profile_id,
                                               const char *filter_id, const char *json_path);
VoyagerTab     *voyager_engine_create_tab(VoyagerDaemon *d, uint32_t tab_id,
                                          const char *profile_id,
                                          int width, int height, double scale,
                                          gboolean js_markup, gboolean images,
                                          gboolean autoplay, const char *ua,
                                          WebKitWebView *related_view);
void            voyager_engine_destroy_tab(VoyagerDaemon *d, uint32_t tab_id);
VoyagerTab     *voyager_engine_find_tab(VoyagerDaemon *d, uint32_t tab_id);
void            voyager_engine_navigate(VoyagerDaemon *d, uint32_t tab_id, const char *url);
void            voyager_engine_reload(VoyagerDaemon *d, uint32_t tab_id, gboolean bypass_cache);
void            voyager_engine_stop(VoyagerDaemon *d, uint32_t tab_id);
void            voyager_engine_history(VoyagerDaemon *d, uint32_t tab_id, int delta);
void            voyager_engine_set_policy(VoyagerDaemon *d, uint32_t tab_id,
                                          int js_markup, int images, int autoplay,
                                          const char *ua);
void            voyager_engine_set_zoom(VoyagerDaemon *d, uint32_t tab_id, double zoom);
void            voyager_engine_set_muted(VoyagerDaemon *d, uint32_t tab_id, gboolean muted);
void            voyager_engine_set_visible(VoyagerDaemon *d, uint32_t tab_id, gboolean visible);
void            voyager_engine_resize(VoyagerDaemon *d, uint32_t tab_id,
                                      int width, int height, double scale);
void            voyager_engine_eval_js(VoyagerDaemon *d, uint32_t tab_id,
                                       uint32_t req_id, const char *code);
void            voyager_engine_find(VoyagerDaemon *d, uint32_t tab_id,
                                    const char *query, gboolean case_sensitive, int dir);
void            voyager_engine_find_clear(VoyagerDaemon *d, uint32_t tab_id);
void            voyager_engine_set_color_scheme(VoyagerDaemon *d, gboolean dark);
void            voyager_engine_download_reply(VoyagerDaemon *d, uint32_t dl_id,
                                              gboolean accept, const char *dest_path);
void            voyager_engine_file_chooser_reply(VoyagerDaemon *d, uint32_t tab_id,
                                                  uint32_t req_id, char **paths, int n_paths);
void            voyager_engine_script_dialog_reply(VoyagerDaemon *d, uint32_t tab_id,
                                                   uint32_t req_id, gboolean accept,
                                                   const char *text);
void            voyager_engine_allow_tls(VoyagerDaemon *d, uint32_t tab_id);
void            voyager_engine_tls_pin_add(VoyagerDaemon *d, const char *host,
                                           const char *fingerprint);
void            voyager_engine_tls_pin_remove(VoyagerDaemon *d, const char *host,
                                              const char *fingerprint);
void            voyager_engine_open_background(VoyagerDaemon *d, uint32_t parent_tab_id,
                                               const char *url);

#endif /* VOYAGER_WPE_H */
