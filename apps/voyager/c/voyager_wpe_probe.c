/*
 * voyager_wpe_probe.c — Voyager Milestone 0 standalone WPE WebKit 2.54+ probe.
 *
 * Strictly zero Generix / HAL / Wayland-client dependencies.
 * Verifies on real x86_64 (Arch) and aarch64 (Debian Sid / MNT Reform 2):
 *   1. WPEPlatform 2.54+ headless display + WPEView buffer delivery (DMA-BUF vs SHM)
 *   2. WebKitUserContentFilterStore (native Safari JSON DFA blocklist compilation)
 *   3. Per-view JS policy toggle (Reform JS-off vs JS-on)
 *   4. WebKitMemoryPressureSettings (Reform RAM cap)
 *   5. Link-hint DOM rect scanner via webkit_web_view_evaluate_javascript()
 *   6. Synchronous WebKitWebView::create (related-view) OAuth popup handling
 *   7. Real page loads (old.reddit.com, www.reddit.com, github.com, mail.google.com)
 *      with live per-process VmRSS measurements (probe + WPEWebProcess + WPENetworkProcess).
 */

#define _GNU_SOURCE
#include <ctype.h>
#include <dirent.h>
#include <errno.h>
#include <glib.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#include <wpe/webkit.h>
#include <wpe/wpe-platform.h>
#include <wpe/headless/wpe-headless.h>

/* Sample native Safari-format blocklist (blocks common tracker/ad URLs in C++ DFA). */
static const char *SAMPLE_FILTER_JSON =
    "["
    "  {\"trigger\": {\"url-filter\": \".*doubleclick\\\\.net.*\"}, \"action\": {\"type\": \"block\"}},"
    "  {\"trigger\": {\"url-filter\": \".*googletagmanager\\\\.com.*\"}, \"action\": {\"type\": \"block\"}},"
    "  {\"trigger\": {\"url-filter\": \".*google-analytics\\\\.com.*\"}, \"action\": {\"type\": \"block\"}},"
    "  {\"trigger\": {\"url-filter\": \".*adservice\\\\.google\\\\..*\"}, \"action\": {\"type\": \"block\"}}"
    "]";

/* Prototype link-hint scanner (same 25-line payload Voyager will feed to :gpu-ui). */
static const char *LINK_HINT_SCAN_JS =
    "(() => {"
    "  const els = document.querySelectorAll('a[href],button,input,textarea,select,[role=\"button\"],[role=\"link\"]');"
    "  let visible = 0;"
    "  const vw = window.innerWidth || 1280, vh = window.innerHeight || 720;"
    "  for (const el of els) {"
    "    const r = el.getBoundingClientRect();"
    "    if (r.width > 2 && r.height > 2 && r.bottom > 0 && r.top < vh && r.right > 0 && r.left < vw) visible++;"
    "  }"
    "  return JSON.stringify({title: document.title || '', href: location.href, total: els.length, visible});"
    "})()";

typedef struct {
    const char *url;
    gboolean    js_enabled;
    int         timeout_sec;
} probe_target_t;

typedef struct {
    GMainLoop                   *loop;
    WPEDisplay                  *display;
    WebKitNetworkSession        *session;
    WebKitUserContentManager    *ucm;
    WebKitUserContentFilterStore *filter_store;
    WebKitWebView               *view;
    WebKitSettings              *settings;

    const probe_target_t        *targets;
    size_t                       n_targets;
    size_t                       cur_idx;

    gint64                       load_start_us;
    guint                        timeout_id;
    guint                        frames_seen;
    guint                        dmabuf_frames;
    guint                        shm_frames;
    guint                        popups_created;
    gboolean                     logged_buffer_info;
    char                         buffer_desc[256];
} probe_state_t;

static long read_proc_vmrss_kb(pid_t pid) {
    char path[64];
    snprintf(path, sizeof(path), "/proc/%d/status", (int)pid);
    FILE *f = fopen(path, "r");
    if (!f) return -1;
    char line[256];
    long kb = -1;
    while (fgets(line, sizeof(line), f)) {
        if (strncmp(line, "VmRSS:", 6) == 0) {
            if (sscanf(line + 6, "%ld", &kb) == 1) break;
        }
    }
    fclose(f);
    return kb;
}

static void read_proc_comm(pid_t pid, char *buf, size_t len) {
    char path[64];
    snprintf(path, sizeof(path), "/proc/%d/comm", (int)pid);
    FILE *f = fopen(path, "r");
    if (!f) {
        snprintf(buf, len, "?");
        return;
    }
    if (!fgets(buf, (int)len, f)) {
        snprintf(buf, len, "?");
    } else {
        size_t n = strlen(buf);
        while (n > 0 && (buf[n - 1] == '\n' || buf[n - 1] == '\r')) buf[--n] = '\0';
    }
    fclose(f);
}

static pid_t read_proc_ppid(pid_t pid) {
    char path[64];
    snprintf(path, sizeof(path), "/proc/%d/status", (int)pid);
    FILE *f = fopen(path, "r");
    if (!f) return -1;
    char line[256];
    int ppid = -1;
    while (fgets(line, sizeof(line), f)) {
        if (strncmp(line, "PPid:", 5) == 0) {
            if (sscanf(line + 5, "%d", &ppid) == 1) break;
        }
    }
    fclose(f);
    return (pid_t)ppid;
}

static void report_rss(const char *label) {
    pid_t self = getpid();
    long self_kb = read_proc_vmrss_kb(self);
    long total_kb = (self_kb > 0) ? self_kb : 0;

    printf("  [RSS %s] probe(pid=%d)=%.1f MiB", label, (int)self,
           (self_kb > 0) ? (self_kb / 1024.0) : 0.0);

    DIR *d = opendir("/proc");
    if (d) {
        struct dirent *ent;
        while ((ent = readdir(d)) != NULL) {
            if (!isdigit((unsigned char)ent->d_name[0])) continue;
            pid_t pid = (pid_t)atoi(ent->d_name);
            if (pid == self) continue;
            char comm[64];
            read_proc_comm(pid, comm, sizeof(comm));
            pid_t ppid = read_proc_ppid(pid);
            if (ppid == self || strncmp(comm, "WPE", 3) == 0) {
                long kb = read_proc_vmrss_kb(pid);
                if (kb > 0) {
                    total_kb += kb;
                    printf(" | %s(pid=%d)=%.1f MiB", comm, (int)pid, kb / 1024.0);
                }
            }
        }
        closedir(d);
    }
    printf(" => TOTAL=%.1f MiB\n", total_kb / 1024.0);
    fflush(stdout);
}

static void advance_next_target(probe_state_t *st);

static void on_buffer_rendered(WPEView *view, WPEBuffer *buffer, gpointer user_data) {
    (void)view;
    probe_state_t *st = (probe_state_t *)user_data;
    st->frames_seen++;
    if (WPE_IS_BUFFER_DMA_BUF(buffer)) {
        st->dmabuf_frames++;
        if (!st->logged_buffer_info) {
            WPEBufferDMABuf *db = WPE_BUFFER_DMA_BUF(buffer);
            snprintf(st->buffer_desc, sizeof(st->buffer_desc),
                     "DMA-BUF %dx%d fourcc=0x%08x planes=%u stride0=%u mod=0x%llx",
                     wpe_buffer_get_width(buffer),
                     wpe_buffer_get_height(buffer),
                     wpe_buffer_dma_buf_get_format(db),
                     wpe_buffer_dma_buf_get_n_planes(db),
                     wpe_buffer_dma_buf_get_stride(db, 0),
                     (unsigned long long)wpe_buffer_dma_buf_get_modifier(db));
            st->logged_buffer_info = TRUE;
        }
    } else if (WPE_IS_BUFFER_SHM(buffer)) {
        st->shm_frames++;
        if (!st->logged_buffer_info) {
            WPEBufferSHM *shm = WPE_BUFFER_SHM(buffer);
            snprintf(st->buffer_desc, sizeof(st->buffer_desc),
                     "SHM %dx%d fmt=%d stride=%u",
                     wpe_buffer_get_width(buffer),
                     wpe_buffer_get_height(buffer),
                     (int)wpe_buffer_shm_get_format(shm),
                     wpe_buffer_shm_get_stride(shm));
            st->logged_buffer_info = TRUE;
        }
    }
}

static WebKitWebView *on_create_popup(WebKitWebView *web_view,
                                      WebKitNavigationAction *action,
                                      gpointer user_data) {
    probe_state_t *st = (probe_state_t *)user_data;
    st->popups_created++;
    WebKitURIRequest *req = webkit_navigation_action_get_request(action);
    printf("  [POPUP] related-view created for %s\n",
           req ? webkit_uri_request_get_uri(req) : "(null)");
    return WEBKIT_WEB_VIEW(g_object_new(WEBKIT_TYPE_WEB_VIEW,
                                        "related-view", web_view,
                                        NULL));
}

static void on_js_eval_done(GObject *source, GAsyncResult *res, gpointer user_data) {
    probe_state_t *st = (probe_state_t *)user_data;
    GError *err = NULL;
    JSCValue *val = webkit_web_view_evaluate_javascript_finish(WEBKIT_WEB_VIEW(source), res, &err);
    if (err) {
        printf("  [JS-HINTS] error: %s\n", err->message);
        g_clear_error(&err);
    } else if (val) {
        char *s = jsc_value_to_string(val);
        printf("  [JS-HINTS] %s\n", s ? s : "(null)");
        g_free(s);
        g_object_unref(val);
    }
    report_rss("after-load");
    st->cur_idx++;
    advance_next_target(st);
}

static gboolean on_target_timeout(gpointer user_data) {
    probe_state_t *st = (probe_state_t *)user_data;
    st->timeout_id = 0;
    const probe_target_t *t = &st->targets[st->cur_idx];
    printf("  [TIMEOUT] %s after %ds (progress=%.0f%%, title=\"%s\")\n",
           t->url, t->timeout_sec,
           webkit_web_view_get_estimated_load_progress(st->view) * 100.0,
           webkit_web_view_get_title(st->view) ? webkit_web_view_get_title(st->view) : "");
    report_rss("timeout");
    st->cur_idx++;
    advance_next_target(st);
    return G_SOURCE_REMOVE;
}

static void on_load_changed(WebKitWebView *view, WebKitLoadEvent ev, gpointer user_data) {
    probe_state_t *st = (probe_state_t *)user_data;
    if (ev != WEBKIT_LOAD_FINISHED) return;
    if (st->cur_idx >= st->n_targets) return;

    if (st->timeout_id) {
        g_source_remove(st->timeout_id);
        st->timeout_id = 0;
    }

    double elapsed_ms = (g_get_monotonic_time() - st->load_start_us) / 1000.0;
    const char *title = webkit_web_view_get_title(view);
    const char *final_uri = webkit_web_view_get_uri(view);
    printf("  [LOADED] %.0f ms | title=\"%s\" | final=%s | frames=%u (dmabuf=%u shm=%u)\n",
           elapsed_ms, title ? title : "", final_uri ? final_uri : "",
           st->frames_seen, st->dmabuf_frames, st->shm_frames);
    if (st->logged_buffer_info) {
        printf("  [BUFFER] %s\n", st->buffer_desc);
    }
    fflush(stdout);

    /* Run link-hint DOM rect scan in an isolated script world — works even when
     * page JS markup is disabled (Reform JS-off default)! */
    webkit_web_view_evaluate_javascript(view, LINK_HINT_SCAN_JS, -1,
                                        "voyager-chrome", NULL, NULL,
                                        on_js_eval_done, st);
}

static gboolean on_load_failed(WebKitWebView *view, WebKitLoadEvent ev,
                               const char *failing_uri, GError *err,
                               gpointer user_data) {
    (void)view;
    (void)ev;
    (void)user_data;
    printf("  [LOAD-FAILED] %s : %s\n", failing_uri ? failing_uri : "",
           err ? err->message : "unknown");
    fflush(stdout);
    return FALSE;
}

static void on_web_process_terminated(WebKitWebView *view,
                                      WebKitWebProcessTerminationReason reason,
                                      gpointer user_data) {
    (void)view;
    (void)user_data;
    printf("  [CRASH] WPEWebProcess terminated (reason=%d)\n", (int)reason);
    fflush(stdout);
}

static void advance_next_target(probe_state_t *st) {
    if (st->cur_idx >= st->n_targets) {
        printf("\n=== SUMMARY ===\n");
        printf("Targets tested: %zu | total frames=%u (dmabuf=%u, shm=%u) | popups=%u\n",
               st->n_targets, st->frames_seen, st->dmabuf_frames, st->shm_frames,
               st->popups_created);
        g_main_loop_quit(st->loop);
        return;
    }

    const probe_target_t *t = &st->targets[st->cur_idx];
    printf("\n=== TARGET %zu/%zu: %s (js=%s) ===\n",
           st->cur_idx + 1, st->n_targets, t->url, t->js_enabled ? "ON" : "OFF");
    fflush(stdout);

    /* Toggle page JS via enable-javascript-markup so untrusted page scripts are
     * blocked while Voyager's own chrome JS (link hints, passwords, Folio) still runs
     * in an isolated script world. */
    webkit_settings_set_enable_javascript(st->settings, TRUE);
    webkit_settings_set_enable_javascript_markup(st->settings, t->js_enabled);
    st->load_start_us = g_get_monotonic_time();
    st->timeout_id = g_timeout_add_seconds((guint)t->timeout_sec, on_target_timeout, st);
    webkit_web_view_load_uri(st->view, t->url);
}

static void on_filter_saved(GObject *source, GAsyncResult *res, gpointer user_data) {
    probe_state_t *st = (probe_state_t *)user_data;
    GError *err = NULL;
    WebKitUserContentFilter *filter =
        webkit_user_content_filter_store_save_finish(WEBKIT_USER_CONTENT_FILTER_STORE(source), res, &err);
    if (err) {
        fprintf(stderr, "[FILTER] compile failed: %s\n", err->message);
        g_clear_error(&err);
    } else {
        webkit_user_content_manager_add_filter(st->ucm, filter);
        printf("[FILTER] Compiled & installed native C++ DFA content filter (%s)\n",
               webkit_user_content_filter_get_identifier(filter));
        webkit_user_content_filter_unref(filter);
    }
    fflush(stdout);
    report_rss("baseline-pre-nav");
    advance_next_target(st);
}

int main(int argc, char **argv) {
    gboolean reform_mode = FALSE;
    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--reform") == 0) reform_mode = TRUE;
    }

    printf("Voyager M0 WPE Probe — WebKit %u.%u.%u (WPEPlatform 2.54+, profile=%s)\n",
           webkit_get_major_version(),
           webkit_get_minor_version(),
           webkit_get_micro_version(),
           reform_mode ? "reform-4gb" : "desktop");
    fflush(stdout);

    probe_state_t st;
    memset(&st, 0, sizeof(st));
    st.loop = g_main_loop_new(NULL, FALSE);

    /* 1. Initialize WPEPlatform headless display (works with or without a compositor). */
    GError *err = NULL;
    st.display = wpe_display_headless_new();
    if (!st.display || !wpe_display_connect(st.display, &err)) {
        fprintf(stderr, "Failed to connect WPEDisplayHeadless: %s\n",
                err ? err->message : "unknown");
        return 1;
    }
    wpe_display_set_primary(st.display);
    printf("[DISPLAY] Connected WPEDisplayHeadless (%s)\n",
           G_OBJECT_TYPE_NAME(st.display));

    /* 2. Persistent or temp profile + Reform memory pressure settings. */
    char tmp_dir[] = "/tmp/voyager-m0-XXXXXX";
    if (!mkdtemp(tmp_dir)) {
        perror("mkdtemp");
        return 1;
    }
    char data_dir[256], cache_dir[256], filter_dir[256];
    snprintf(data_dir, sizeof(data_dir), "%s/data", tmp_dir);
    snprintf(cache_dir, sizeof(cache_dir), "%s/cache", tmp_dir);
    snprintf(filter_dir, sizeof(filter_dir), "%s/filters", tmp_dir);

    st.session = webkit_network_session_new(data_dir, cache_dir);

    WebKitMemoryPressureSettings *mps = webkit_memory_pressure_settings_new();
    webkit_memory_pressure_settings_set_memory_limit(mps, reform_mode ? 384 : 2048);
    /* Must set strict threshold before conservative threshold (assertion: conservative < strict). */
    webkit_memory_pressure_settings_set_strict_threshold(mps, 0.80);
    webkit_memory_pressure_settings_set_conservative_threshold(mps, 0.50);
    webkit_memory_pressure_settings_set_kill_threshold(mps, reform_mode ? 0.95 : 0.0);
    webkit_memory_pressure_settings_set_poll_interval(mps, 5.0);
    webkit_network_session_set_memory_pressure_settings(mps);
    webkit_memory_pressure_settings_free(mps);

    /* In Reform mode, avoid hoarding prior-navigation WPEWebProcesses in back-forward cache. */
    WebKitWebContext *web_ctx = webkit_web_context_get_default();
    if (reform_mode) {
        webkit_web_context_set_cache_model(web_ctx, WEBKIT_CACHE_MODEL_DOCUMENT_VIEWER);
    }
    printf("[MEM] Configured memory pressure (limit=%u MiB, cache-model=%s)\n",
           reform_mode ? 384u : 2048u,
           reform_mode ? "DOCUMENT_VIEWER" : "WEB_BROWSER");

    /* 3. Settings & UserContentManager. */
    st.settings = webkit_settings_new();
    webkit_settings_set_enable_developer_extras(st.settings, TRUE);
    webkit_settings_set_enable_smooth_scrolling(st.settings, TRUE);
    webkit_settings_set_media_playback_requires_user_gesture(st.settings, TRUE);

    st.ucm = webkit_user_content_manager_new();
    st.filter_store = webkit_user_content_filter_store_new(filter_dir);

    /* 4. Create WebKitWebView on WPEPlatform display. */
    st.view = WEBKIT_WEB_VIEW(g_object_new(WEBKIT_TYPE_WEB_VIEW,
                                           "network-session", st.session,
                                           "settings", st.settings,
                                           "user-content-manager", st.ucm,
                                           NULL));

    WPEView *wpe_view = webkit_web_view_get_wpe_view(st.view);
    if (wpe_view) {
        printf("[WPEView] %s (initial %dx%d scale=%.2f)\n",
               G_OBJECT_TYPE_NAME(wpe_view),
               wpe_view_get_width(wpe_view),
               wpe_view_get_height(wpe_view),
               wpe_view_get_scale(wpe_view));
        wpe_view_resized(wpe_view, 1280, 720);
        wpe_view_map(wpe_view);
        g_signal_connect(wpe_view, "buffer-rendered", G_CALLBACK(on_buffer_rendered), &st);
    }

    g_signal_connect(st.view, "load-changed", G_CALLBACK(on_load_changed), &st);
    g_signal_connect(st.view, "load-failed", G_CALLBACK(on_load_failed), &st);
    g_signal_connect(st.view, "create", G_CALLBACK(on_create_popup), &st);
    g_signal_connect(st.view, "web-process-terminated", G_CALLBACK(on_web_process_terminated), &st);

    /* 5. Probe matrix: JS-OFF speed, old.reddit, www.reddit, GitHub, Gmail entry. */
    static const probe_target_t k_targets[] = {
        { "https://old.reddit.com/",    FALSE, 20 },
        { "https://old.reddit.com/",    TRUE,  20 },
        { "https://www.reddit.com/",    TRUE,  25 },
        { "https://github.com/cl-LILAC", TRUE, 25 },
        { "https://mail.google.com/",   TRUE,  25 },
    };
    st.targets = k_targets;
    st.n_targets = sizeof(k_targets) / sizeof(k_targets[0]);

    /* 6. Compile content filter first, then run targets sequentially. */
    GBytes *filter_bytes = g_bytes_new_static(SAMPLE_FILTER_JSON, strlen(SAMPLE_FILTER_JSON));
    webkit_user_content_filter_store_save(st.filter_store, "voyager-m0-sample",
                                          filter_bytes, NULL, on_filter_saved, &st);
    g_bytes_unref(filter_bytes);

    g_main_loop_run(st.loop);

    g_clear_object(&st.view);
    g_clear_object(&st.filter_store);
    g_clear_object(&st.ucm);
    g_clear_object(&st.settings);
    g_clear_object(&st.session);
    g_clear_object(&st.display);
    g_main_loop_unref(st.loop);
    return 0;
}
