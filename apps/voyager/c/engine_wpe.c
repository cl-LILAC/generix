/*
 * engine_wpe.c — WPE WebKit 2.54+ multi-profile / multi-tab engine core.
 *
 * Implements:
 *   - WebKitMemoryPressureSettings (strict < conservative ordering fixed)
 *     applied to both WebKitWebContext and WebKitNetworkSession
 *   - Reform DOCUMENT_VIEWER cache model to cap PSON/back-forward RAM
 *   - Native C++ WebKitUserContentFilterStore (Safari JSON DFA blocklists)
 *   - enable-javascript-markup policy toggle + isolated "voyager-chrome" world
 *   - Synchronous WebKitWebView::create (related-view) OAuth popups (Gmail)
 *   - Downloads, File Chooser, custom-scheme handoff (gopher/gemini/generix),
 *     Find-in-page, link hover URL, and WPEWebProcess crash recovery.
 */

#include "voyager_wpe.h"

#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

static void ensure_dir_p(const char *path) {
    if (!path || !path[0]) return;
    g_mkdir_with_parents(path, 0700);
}

static void free_profile(gpointer p) {
    VoyagerProfile *prof = (VoyagerProfile *)p;
    if (!prof) return;
    if (prof->filters) g_hash_table_destroy(prof->filters);
    g_clear_object(&prof->filter_store);
    g_clear_object(&prof->ucm);
    g_clear_object(&prof->session);
    g_free(prof->id);
    g_free(prof->data_dir);
    g_free(prof->cache_dir);
    g_free(prof->filter_dir);
    g_free(prof);
}

static void free_download(gpointer p) {
    VoyagerDownload *dl = (VoyagerDownload *)p;
    if (!dl) return;
    g_clear_object(&dl->download);
    g_free(dl->dest_path);
    g_free(dl);
}

static void clear_pending_tls(VoyagerTab *tab) {
    if (!tab) return;
    g_clear_object(&tab->pending_tls_cert);
    g_clear_pointer(&tab->pending_tls_host, g_free);
    g_clear_pointer(&tab->pending_tls_url, g_free);
    g_clear_pointer(&tab->pending_tls_fp, g_free);
}

static void clear_pending_dialog(VoyagerTab *tab) {
    if (!tab || !tab->pending_dialog) return;
    webkit_script_dialog_close(tab->pending_dialog);
    webkit_script_dialog_unref(tab->pending_dialog);
    tab->pending_dialog = NULL;
    tab->pending_dialog_req = 0;
}

static void free_tab(gpointer p) {
    VoyagerTab *tab = (VoyagerTab *)p;
    if (!tab) return;
    if (tab->daemon && tab->daemon->surface_ops && tab->daemon->surface_ops->detach_tab) {
        tab->daemon->surface_ops->detach_tab(tab->daemon, tab);
    }
    if (tab->pending_fc) {
        webkit_file_chooser_request_cancel(tab->pending_fc);
        g_clear_object(&tab->pending_fc);
    }
    clear_pending_dialog(tab);
    clear_pending_tls(tab);
    g_clear_object(&tab->web_view);
    g_clear_object(&tab->settings);
    g_free(tab->last_hover_url);
    g_free(tab);
}

gboolean voyager_engine_init(VoyagerDaemon *d) {
    d->profiles = g_hash_table_new_full(g_str_hash, g_str_equal, NULL, free_profile);
    d->tabs = g_hash_table_new_full(g_direct_hash, g_direct_equal, NULL, free_tab);
    d->downloads = g_hash_table_new_full(g_direct_hash, g_direct_equal, NULL, free_download);
    d->tls_pins = g_hash_table_new_full(g_str_hash, g_str_equal, g_free, NULL);
    d->next_popup_tab_id = 100000u;
    d->next_download_id = 1u;
    d->next_fc_req_id = 1u;
    d->next_dialog_req_id = 1u;

    /* Apply WebKitMemoryPressureSettings to BOTH WebKitWebContext & WebKitNetworkSession.
     * Note: strict MUST be set before conservative (WebKit asserts conservative < strict). */
    WebKitMemoryPressureSettings *mps = webkit_memory_pressure_settings_new();
    guint limit = d->mem_limit_mb ? d->mem_limit_mb : (d->reform_mode ? 384u : 2048u);
    webkit_memory_pressure_settings_set_memory_limit(mps, limit);
    webkit_memory_pressure_settings_set_strict_threshold(mps, 0.80);
    webkit_memory_pressure_settings_set_conservative_threshold(mps, 0.50);
    webkit_memory_pressure_settings_set_kill_threshold(mps, d->reform_mode ? 0.95 : 0.0);
    webkit_memory_pressure_settings_set_poll_interval(mps, 5.0);

    webkit_network_session_set_memory_pressure_settings(mps);
    d->web_context = WEBKIT_WEB_CONTEXT(
        g_object_new(WEBKIT_TYPE_WEB_CONTEXT,
                     "memory-pressure-settings", mps,
                     NULL));
    webkit_memory_pressure_settings_free(mps);

    if (d->reform_mode) {
        webkit_web_context_set_cache_model(d->web_context, WEBKIT_CACHE_MODEL_DOCUMENT_VIEWER);
    } else {
        webkit_web_context_set_cache_model(d->web_context, WEBKIT_CACHE_MODEL_WEB_BROWSER);
    }

    return TRUE;
}

void voyager_engine_shutdown(VoyagerDaemon *d) {
    if (!d) return;
    if (d->tabs) {
        g_hash_table_destroy(d->tabs);
        d->tabs = NULL;
    }
    if (d->downloads) {
        g_hash_table_destroy(d->downloads);
        d->downloads = NULL;
    }
    if (d->profiles) {
        g_hash_table_destroy(d->profiles);
        d->profiles = NULL;
    }
    if (d->tls_pins) {
        g_hash_table_destroy(d->tls_pins);
        d->tls_pins = NULL;
    }
    g_clear_object(&d->web_context);
}

/* --------------------------------------------------------------------------
 * Downloads
 * -------------------------------------------------------------------------- */
static gboolean on_download_decide_dest(WebKitDownload *download,
                                        const char *suggested_filename,
                                        gpointer user_data) {
    VoyagerDownload *dl = (VoyagerDownload *)user_data;
    WebKitURIRequest *req = webkit_download_get_request(download);
    WebKitURIResponse *resp = webkit_download_get_response(download);
    const char *uri = req ? webkit_uri_request_get_uri(req) : "";
    const char *mime = resp ? webkit_uri_response_get_mime_type(resp) : "application/octet-stream";
    guint64 total = resp ? webkit_uri_response_get_content_length(resp) : 0;

    char *q_uri = voyager_sexp_quote(uri);
    char *q_name = voyager_sexp_quote(suggested_filename ? suggested_filename : "download");
    char *q_mime = voyager_sexp_quote(mime ? mime : "application/octet-stream");
    voyager_ctrl_sendf(dl->daemon,
                       "(:tab-download-start :dl %u :url %s :suggested-name %s :mime %s :total-bytes %llu)",
                       dl->id, q_uri, q_name, q_mime, (unsigned long long)total);
    g_free(q_uri);
    g_free(q_name);
    g_free(q_mime);
    return TRUE; /* Wait for :tab-download-reply to set destination or cancel */
}

static void on_download_received_data(WebKitDownload *download,
                                      guint64 data_length,
                                      gpointer user_data) {
    (void)data_length;
    VoyagerDownload *dl = (VoyagerDownload *)user_data;
    voyager_ctrl_sendf(dl->daemon,
                       "(:tab-download-progress :dl %u :received %llu :progress %.3f :state :running)",
                       dl->id,
                       (unsigned long long)webkit_download_get_received_data_length(download),
                       webkit_download_get_estimated_progress(download));
}

static void on_download_finished(WebKitDownload *download, gpointer user_data) {
    VoyagerDownload *dl = (VoyagerDownload *)user_data;
    char *q_dest = voyager_sexp_quote(webkit_download_get_destination(download));
    voyager_ctrl_sendf(dl->daemon,
                       "(:tab-download-progress :dl %u :received %llu :progress 1.000 :state :done :dest %s)",
                       dl->id,
                       (unsigned long long)webkit_download_get_received_data_length(download),
                       q_dest);
    g_free(q_dest);
    g_hash_table_remove(dl->daemon->downloads, GUINT_TO_POINTER(dl->id));
}

static void on_download_failed(WebKitDownload *download, GError *err, gpointer user_data) {
    (void)download;
    VoyagerDownload *dl = (VoyagerDownload *)user_data;
    char *q_err = voyager_sexp_quote(err ? err->message : "download failed");
    voyager_ctrl_sendf(dl->daemon, "(:tab-download-progress :dl %u :state :failed :error %s)",
                       dl->id, q_err);
    g_free(q_err);
    g_hash_table_remove(dl->daemon->downloads, GUINT_TO_POINTER(dl->id));
}

static void on_session_download_started(WebKitNetworkSession *session,
                                        WebKitDownload *download,
                                        gpointer user_data) {
    (void)session;
    VoyagerDaemon *d = (VoyagerDaemon *)user_data;
    VoyagerDownload *dl = g_new0(VoyagerDownload, 1);
    dl->id = d->next_download_id++;
    dl->daemon = d;
    dl->download = g_object_ref(download);
    g_hash_table_insert(d->downloads, GUINT_TO_POINTER(dl->id), dl);

    g_signal_connect(download, "decide-destination", G_CALLBACK(on_download_decide_dest), dl);
    g_signal_connect(download, "received-data", G_CALLBACK(on_download_received_data), dl);
    g_signal_connect(download, "finished", G_CALLBACK(on_download_finished), dl);
    g_signal_connect(download, "failed", G_CALLBACK(on_download_failed), dl);
}

void voyager_engine_download_reply(VoyagerDaemon *d, uint32_t dl_id,
                                   gboolean accept, const char *dest_path) {
    VoyagerDownload *dl = (VoyagerDownload *)g_hash_table_lookup(d->downloads, GUINT_TO_POINTER(dl_id));
    if (!dl || !dl->download) return;
    if (!accept || !dest_path || !dest_path[0]) {
        webkit_download_cancel(dl->download);
        return;
    }
    webkit_download_set_allow_overwrite(dl->download, TRUE);
    webkit_download_set_destination(dl->download, dest_path);
}

/* --------------------------------------------------------------------------
 * Profiles & Content Rule Filters
 * -------------------------------------------------------------------------- */
VoyagerProfile *voyager_engine_open_profile(VoyagerDaemon *d, const char *id,
                                            const char *data_dir, const char *cache_dir,
                                            gboolean ephemeral) {
    const char *pid = (id && id[0]) ? id : "default";
    VoyagerProfile *existing = (VoyagerProfile *)g_hash_table_lookup(d->profiles, pid);
    if (existing) return existing;

    VoyagerProfile *prof = g_new0(VoyagerProfile, 1);
    prof->id = g_strdup(pid);
    prof->ephemeral = ephemeral;

    if (ephemeral) {
        prof->session = webkit_network_session_new_ephemeral();
        prof->filter_dir = g_strdup_printf("%s/filters-%s", d->base_data_dir, pid);
    } else {
        prof->data_dir = data_dir && data_dir[0]
            ? g_strdup(data_dir)
            : g_strdup_printf("%s/profiles/%s/data", d->base_data_dir, pid);
        prof->cache_dir = cache_dir && cache_dir[0]
            ? g_strdup(cache_dir)
            : g_strdup_printf("%s/profiles/%s/cache", d->base_data_dir, pid);
        prof->filter_dir = g_strdup_printf("%s/profiles/%s/filters", d->base_data_dir, pid);
        ensure_dir_p(prof->data_dir);
        ensure_dir_p(prof->cache_dir);
        prof->session = webkit_network_session_new(prof->data_dir, prof->cache_dir);
        WebKitCookieManager *cm = webkit_network_session_get_cookie_manager(prof->session);
        if (cm) {
            char *cookie_db = g_strdup_printf("%s/cookies.sqlite", prof->data_dir);
            webkit_cookie_manager_set_persistent_storage(
                cm, cookie_db, WEBKIT_COOKIE_PERSISTENT_STORAGE_SQLITE);
            g_free(cookie_db);
        }
    }
    ensure_dir_p(prof->filter_dir);

    g_signal_connect(prof->session, "download-started",
                     G_CALLBACK(on_session_download_started), d);

    prof->ucm = webkit_user_content_manager_new();
    prof->filter_store = webkit_user_content_filter_store_new(prof->filter_dir);
    prof->filters = g_hash_table_new_full(g_str_hash, g_str_equal,
                                          g_free, (GDestroyNotify)webkit_user_content_filter_unref);

    g_hash_table_insert(d->profiles, prof->id, prof);
    return prof;
}

typedef struct {
    VoyagerDaemon  *daemon;
    char           *profile_id;
    char           *filter_id;
} FilterSaveCtx;

static void on_filter_compiled(GObject *source, GAsyncResult *res, gpointer user_data) {
    FilterSaveCtx *ctx = (FilterSaveCtx *)user_data;
    GError *err = NULL;
    WebKitUserContentFilter *filter =
        webkit_user_content_filter_store_save_finish(WEBKIT_USER_CONTENT_FILTER_STORE(source), res, &err);
    VoyagerProfile *prof = (VoyagerProfile *)g_hash_table_lookup(ctx->daemon->profiles, ctx->profile_id);
    if (err || !filter) {
        char *q_err = voyager_sexp_quote(err ? err->message : "unknown filter error");
        char *q_fid = voyager_sexp_quote(ctx->filter_id);
        voyager_ctrl_sendf(ctx->daemon, "(:filter-compiled :id %s :ok nil :error %s)", q_fid, q_err);
        g_free(q_err);
        g_free(q_fid);
        g_clear_error(&err);
    } else if (prof) {
        WebKitUserContentFilter *old =
            (WebKitUserContentFilter *)g_hash_table_lookup(prof->filters, ctx->filter_id);
        if (old) webkit_user_content_manager_remove_filter(prof->ucm, old);
        webkit_user_content_manager_add_filter(prof->ucm, filter);
        g_hash_table_replace(prof->filters, g_strdup(ctx->filter_id), filter);
        char *q_fid = voyager_sexp_quote(ctx->filter_id);
        voyager_ctrl_sendf(ctx->daemon, "(:filter-compiled :id %s :ok t)", q_fid);
        g_free(q_fid);
    } else {
        webkit_user_content_filter_unref(filter);
    }
    g_free(ctx->profile_id);
    g_free(ctx->filter_id);
    g_free(ctx);
}

void voyager_engine_set_filter_json(VoyagerDaemon *d, const char *profile_id,
                                    const char *filter_id, const char *json_str) {
    VoyagerProfile *prof = voyager_engine_open_profile(d, profile_id, NULL, NULL, FALSE);
    if (!prof || !json_str) return;
    FilterSaveCtx *ctx = g_new0(FilterSaveCtx, 1);
    ctx->daemon = d;
    ctx->profile_id = g_strdup(prof->id);
    ctx->filter_id = g_strdup(filter_id ? filter_id : "voyager-default");
    GBytes *bytes = g_bytes_new(json_str, strlen(json_str));
    webkit_user_content_filter_store_save(prof->filter_store, ctx->filter_id,
                                          bytes, NULL, on_filter_compiled, ctx);
    g_bytes_unref(bytes);
}

void voyager_engine_set_filter_file(VoyagerDaemon *d, const char *profile_id,
                                    const char *filter_id, const char *json_path) {
    VoyagerProfile *prof = voyager_engine_open_profile(d, profile_id, NULL, NULL, FALSE);
    if (!prof || !json_path) return;
    GFile *file = g_file_new_for_path(json_path);
    FilterSaveCtx *ctx = g_new0(FilterSaveCtx, 1);
    ctx->daemon = d;
    ctx->profile_id = g_strdup(prof->id);
    ctx->filter_id = g_strdup(filter_id ? filter_id : "voyager-default");
    webkit_user_content_filter_store_save_from_file(prof->filter_store, ctx->filter_id,
                                                    file, NULL, on_filter_compiled, ctx);
    g_object_unref(file);
}

/* --------------------------------------------------------------------------
 * Tab Lifecycle & WebView Signals
 * -------------------------------------------------------------------------- */
static void emit_tab_state(VoyagerTab *tab) {
    if (!tab || !tab->web_view || !tab->daemon) return;
    const char *uri = webkit_web_view_get_uri(tab->web_view);
    const char *title = webkit_web_view_get_title(tab->web_view);
    gboolean loading = webkit_web_view_is_loading(tab->web_view);
    double progress = webkit_web_view_get_estimated_load_progress(tab->web_view);
    gboolean can_back = webkit_web_view_can_go_back(tab->web_view);
    gboolean can_fwd = webkit_web_view_can_go_forward(tab->web_view);
    gboolean audible = webkit_web_view_is_playing_audio(tab->web_view);

    char *q_uri = voyager_sexp_quote(uri ? uri : "");
    char *q_title = voyager_sexp_quote(title ? title : "");
    voyager_ctrl_sendf(tab->daemon,
                       "(:tab-state :tab %u :url %s :title %s :loading %s :progress %.3f "
                       ":can-back %s :can-fwd %s :audible %s :js %s)",
                       tab->id, q_uri, q_title,
                       loading ? "t" : "nil", progress,
                       can_back ? "t" : "nil", can_fwd ? "t" : "nil",
                       audible ? "t" : "nil", tab->js_markup ? "t" : "nil");
    g_free(q_uri);
    g_free(q_title);
}

static void on_load_changed(WebKitWebView *v, WebKitLoadEvent ev, gpointer user_data) {
    (void)v;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    if (ev == WEBKIT_LOAD_STARTED || ev == WEBKIT_LOAD_COMMITTED) {
        tab->load_failed = FALSE;
    }
    if (ev == WEBKIT_LOAD_COMMITTED) {
        clear_pending_tls(tab);
    }
    emit_tab_state(tab);
    if (ev == WEBKIT_LOAD_FINISHED && !tab->pending_tls_cert && !tab->load_failed) {
        const char *uri = webkit_web_view_get_uri(tab->web_view);
        const char *title = webkit_web_view_get_title(tab->web_view);
        char *q_uri = voyager_sexp_quote(uri ? uri : "");
        char *q_title = voyager_sexp_quote(title ? title : "");
        voyager_ctrl_sendf(tab->daemon, "(:tab-loaded :tab %u :url %s :title %s)",
                           tab->id, q_uri, q_title);
        g_free(q_uri);
        g_free(q_title);
    }
}

static void on_notify_state(GObject *obj, GParamSpec *pspec, gpointer user_data) {
    (void)obj;
    (void)pspec;
    emit_tab_state((VoyagerTab *)user_data);
}

static void format_tls_errors(GTlsCertificateFlags flags, char *buf, size_t cap) {
    if (!buf || cap == 0) return;
    buf[0] = '\0';
    struct { GTlsCertificateFlags bit; const char *name; } map[] = {
        { G_TLS_CERTIFICATE_UNKNOWN_CA,    "unknown-ca" },
        { G_TLS_CERTIFICATE_BAD_IDENTITY,  "bad-identity" },
        { G_TLS_CERTIFICATE_NOT_ACTIVATED, "not-activated" },
        { G_TLS_CERTIFICATE_EXPIRED,       "expired" },
        { G_TLS_CERTIFICATE_REVOKED,       "revoked" },
        { G_TLS_CERTIFICATE_INSECURE,      "insecure" },
        { G_TLS_CERTIFICATE_GENERIC_ERROR, "generic-error" },
    };
    for (size_t i = 0; i < sizeof(map) / sizeof(map[0]); i++) {
        if (flags & map[i].bit) {
            if (buf[0]) g_strlcat(buf, ",", cap);
            g_strlcat(buf, map[i].name, cap);
        }
    }
    if (!buf[0]) g_strlcpy(buf, "untrusted-certificate", cap);
}

static char *cert_sha256_hex(GTlsCertificate *cert) {
    if (!cert) return g_strdup("");
    GByteArray *der = NULL;
    g_object_get(cert, "certificate", &der, NULL);
    if (!der || !der->data || der->len == 0) {
        if (der) g_byte_array_unref(der);
        return g_strdup("");
    }
    char *hex = g_compute_checksum_for_data(G_CHECKSUM_SHA256, der->data, der->len);
    g_byte_array_unref(der);
    return hex ? hex : g_strdup("");
}

static char *tls_pin_key(const char *host, const char *fp) {
    char *lh = g_ascii_strdown(host ? host : "", -1);
    char *lf = g_ascii_strdown(fp ? fp : "", -1);
    char *key = g_strdup_printf("%s\n%s", lh, lf);
    g_free(lh);
    g_free(lf);
    return key;
}

void voyager_engine_tls_pin_add(VoyagerDaemon *d, const char *host, const char *fingerprint) {
    if (!d || !d->tls_pins || !host || !host[0] || !fingerprint || !fingerprint[0]) return;
    g_hash_table_replace(d->tls_pins, tls_pin_key(host, fingerprint), GINT_TO_POINTER(1));
}

void voyager_engine_tls_pin_remove(VoyagerDaemon *d, const char *host, const char *fingerprint) {
    if (!d || !d->tls_pins || !host || !host[0]) return;
    if (fingerprint && fingerprint[0]) {
        char *key = tls_pin_key(host, fingerprint);
        g_hash_table_remove(d->tls_pins, key);
        g_free(key);
        return;
    }
    char *prefix = g_strdup_printf("%s\n", host);
    GHashTableIter iter;
    gpointer k, v;
    g_hash_table_iter_init(&iter, d->tls_pins);
    while (g_hash_table_iter_next(&iter, &k, &v)) {
        if (g_ascii_strncasecmp((const char *)k, prefix, strlen(prefix)) == 0) {
            g_hash_table_iter_remove(&iter);
        }
    }
    g_free(prefix);
}

typedef struct {
    VoyagerDaemon *daemon;
    uint32_t       tab_id;
    char          *url;
} DeferredReloadCtx;

static gboolean on_deferred_tls_reload(gpointer user_data) {
    DeferredReloadCtx *ctx = (DeferredReloadCtx *)user_data;
    VoyagerTab *tab = voyager_engine_find_tab(ctx->daemon, ctx->tab_id);
    if (tab && tab->web_view && ctx->url && ctx->url[0]) {
        webkit_web_view_load_uri(tab->web_view, ctx->url);
    }
    g_free(ctx->url);
    g_free(ctx);
    return G_SOURCE_REMOVE;
}

static gboolean on_load_failed_with_tls_errors(WebKitWebView *v,
                                               const char *failing_uri,
                                               GTlsCertificate *certificate,
                                               GTlsCertificateFlags errors,
                                               gpointer user_data) {
    (void)v;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    if (!tab || !failing_uri || !certificate) return FALSE;

    char *host = NULL;
    GUri *guri = g_uri_parse(failing_uri, G_URI_FLAGS_NONE, NULL);
    if (guri) {
        const char *h = g_uri_get_host(guri);
        if (h && h[0]) host = g_strdup(h);
        g_uri_unref(guri);
    }
    if (!host) host = g_strdup("");

    char *fp = cert_sha256_hex(certificate);
    if (tab->daemon && tab->daemon->tls_pins && host[0] && fp[0]) {
        char *pkey = tls_pin_key(host, fp);
        gboolean pinned = g_hash_table_contains(tab->daemon->tls_pins, pkey);
        g_free(pkey);
        if (pinned && tab->profile && tab->profile->session) {
            webkit_network_session_allow_tls_certificate_for_host(
                tab->profile->session, certificate, host);
            DeferredReloadCtx *rctx = g_new0(DeferredReloadCtx, 1);
            rctx->daemon = tab->daemon;
            rctx->tab_id = tab->id;
            rctx->url = g_strdup(failing_uri);
            g_idle_add(on_deferred_tls_reload, rctx);
            g_free(host);
            g_free(fp);
            return TRUE;
        }
    }

    clear_pending_tls(tab);
    tab->pending_tls_cert = g_object_ref(certificate);
    tab->pending_tls_host = host;
    tab->pending_tls_url = g_strdup(failing_uri);
    tab->pending_tls_fp = fp;

    char err_str[160];
    format_tls_errors(errors, err_str, sizeof(err_str));

    char *q_host = voyager_sexp_quote(tab->pending_tls_host);
    char *q_uri  = voyager_sexp_quote(tab->pending_tls_url);
    char *q_err  = voyager_sexp_quote(err_str);
    char *q_fp   = voyager_sexp_quote(tab->pending_tls_fp);
    voyager_ctrl_sendf(tab->daemon,
                       "(:tab-tls-error :tab %u :host %s :url %s :errors %s :fingerprint %s)",
                       tab->id, q_host, q_uri, q_err, q_fp);
    g_free(q_host);
    g_free(q_uri);
    g_free(q_err);
    g_free(q_fp);
    return TRUE;
}

void voyager_engine_allow_tls(VoyagerDaemon *d, uint32_t tab_id) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->profile || !tab->profile->session ||
        !tab->pending_tls_cert || !tab->pending_tls_host || !tab->pending_tls_host[0]) {
        return;
    }
    webkit_network_session_allow_tls_certificate_for_host(
        tab->profile->session, tab->pending_tls_cert, tab->pending_tls_host);
    char *reload_url = g_strdup(tab->pending_tls_url);
    clear_pending_tls(tab);
    if (reload_url && reload_url[0] && tab->web_view) {
        webkit_web_view_load_uri(tab->web_view, reload_url);
    }
    g_free(reload_url);
}

void voyager_engine_open_background(VoyagerDaemon *d, uint32_t parent_tab_id,
                                    const char *url) {
    if (!d || !url || !url[0]) return;
    if (!g_str_has_prefix(url, "http://") && !g_str_has_prefix(url, "https://")) return;
    char *q_uri = voyager_sexp_quote(url);
    voyager_ctrl_sendf(d, "(:tab-open-background :parent %u :url %s)", parent_tab_id, q_uri);
    g_free(q_uri);
}

static gboolean on_load_failed(WebKitWebView *v, WebKitLoadEvent ev,
                               const char *failing_uri, GError *err,
                               gpointer user_data) {
    (void)v;
    (void)ev;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    if (!tab) return FALSE;
    if (err && g_error_matches(err, WEBKIT_NETWORK_ERROR, WEBKIT_NETWORK_ERROR_CANCELLED)) {
        return FALSE;
    }
    if (err && g_error_matches(err, WEBKIT_POLICY_ERROR, WEBKIT_POLICY_ERROR_FRAME_LOAD_INTERRUPTED_BY_POLICY_CHANGE)) {
        return FALSE;
    }
    tab->load_failed = TRUE;
    char *q_uri = voyager_sexp_quote(failing_uri ? failing_uri : "");
    char *q_err = voyager_sexp_quote(err ? err->message : "load failed");
    voyager_ctrl_sendf(tab->daemon, "(:tab-load-failed :tab %u :url %s :error %s)",
                       tab->id, q_uri, q_err);
    g_free(q_uri);
    g_free(q_err);
    return TRUE;
}

static void on_mouse_target_changed(WebKitWebView *v, WebKitHitTestResult *hit,
                                    guint modifiers, gpointer user_data) {
    (void)v;
    (void)modifiers;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    const char *link = webkit_hit_test_result_context_is_link(hit)
        ? webkit_hit_test_result_get_link_uri(hit) : "";
    if (!link) link = "";
    if (tab->last_hover_url && strcmp(tab->last_hover_url, link) == 0) return;
    g_free(tab->last_hover_url);
    tab->last_hover_url = g_strdup(link);
    char *q_link = voyager_sexp_quote(link);
    voyager_ctrl_sendf(tab->daemon, "(:tab-hover :tab %u :url %s)", tab->id, q_link);
    g_free(q_link);
}

static gboolean is_external_generix_scheme(const char *uri, char *scheme_out, size_t cap) {
    if (!uri) return FALSE;
    const char *colon = strchr(uri, ':');
    if (!colon || colon == uri) return FALSE;
    size_t n = (size_t)(colon - uri);
    if (n >= cap) return FALSE;
    for (size_t i = 0; i < n; i++) scheme_out[i] = (char)g_ascii_tolower(uri[i]);
    scheme_out[n] = '\0';
    return (strcmp(scheme_out, "gopher") == 0 ||
            strcmp(scheme_out, "gemini") == 0 ||
            strcmp(scheme_out, "generix") == 0 ||
            strcmp(scheme_out, "mailto") == 0);
}

static gboolean on_decide_policy(WebKitWebView *v, WebKitPolicyDecision *decision,
                                 WebKitPolicyDecisionType type, gpointer user_data) {
    (void)v;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    if (type == WEBKIT_POLICY_DECISION_TYPE_NAVIGATION_ACTION ||
        type == WEBKIT_POLICY_DECISION_TYPE_NEW_WINDOW_ACTION) {
        WebKitNavigationPolicyDecision *nd = WEBKIT_NAVIGATION_POLICY_DECISION(decision);
        WebKitNavigationAction *act = webkit_navigation_policy_decision_get_navigation_action(nd);
        WebKitURIRequest *req = act ? webkit_navigation_action_get_request(act) : NULL;
        const char *uri = req ? webkit_uri_request_get_uri(req) : NULL;
        char scheme[32];
        if (uri && is_external_generix_scheme(uri, scheme, sizeof(scheme))) {
            char *q_uri = voyager_sexp_quote(uri);
            char *q_sch = voyager_sexp_quote(scheme);
            voyager_ctrl_sendf(tab->daemon, "(:tab-scheme-request :tab %u :scheme %s :url %s)",
                               tab->id, q_sch, q_uri);
            g_free(q_uri);
            g_free(q_sch);
            webkit_policy_decision_ignore(decision);
            return TRUE;
        }
        if (uri && act &&
            webkit_navigation_action_get_navigation_type(act) == WEBKIT_NAVIGATION_TYPE_LINK_CLICKED) {
            guint btn = webkit_navigation_action_get_mouse_button(act);
            guint mods = webkit_navigation_action_get_modifiers(act);
            gboolean open_bg = (btn == 2u) ||
                               (btn == 1u && (mods & WPE_MODIFIER_KEYBOARD_CONTROL));
            if (open_bg && (g_str_has_prefix(uri, "http://") || g_str_has_prefix(uri, "https://"))) {
                char *q_uri = voyager_sexp_quote(uri);
                voyager_ctrl_sendf(tab->daemon, "(:tab-open-background :parent %u :url %s)",
                                   tab->id, q_uri);
                g_free(q_uri);
                webkit_policy_decision_ignore(decision);
                return TRUE;
            }
        }
    } else if (type == WEBKIT_POLICY_DECISION_TYPE_RESPONSE) {
        WebKitResponsePolicyDecision *rd = WEBKIT_RESPONSE_POLICY_DECISION(decision);
        if (!webkit_response_policy_decision_is_mime_type_supported(rd)) {
            webkit_policy_decision_download(decision);
            return TRUE;
        }
    }
    return FALSE;
}

/* Synchronous WebKitWebView::create handler so window.open() / Gmail OAuth popups
 * receive a live WindowProxy immediately with shared related-view & cookies. */
static WebKitWebView *on_create_popup(WebKitWebView *web_view,
                                      WebKitNavigationAction *action,
                                      gpointer user_data) {
    VoyagerTab *parent = (VoyagerTab *)user_data;
    VoyagerDaemon *d = parent->daemon;
    WebKitURIRequest *req = action ? webkit_navigation_action_get_request(action) : NULL;
    const char *uri = req ? webkit_uri_request_get_uri(req) : "";
    gboolean gesture = action ? webkit_navigation_action_is_user_gesture(action) : FALSE;

    uint32_t child_id = d->next_popup_tab_id++;
    VoyagerTab *child = voyager_engine_create_tab(d, child_id, parent->profile->id,
                                                  parent->width, parent->height, parent->scale,
                                                  parent->js_markup, parent->images,
                                                  parent->autoplay, NULL, web_view);
    if (!child) return NULL;

    char *q_uri = voyager_sexp_quote(uri ? uri : "");
    char *q_tag = voyager_sexp_quote(child->surface_tag);
    voyager_ctrl_sendf(d,
                       "(:tab-popup-created :parent %u :tab %u :url %s :user-gesture %s :surface-tag %s)",
                       parent->id, child->id, q_uri, gesture ? "t" : "nil", q_tag);
    g_free(q_uri);
    g_free(q_tag);
    return child->web_view;
}

static gboolean on_run_file_chooser(WebKitWebView *v, WebKitFileChooserRequest *req,
                                    gpointer user_data) {
    (void)v;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    if (tab->pending_fc) {
        webkit_file_chooser_request_cancel(tab->pending_fc);
        g_clear_object(&tab->pending_fc);
    }
    tab->pending_fc = g_object_ref(req);
    tab->pending_fc_req = tab->daemon->next_fc_req_id++;
    gboolean mult = webkit_file_chooser_request_get_select_multiple(req);
    voyager_ctrl_sendf(tab->daemon, "(:tab-file-chooser :tab %u :req %u :multiple %s)",
                       tab->id, tab->pending_fc_req, mult ? "t" : "nil");
    return TRUE;
}

void voyager_engine_file_chooser_reply(VoyagerDaemon *d, uint32_t tab_id,
                                       uint32_t req_id, char **paths, int n_paths) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->pending_fc || tab->pending_fc_req != req_id) return;
    if (paths && n_paths > 0) {
        webkit_file_chooser_request_select_files(tab->pending_fc, (const char * const *)paths);
    } else {
        webkit_file_chooser_request_cancel(tab->pending_fc);
    }
    g_clear_object(&tab->pending_fc);
}

static gboolean on_script_dialog(WebKitWebView *v, WebKitScriptDialog *dialog,
                                 gpointer user_data) {
    (void)v;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    if (!tab || !dialog) return FALSE;
    clear_pending_dialog(tab);
    tab->pending_dialog = webkit_script_dialog_ref(dialog);
    tab->pending_dialog_req = tab->daemon->next_dialog_req_id++;

    const char *dtype = ":alert";
    switch (webkit_script_dialog_get_dialog_type(dialog)) {
        case WEBKIT_SCRIPT_DIALOG_ALERT:                dtype = ":alert"; break;
        case WEBKIT_SCRIPT_DIALOG_CONFIRM:              dtype = ":confirm"; break;
        case WEBKIT_SCRIPT_DIALOG_PROMPT:               dtype = ":prompt"; break;
        case WEBKIT_SCRIPT_DIALOG_BEFORE_UNLOAD_CONFIRM: dtype = ":before-unload"; break;
    }
    const char *msg = webkit_script_dialog_get_message(dialog);
    const char *def = (webkit_script_dialog_get_dialog_type(dialog) == WEBKIT_SCRIPT_DIALOG_PROMPT)
        ? webkit_script_dialog_prompt_get_default_text(dialog) : "";
    char *q_msg = voyager_sexp_quote(msg ? msg : "");
    char *q_def = voyager_sexp_quote(def ? def : "");
    voyager_ctrl_sendf(tab->daemon,
                       "(:tab-script-dialog :tab %u :req %u :type %s :message %s :default %s)",
                       tab->id, tab->pending_dialog_req, dtype, q_msg, q_def);
    g_free(q_msg);
    g_free(q_def);
    return TRUE;
}

void voyager_engine_script_dialog_reply(VoyagerDaemon *d, uint32_t tab_id,
                                        uint32_t req_id, gboolean accept,
                                        const char *text) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->pending_dialog) return;
    if (req_id != 0 && tab->pending_dialog_req != req_id) return;
    WebKitScriptDialogType dt = webkit_script_dialog_get_dialog_type(tab->pending_dialog);
    if (dt == WEBKIT_SCRIPT_DIALOG_CONFIRM || dt == WEBKIT_SCRIPT_DIALOG_BEFORE_UNLOAD_CONFIRM) {
        webkit_script_dialog_confirm_set_confirmed(tab->pending_dialog, accept);
    } else if (dt == WEBKIT_SCRIPT_DIALOG_PROMPT) {
        if (accept) webkit_script_dialog_prompt_set_text(tab->pending_dialog, text ? text : "");
        else webkit_script_dialog_prompt_set_text(tab->pending_dialog, NULL);
    }
    clear_pending_dialog(tab);
}

static void on_web_process_terminated(WebKitWebView *v,
                                      WebKitWebProcessTerminationReason reason,
                                      gpointer user_data) {
    (void)v;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    const char *rstr = (reason == WEBKIT_WEB_PROCESS_EXCEEDED_MEMORY_LIMIT) ? ":oom" : ":crash";
    voyager_ctrl_sendf(tab->daemon, "(:tab-crashed :tab %u :reason %s)", tab->id, rstr);
}

static void on_find_counted(WebKitFindController *fc, guint match_count, gpointer user_data) {
    (void)fc;
    VoyagerTab *tab = (VoyagerTab *)user_data;
    voyager_ctrl_sendf(tab->daemon, "(:tab-find-count :tab %u :count %u)", tab->id, match_count);
}

VoyagerTab *voyager_engine_create_tab(VoyagerDaemon *d, uint32_t tab_id,
                                      const char *profile_id,
                                      int width, int height, double scale,
                                      gboolean js_markup, gboolean images,
                                      gboolean autoplay, const char *ua,
                                      WebKitWebView *related_view) {
    if (!d || tab_id == 0) return NULL;
    voyager_engine_destroy_tab(d, tab_id);

    VoyagerProfile *prof = voyager_engine_open_profile(d, profile_id, NULL, NULL, FALSE);
    VoyagerTab *tab = g_new0(VoyagerTab, 1);
    tab->id = tab_id;
    tab->daemon = d;
    tab->profile = prof;
    tab->width = (width > 32) ? width : 1280;
    tab->height = (height > 32) ? height : 720;
    tab->scale = (scale > 0.1) ? scale : 1.0;
    tab->visible = TRUE;
    tab->js_markup = js_markup;
    tab->images = images;
    tab->autoplay = autoplay;
    tab->zoom = 1.0;
    tab->shm_fd = -1;

    snprintf(tab->surface_tag, sizeof(tab->surface_tag), "voyager:%s:%u",
             d->surface_token[0] ? d->surface_token : "local", tab_id);

    tab->settings = webkit_settings_new();
    /* Keep enable-javascript=TRUE so isolated "voyager-chrome" world always works
     * for link hints / passwords / Folio; control page JS via enable-javascript-markup. */
    webkit_settings_set_enable_javascript(tab->settings, TRUE);
    webkit_settings_set_enable_javascript_markup(tab->settings, js_markup);
    webkit_settings_set_auto_load_images(tab->settings, images);
    webkit_settings_set_media_playback_requires_user_gesture(tab->settings, !autoplay);
    webkit_settings_set_enable_smooth_scrolling(tab->settings, !d->reform_mode);
    webkit_settings_set_enable_webgl(tab->settings, !d->reform_mode);
    webkit_settings_set_enable_page_cache(tab->settings, !d->reform_mode);
    webkit_settings_set_enable_developer_extras(tab->settings, TRUE);
    if (ua && ua[0]) {
        webkit_settings_set_user_agent(tab->settings, ua);
    }

    if (related_view) {
        tab->web_view = WEBKIT_WEB_VIEW(
            g_object_new(WEBKIT_TYPE_WEB_VIEW,
                         "display", d->display,
                         "related-view", related_view,
                         "settings", tab->settings,
                         "user-content-manager", prof->ucm,
                         NULL));
    } else {
        tab->web_view = WEBKIT_WEB_VIEW(
            g_object_new(WEBKIT_TYPE_WEB_VIEW,
                         "display", d->display,
                         "web-context", d->web_context,
                         "network-session", prof->session,
                         "settings", tab->settings,
                         "user-content-manager", prof->ucm,
                         NULL));
    }

    tab->wpe_view = webkit_web_view_get_wpe_view(tab->web_view);

    g_signal_connect(tab->web_view, "load-changed", G_CALLBACK(on_load_changed), tab);
    g_signal_connect(tab->web_view, "load-failed", G_CALLBACK(on_load_failed), tab);
    g_signal_connect(tab->web_view, "load-failed-with-tls-errors",
                     G_CALLBACK(on_load_failed_with_tls_errors), tab);
    g_signal_connect(tab->web_view, "notify::title", G_CALLBACK(on_notify_state), tab);
    g_signal_connect(tab->web_view, "notify::uri", G_CALLBACK(on_notify_state), tab);
    g_signal_connect(tab->web_view, "notify::estimated-load-progress", G_CALLBACK(on_notify_state), tab);
    g_signal_connect(tab->web_view, "notify::is-playing-audio", G_CALLBACK(on_notify_state), tab);
    g_signal_connect(tab->web_view, "mouse-target-changed", G_CALLBACK(on_mouse_target_changed), tab);
    g_signal_connect(tab->web_view, "decide-policy", G_CALLBACK(on_decide_policy), tab);
    g_signal_connect(tab->web_view, "create", G_CALLBACK(on_create_popup), tab);
    g_signal_connect(tab->web_view, "run-file-chooser", G_CALLBACK(on_run_file_chooser), tab);
    g_signal_connect(tab->web_view, "script-dialog", G_CALLBACK(on_script_dialog), tab);
    g_signal_connect(tab->web_view, "web-process-terminated", G_CALLBACK(on_web_process_terminated), tab);

    WebKitFindController *fc = webkit_web_view_get_find_controller(tab->web_view);
    if (fc) {
        g_signal_connect(fc, "counted-matches", G_CALLBACK(on_find_counted), tab);
    }

    g_hash_table_insert(d->tabs, GUINT_TO_POINTER(tab_id), tab);

    if (d->surface_ops && d->surface_ops->attach_tab) {
        d->surface_ops->attach_tab(d, tab);
    }

    char *q_tag = voyager_sexp_quote(tab->surface_tag);
    voyager_ctrl_sendf(d, "(:tab-surface-ready :tab %u :surface-tag %s)", tab->id, q_tag);
    g_free(q_tag);
    return tab;
}

void voyager_engine_destroy_tab(VoyagerDaemon *d, uint32_t tab_id) {
    if (!d || !d->tabs) return;
    g_hash_table_remove(d->tabs, GUINT_TO_POINTER(tab_id));
}

VoyagerTab *voyager_engine_find_tab(VoyagerDaemon *d, uint32_t tab_id) {
    if (!d || !d->tabs) return NULL;
    return (VoyagerTab *)g_hash_table_lookup(d->tabs, GUINT_TO_POINTER(tab_id));
}

void voyager_engine_navigate(VoyagerDaemon *d, uint32_t tab_id, const char *url) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (tab && tab->web_view && url && url[0]) {
        tab->load_failed = FALSE;
        clear_pending_tls(tab);
        webkit_web_view_load_uri(tab->web_view, url);
    }
}

void voyager_engine_reload(VoyagerDaemon *d, uint32_t tab_id, gboolean bypass_cache) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->web_view) return;
    tab->load_failed = FALSE;
    if (bypass_cache) webkit_web_view_reload_bypass_cache(tab->web_view);
    else webkit_web_view_reload(tab->web_view);
}

void voyager_engine_stop(VoyagerDaemon *d, uint32_t tab_id) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (tab && tab->web_view) webkit_web_view_stop_loading(tab->web_view);
}

void voyager_engine_history(VoyagerDaemon *d, uint32_t tab_id, int delta) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->web_view) return;
    if (delta < 0 && webkit_web_view_can_go_back(tab->web_view)) {
        webkit_web_view_go_back(tab->web_view);
    } else if (delta > 0 && webkit_web_view_can_go_forward(tab->web_view)) {
        webkit_web_view_go_forward(tab->web_view);
    }
}

void voyager_engine_set_policy(VoyagerDaemon *d, uint32_t tab_id,
                               int js_markup, int images, int autoplay,
                               const char *ua) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->settings) return;
    if (js_markup >= 0) {
        tab->js_markup = (js_markup != 0);
        webkit_settings_set_enable_javascript_markup(tab->settings, tab->js_markup);
    }
    if (images >= 0) {
        tab->images = (images != 0);
        webkit_settings_set_auto_load_images(tab->settings, tab->images);
    }
    if (autoplay >= 0) {
        tab->autoplay = (autoplay != 0);
        webkit_settings_set_media_playback_requires_user_gesture(tab->settings, !tab->autoplay);
    }
    if (ua && ua[0]) {
        webkit_settings_set_user_agent(tab->settings, ua);
    }
    emit_tab_state(tab);
}

void voyager_engine_set_zoom(VoyagerDaemon *d, uint32_t tab_id, double zoom) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->web_view) return;
    if (zoom < 0.25) zoom = 0.25;
    if (zoom > 4.0) zoom = 4.0;
    tab->zoom = zoom;
    webkit_web_view_set_zoom_level(tab->web_view, zoom);
}

void voyager_engine_set_muted(VoyagerDaemon *d, uint32_t tab_id, gboolean muted) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->web_view) return;
    tab->muted = muted;
    webkit_web_view_set_is_muted(tab->web_view, muted);
}

void voyager_engine_set_visible(VoyagerDaemon *d, uint32_t tab_id, gboolean visible) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab) return;
    tab->visible = visible;
    if (d->surface_ops && d->surface_ops->set_visible) {
        d->surface_ops->set_visible(d, tab, visible);
    }
}

void voyager_engine_resize(VoyagerDaemon *d, uint32_t tab_id,
                           int width, int height, double scale) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab) return;
    if (width < 32) width = 32;
    if (height < 32) height = 32;
    tab->width = width;
    tab->height = height;
    tab->scale = scale;
    if (d->surface_ops && d->surface_ops->resize_tab) {
        d->surface_ops->resize_tab(d, tab, width, height, scale);
    }
}

typedef struct {
    VoyagerDaemon *daemon;
    uint32_t       tab_id;
    uint32_t       req_id;
} JsEvalCtx;

static void on_js_eval_finished(GObject *source, GAsyncResult *res, gpointer user_data) {
    JsEvalCtx *ctx = (JsEvalCtx *)user_data;
    GError *err = NULL;
    JSCValue *val = webkit_web_view_evaluate_javascript_finish(WEBKIT_WEB_VIEW(source), res, &err);
    if (err) {
        char *q_err = voyager_sexp_quote(err->message);
        voyager_ctrl_sendf(ctx->daemon, "(:tab-eval-result :tab %u :req %u :ok nil :error %s)",
                           ctx->tab_id, ctx->req_id, q_err);
        g_free(q_err);
        g_clear_error(&err);
    } else if (val) {
        char *s = jsc_value_to_string(val);
        char *q_val = voyager_sexp_quote(s ? s : "");
        voyager_ctrl_sendf(ctx->daemon, "(:tab-eval-result :tab %u :req %u :ok t :value %s)",
                           ctx->tab_id, ctx->req_id, q_val);
        g_free(q_val);
        g_free(s);
        g_object_unref(val);
    } else {
        voyager_ctrl_sendf(ctx->daemon, "(:tab-eval-result :tab %u :req %u :ok t :value \"\")",
                           ctx->tab_id, ctx->req_id);
    }
    g_free(ctx);
}

void voyager_engine_eval_js(VoyagerDaemon *d, uint32_t tab_id,
                            uint32_t req_id, const char *code) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->web_view || !code) {
        voyager_ctrl_sendf(d, "(:tab-eval-result :tab %u :req %u :ok nil :error \"no tab\")",
                           tab_id, req_id);
        return;
    }
    JsEvalCtx *ctx = g_new0(JsEvalCtx, 1);
    ctx->daemon = d;
    ctx->tab_id = tab_id;
    ctx->req_id = req_id;
    webkit_web_view_evaluate_javascript(tab->web_view, code, -1,
                                        "voyager-chrome", NULL, NULL,
                                        on_js_eval_finished, ctx);
}

void voyager_engine_find(VoyagerDaemon *d, uint32_t tab_id,
                         const char *query, gboolean case_sensitive, int dir) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->web_view || !query) return;
    WebKitFindController *fc = webkit_web_view_get_find_controller(tab->web_view);
    if (!fc) return;
    const char *prev = webkit_find_controller_get_search_text(fc);
    if (prev && strcmp(prev, query) == 0) {
        if (dir < 0) webkit_find_controller_search_previous(fc);
        else webkit_find_controller_search_next(fc);
    } else {
        guint32 opts = WEBKIT_FIND_OPTIONS_WRAP_AROUND;
        if (!case_sensitive) opts |= WEBKIT_FIND_OPTIONS_CASE_INSENSITIVE;
        if (dir < 0) opts |= WEBKIT_FIND_OPTIONS_BACKWARDS;
        webkit_find_controller_count_matches(fc, query, opts, 1000);
        webkit_find_controller_search(fc, query, opts, 1000);
    }
}

void voyager_engine_find_clear(VoyagerDaemon *d, uint32_t tab_id) {
    VoyagerTab *tab = voyager_engine_find_tab(d, tab_id);
    if (!tab || !tab->web_view) return;
    WebKitFindController *fc = webkit_web_view_get_find_controller(tab->web_view);
    if (fc) webkit_find_controller_search_finish(fc);
}

void voyager_engine_set_color_scheme(VoyagerDaemon *d, gboolean dark) {
    if (!d) return;
    d->dark_mode = dark;
    if (d->display) {
        WPESettings *s = wpe_display_get_settings(d->display);
        if (s) {
            GVariant *v = g_variant_new_boolean(dark);
            wpe_settings_set_value(s, "dark-mode", v, WPE_SETTINGS_SOURCE_APPLICATION, NULL);
        }
    }
}
