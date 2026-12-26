/*
 * ctrl_proto.c — Non-blocking AF_UNIX SOCK_STREAM VYGR v1 control protocol.
 *
 * Wire framing: 4-byte big-endian uint32 payload length + UTF-8 flat S-expression
 * plist: (:OP :KEY VAL ...). Zero external parser dependencies.
 */

#include "voyager_wpe.h"

#include <arpa/inet.h>
#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <glib-unix.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>

#define VYGR_MAX_FRAME_LEN (4u * 1024u * 1024u)

char *voyager_sexp_quote(const char *s) {
    if (!s) return g_strdup("\"\"");
    GString *out = g_string_sized_new(strlen(s) + 8);
    g_string_append_c(out, '"');
    for (const unsigned char *p = (const unsigned char *)s; *p; p++) {
        unsigned char c = *p;
        if (c == '\\' || c == '"') {
            g_string_append_c(out, '\\');
            g_string_append_c(out, (char)c);
        } else if (c == '\n') {
            g_string_append(out, "\\n");
        } else if (c == '\r') {
            g_string_append(out, "\\r");
        } else if (c == '\t') {
            g_string_append(out, "\\t");
        } else if (c < 0x20) {
            g_string_append_c(out, ' ');
        } else {
            g_string_append_c(out, (char)c);
        }
    }
    g_string_append_c(out, '"');
    return g_string_free(out, FALSE);
}

static gboolean write_all_fd(int fd, const uint8_t *buf, size_t len) {
    size_t off = 0;
    while (off < len) {
        ssize_t n = send(fd, buf + off, len - off, MSG_NOSIGNAL);
        if (n < 0) {
            if (errno == EINTR) continue;
            if (errno == EAGAIN || errno == EWOULDBLOCK) {
                g_usleep(500);
                continue;
            }
            return FALSE;
        }
        if (n == 0) return FALSE;
        off += (size_t)n;
    }
    return TRUE;
}

void voyager_ctrl_send_raw(VoyagerDaemon *d, const char *sexp, size_t len) {
    if (!d || d->ctrl_client_fd < 0 || !sexp || len == 0 || len > VYGR_MAX_FRAME_LEN) return;
    uint32_t be_len = htonl((uint32_t)len);
    if (!write_all_fd(d->ctrl_client_fd, (const uint8_t *)&be_len, 4) ||
        !write_all_fd(d->ctrl_client_fd, (const uint8_t *)sexp, len)) {
        /* Client disconnected; rx loop will clean up */
    }
}

void voyager_ctrl_sendf(VoyagerDaemon *d, const char *fmt, ...) {
    if (!d || d->ctrl_client_fd < 0) return;
    va_list ap;
    va_start(ap, fmt);
    char *msg = g_strdup_vprintf(fmt, ap);
    va_end(ap);
    if (msg) {
        voyager_ctrl_send_raw(d, msg, strlen(msg));
        g_free(msg);
    }
}

/* --------------------------------------------------------------------------
 * Minimal S-expression plist parser: (:OP :K1 V1 :K2 V2 ...)
 * Supports symbols/keywords, quoted strings (with \n \r \t \\ \"), numbers,
 * booleans (t / nil), and flat string lists ("a" "b").
 * -------------------------------------------------------------------------- */
typedef struct {
    const char *p;
    const char *end;
} SexpCursor;

static void skip_ws(SexpCursor *c) {
    while (c->p < c->end) {
        unsigned char ch = (unsigned char)*c->p;
        if (isspace(ch)) {
            c->p++;
        } else if (ch == ';') {
            while (c->p < c->end && *c->p != '\n') c->p++;
        } else {
            break;
        }
    }
}

static char *read_string(SexpCursor *c) {
    if (c->p >= c->end || *c->p != '"') return NULL;
    c->p++;
    GString *s = g_string_new("");
    while (c->p < c->end) {
        char ch = *c->p++;
        if (ch == '"') return g_string_free(s, FALSE);
        if (ch == '\\' && c->p < c->end) {
            char esc = *c->p++;
            switch (esc) {
                case 'n': g_string_append_c(s, '\n'); break;
                case 'r': g_string_append_c(s, '\r'); break;
                case 't': g_string_append_c(s, '\t'); break;
                default:  g_string_append_c(s, esc);  break;
            }
        } else {
            g_string_append_c(s, ch);
        }
    }
    g_string_free(s, TRUE);
    return NULL;
}

static char *read_atom(SexpCursor *c) {
    skip_ws(c);
    if (c->p >= c->end) return NULL;
    if (*c->p == '"') return read_string(c);
    const char *start = c->p;
    while (c->p < c->end) {
        unsigned char ch = (unsigned char)*c->p;
        if (isspace(ch) || ch == '(' || ch == ')' || ch == '"') break;
        c->p++;
    }
    if (c->p == start) return NULL;
    return g_strndup(start, (gsize)(c->p - start));
}

static void skip_form(SexpCursor *c) {
    skip_ws(c);
    if (c->p >= c->end) return;
    if (*c->p == '(') {
        int depth = 0;
        while (c->p < c->end) {
            if (*c->p == '"') {
                char *s = read_string(c);
                g_free(s);
            } else if (*c->p == '(') {
                depth++;
                c->p++;
            } else if (*c->p == ')') {
                depth--;
                c->p++;
                if (depth <= 0) break;
            } else {
                c->p++;
            }
        }
    } else {
        char *a = read_atom(c);
        g_free(a);
    }
}

static char **read_string_list(SexpCursor *c, int *out_n) {
    *out_n = 0;
    skip_ws(c);
    if (c->p >= c->end) return NULL;
    if (*c->p != '(') {
        char *a = read_atom(c);
        g_free(a);
        return NULL;
    }
    c->p++; /* '(' */
    GPtrArray *arr = g_ptr_array_new();
    for (;;) {
        skip_ws(c);
        if (c->p >= c->end || *c->p == ')') {
            if (c->p < c->end) c->p++;
            break;
        }
        char *item = read_atom(c);
        if (!item) break;
        g_ptr_array_add(arr, item);
    }
    *out_n = (int)arr->len;
    g_ptr_array_add(arr, NULL);
    return (char **)g_ptr_array_free(arr, FALSE);
}

static gboolean atom_is_true(const char *a) {
    if (!a) return FALSE;
    return (g_ascii_strcasecmp(a, "t") == 0 ||
            g_ascii_strcasecmp(a, "true") == 0 ||
            strcmp(a, "1") == 0);
}

static int atom_to_tristate(const char *a) {
    if (!a) return -1;
    if (g_ascii_strcasecmp(a, "nil") == 0 || g_ascii_strcasecmp(a, "false") == 0 || strcmp(a, "0") == 0)
        return 0;
    return 1;
}

static void dispatch_command(VoyagerDaemon *d, const char *buf, size_t len) {
    SexpCursor c = { buf, buf + len };
    skip_ws(&c);
    if (c.p >= c.end || *c.p != '(') return;
    c.p++;

    char *op = read_atom(&c);
    if (!op) return;

    /* Common parsed fields */
    uint32_t tab_id = 0, req_id = 0, dl_id = 0;
    int width = 1280, height = 720, delta = 0, dir = 1;
    int js_markup = -1, images = -1, autoplay = -1;
    int muted = -1, visible = -1, bypass_cache = 0, case_sens = 0, ephemeral = 0, accept = 1, dark = -1;
    double scale = 1.0, zoom = 1.0;
    char *profile = NULL, *url = NULL, *code = NULL, *query = NULL;
    char *ua = NULL, *data_dir = NULL, *cache_dir = NULL, *dest = NULL;
    char *filter_id = NULL, *json_str = NULL, *json_path = NULL;
    char *token = NULL, *clip_text = NULL, *host = NULL, *fingerprint = NULL;
    char **paths = NULL;
    int n_paths = 0;

    for (;;) {
        skip_ws(&c);
        if (c.p >= c.end || *c.p == ')') break;
        char *key = read_atom(&c);
        if (!key) break;
        skip_ws(&c);
        if (g_ascii_strcasecmp(key, ":paths") == 0) {
            paths = read_string_list(&c, &n_paths);
            g_free(key);
            continue;
        }
        if (c.p < c.end && *c.p == '(') {
            skip_form(&c);
            g_free(key);
            continue;
        }
        char *val = read_atom(&c);
        if (!val) {
            g_free(key);
            break;
        }

        if (g_ascii_strcasecmp(key, ":tab") == 0) tab_id = (uint32_t)strtoul(val, NULL, 10);
        else if (g_ascii_strcasecmp(key, ":req") == 0) req_id = (uint32_t)strtoul(val, NULL, 10);
        else if (g_ascii_strcasecmp(key, ":dl") == 0) dl_id = (uint32_t)strtoul(val, NULL, 10);
        else if (g_ascii_strcasecmp(key, ":width") == 0) width = atoi(val);
        else if (g_ascii_strcasecmp(key, ":height") == 0) height = atoi(val);
        else if (g_ascii_strcasecmp(key, ":delta") == 0) delta = atoi(val);
        else if (g_ascii_strcasecmp(key, ":scale") == 0) scale = g_ascii_strtod(val, NULL);
        else if (g_ascii_strcasecmp(key, ":zoom") == 0) zoom = g_ascii_strtod(val, NULL);
        else if (g_ascii_strcasecmp(key, ":js") == 0) js_markup = atom_to_tristate(val);
        else if (g_ascii_strcasecmp(key, ":images") == 0) images = atom_to_tristate(val);
        else if (g_ascii_strcasecmp(key, ":autoplay") == 0) autoplay = atom_to_tristate(val);
        else if (g_ascii_strcasecmp(key, ":muted") == 0) muted = atom_to_tristate(val);
        else if (g_ascii_strcasecmp(key, ":visible") == 0) visible = atom_to_tristate(val);
        else if (g_ascii_strcasecmp(key, ":bypass-cache") == 0) bypass_cache = atom_is_true(val);
        else if (g_ascii_strcasecmp(key, ":case-sensitive") == 0) case_sens = atom_is_true(val);
        else if (g_ascii_strcasecmp(key, ":ephemeral") == 0) ephemeral = atom_is_true(val);
        else if (g_ascii_strcasecmp(key, ":accept") == 0) accept = atom_is_true(val);
        else if (g_ascii_strcasecmp(key, ":dark") == 0) dark = atom_to_tristate(val);
        else if (g_ascii_strcasecmp(key, ":direction") == 0)
            dir = (g_ascii_strcasecmp(val, ":prev") == 0 || g_ascii_strcasecmp(val, "prev") == 0) ? -1 : 1;
        else if (g_ascii_strcasecmp(key, ":profile") == 0 || g_ascii_strcasecmp(key, ":id") == 0) {
            g_free(profile); profile = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":url") == 0) {
            g_free(url); url = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":code") == 0) {
            g_free(code); code = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":query") == 0) {
            g_free(query); query = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":ua") == 0) {
            g_free(ua); ua = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":data-dir") == 0) {
            g_free(data_dir); data_dir = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":cache-dir") == 0) {
            g_free(cache_dir); cache_dir = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":dest") == 0) {
            g_free(dest); dest = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":filter-id") == 0) {
            g_free(filter_id); filter_id = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":rules-json") == 0) {
            g_free(json_str); json_str = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":rules-path") == 0) {
            g_free(json_path); json_path = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":surface-token") == 0) {
            g_free(token); token = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":text") == 0) {
            g_free(clip_text); clip_text = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":host") == 0) {
            g_free(host); host = g_strdup(val);
        } else if (g_ascii_strcasecmp(key, ":fingerprint") == 0 || g_ascii_strcasecmp(key, ":fp") == 0) {
            g_free(fingerprint); fingerprint = g_strdup(val);
        }

        g_free(key);
        g_free(val);
    }

    if (g_ascii_strcasecmp(op, ":hello") == 0) {
        if (token && token[0]) {
            g_strlcpy(d->surface_token, token, sizeof(d->surface_token));
        }
        voyager_ctrl_sendf(d, "(:ready :engine \"wpewebkit\" :version \"%u.%u.%u\" :surface-mode :%s :reform %s)",
                           webkit_get_major_version(),
                           webkit_get_minor_version(),
                           webkit_get_micro_version(),
                           d->surface_ops ? d->surface_ops->name : "headless",
                           d->reform_mode ? "t" : "nil");
    } else if (g_ascii_strcasecmp(op, ":ping") == 0) {
        voyager_ctrl_sendf(d, "(:pong :req %u)", req_id);
    } else if (g_ascii_strcasecmp(op, ":profile-open") == 0) {
        voyager_engine_open_profile(d, profile ? profile : "default", data_dir, cache_dir, ephemeral);
    } else if (g_ascii_strcasecmp(op, ":profile-set-filters") == 0) {
        const char *pid = profile ? profile : "default";
        const char *fid = filter_id ? filter_id : "voyager-default";
        if (json_path && json_path[0]) {
            voyager_engine_set_filter_file(d, pid, fid, json_path);
        } else if (json_str && json_str[0]) {
            voyager_engine_set_filter_json(d, pid, fid, json_str);
        }
    } else if (g_ascii_strcasecmp(op, ":tab-create") == 0) {
        voyager_engine_create_tab(d, tab_id, profile ? profile : "default",
                                  width, height, scale > 0.1 ? scale : 1.0,
                                  js_markup != 0, images != 0, autoplay == 1, ua, NULL);
    } else if (g_ascii_strcasecmp(op, ":tab-destroy") == 0) {
        voyager_engine_destroy_tab(d, tab_id);
    } else if (g_ascii_strcasecmp(op, ":tab-navigate") == 0) {
        if (url) voyager_engine_navigate(d, tab_id, url);
    } else if (g_ascii_strcasecmp(op, ":tab-reload") == 0) {
        voyager_engine_reload(d, tab_id, bypass_cache);
    } else if (g_ascii_strcasecmp(op, ":tab-stop") == 0) {
        voyager_engine_stop(d, tab_id);
    } else if (g_ascii_strcasecmp(op, ":tab-history") == 0) {
        voyager_engine_history(d, tab_id, delta);
    } else if (g_ascii_strcasecmp(op, ":tab-set-policy") == 0) {
        voyager_engine_set_policy(d, tab_id, js_markup, images, autoplay, ua);
    } else if (g_ascii_strcasecmp(op, ":tab-set-zoom") == 0) {
        voyager_engine_set_zoom(d, tab_id, zoom);
    } else if (g_ascii_strcasecmp(op, ":tab-set-muted") == 0) {
        voyager_engine_set_muted(d, tab_id, muted == 1);
    } else if (g_ascii_strcasecmp(op, ":tab-set-visible") == 0) {
        voyager_engine_set_visible(d, tab_id, visible != 0);
    } else if (g_ascii_strcasecmp(op, ":tab-resize") == 0) {
        voyager_engine_resize(d, tab_id, width, height, scale > 0.1 ? scale : 1.0);
    } else if (g_ascii_strcasecmp(op, ":tab-eval-js") == 0) {
        if (code) voyager_engine_eval_js(d, tab_id, req_id, code);
    } else if (g_ascii_strcasecmp(op, ":tab-find") == 0) {
        if (query) voyager_engine_find(d, tab_id, query, case_sens, dir);
    } else if (g_ascii_strcasecmp(op, ":tab-find-clear") == 0) {
        voyager_engine_find_clear(d, tab_id);
    } else if (g_ascii_strcasecmp(op, ":set-color-scheme") == 0) {
        if (dark >= 0) voyager_engine_set_color_scheme(d, dark == 1);
    } else if (g_ascii_strcasecmp(op, ":set-clipboard") == 0) {
        if (clip_text && d->surface_ops && d->surface_ops->set_clipboard) {
            d->surface_ops->set_clipboard(d, clip_text);
        }
    } else if (g_ascii_strcasecmp(op, ":tab-download-reply") == 0) {
        voyager_engine_download_reply(d, dl_id, accept, dest);
    } else if (g_ascii_strcasecmp(op, ":tab-file-chooser-reply") == 0) {
        voyager_engine_file_chooser_reply(d, tab_id, req_id, paths, n_paths);
    } else if (g_ascii_strcasecmp(op, ":tab-script-dialog-reply") == 0) {
        voyager_engine_script_dialog_reply(d, tab_id, req_id, accept, clip_text);
    } else if (g_ascii_strcasecmp(op, ":tab-allow-tls") == 0) {
        voyager_engine_allow_tls(d, tab_id);
    } else if (g_ascii_strcasecmp(op, ":tls-pin-add") == 0) {
        voyager_engine_tls_pin_add(d, host, fingerprint);
    } else if (g_ascii_strcasecmp(op, ":tls-pin-remove") == 0) {
        voyager_engine_tls_pin_remove(d, host, fingerprint);
    } else if (g_ascii_strcasecmp(op, ":shutdown") == 0) {
        voyager_ctrl_sendf(d, "(:bye)");
        if (d->loop) g_main_loop_quit(d->loop);
    }

    g_free(op);
    g_free(profile);
    g_free(url);
    g_free(code);
    g_free(query);
    g_free(ua);
    g_free(data_dir);
    g_free(cache_dir);
    g_free(dest);
    g_free(filter_id);
    g_free(json_str);
    g_free(json_path);
    g_free(token);
    g_free(clip_text);
    g_free(host);
    g_free(fingerprint);
    if (paths) g_strfreev(paths);
}

static void close_ctrl_client(VoyagerDaemon *d) {
    if (d->ctrl_client_src) {
        g_source_destroy(d->ctrl_client_src);
        g_source_unref(d->ctrl_client_src);
        d->ctrl_client_src = NULL;
    }
    if (d->ctrl_client_fd >= 0) {
        close(d->ctrl_client_fd);
        d->ctrl_client_fd = -1;
    }
    if (d->ctrl_rx_buf) {
        g_byte_array_set_size(d->ctrl_rx_buf, 0);
    }
}

static gboolean on_ctrl_client_io(int fd, GIOCondition cond, gpointer user_data) {
    VoyagerDaemon *d = (VoyagerDaemon *)user_data;
    if (cond & (G_IO_ERR | G_IO_HUP | G_IO_NVAL)) {
        close_ctrl_client(d);
        return G_SOURCE_REMOVE;
    }
    uint8_t tmp[8192];
    for (;;) {
        ssize_t n = recv(fd, tmp, sizeof(tmp), 0);
        if (n > 0) {
            g_byte_array_append(d->ctrl_rx_buf, tmp, (guint)n);
        } else if (n == 0) {
            close_ctrl_client(d);
            return G_SOURCE_REMOVE;
        } else {
            if (errno == EINTR) continue;
            if (errno == EAGAIN || errno == EWOULDBLOCK) break;
            close_ctrl_client(d);
            return G_SOURCE_REMOVE;
        }
    }

    while (d->ctrl_rx_buf->len >= 4) {
        uint32_t be_len = 0;
        memcpy(&be_len, d->ctrl_rx_buf->data, 4);
        uint32_t frame_len = ntohl(be_len);
        if (frame_len == 0 || frame_len > VYGR_MAX_FRAME_LEN) {
            close_ctrl_client(d);
            return G_SOURCE_REMOVE;
        }
        if (d->ctrl_rx_buf->len < 4 + frame_len) break;
        char *payload = g_strndup((const char *)(d->ctrl_rx_buf->data + 4), frame_len);
        g_byte_array_remove_range(d->ctrl_rx_buf, 0, 4 + frame_len);
        dispatch_command(d, payload, frame_len);
        g_free(payload);
    }
    return G_SOURCE_CONTINUE;
}

static gboolean on_ctrl_accept(int listen_fd, GIOCondition cond, gpointer user_data) {
    (void)cond;
    VoyagerDaemon *d = (VoyagerDaemon *)user_data;
    int cfd = accept4(listen_fd, NULL, NULL, SOCK_NONBLOCK | SOCK_CLOEXEC);
    if (cfd < 0) return G_SOURCE_CONTINUE;

    /* Replace any stale control client cleanly (single Generix session owner). */
    close_ctrl_client(d);
    d->ctrl_client_fd = cfd;
    d->ctrl_client_src = g_unix_fd_source_new(cfd, G_IO_IN | G_IO_HUP | G_IO_ERR);
    g_source_set_callback(d->ctrl_client_src, G_SOURCE_FUNC(on_ctrl_client_io), d, NULL);
    g_source_attach(d->ctrl_client_src, NULL);
    return G_SOURCE_CONTINUE;
}

gboolean voyager_ctrl_start(VoyagerDaemon *d, const char *sock_path) {
    if (!d || !sock_path || !sock_path[0]) return FALSE;
    g_strlcpy(d->ctrl_sock_path, sock_path, sizeof(d->ctrl_sock_path));
    d->ctrl_rx_buf = g_byte_array_new();

    unlink(sock_path);
    int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (fd < 0) return FALSE;

    struct sockaddr_un addr;
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    if (strlen(sock_path) >= sizeof(addr.sun_path)) {
        close(fd);
        return FALSE;
    }
    g_strlcpy(addr.sun_path, sock_path, sizeof(addr.sun_path));

    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        close(fd);
        return FALSE;
    }
    chmod(sock_path, 0600);
    if (listen(fd, 4) < 0) {
        close(fd);
        unlink(sock_path);
        return FALSE;
    }

    d->ctrl_listen_fd = fd;
    d->ctrl_listen_src = g_unix_fd_source_new(fd, G_IO_IN);
    g_source_set_callback(d->ctrl_listen_src, G_SOURCE_FUNC(on_ctrl_accept), d, NULL);
    g_source_attach(d->ctrl_listen_src, NULL);
    return TRUE;
}

void voyager_ctrl_stop(VoyagerDaemon *d) {
    if (!d) return;
    close_ctrl_client(d);
    if (d->ctrl_listen_src) {
        g_source_destroy(d->ctrl_listen_src);
        g_source_unref(d->ctrl_listen_src);
        d->ctrl_listen_src = NULL;
    }
    if (d->ctrl_listen_fd >= 0) {
        close(d->ctrl_listen_fd);
        d->ctrl_listen_fd = -1;
    }
    if (d->ctrl_sock_path[0]) {
        unlink(d->ctrl_sock_path);
        d->ctrl_sock_path[0] = '\0';
    }
    if (d->ctrl_rx_buf) {
        g_byte_array_unref(d->ctrl_rx_buf);
        d->ctrl_rx_buf = NULL;
    }
}
