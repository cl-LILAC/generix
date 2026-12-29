/*
 * c/generix_mpv/ctrl_proto.c — Non-blocking AF_UNIX SOCK_STREAM control protocol.
 *
 * Wire framing: 4-byte big-endian uint32 payload length + UTF-8 flat S-expression
 * plist (:OP :KEY VAL ...), matching voyager-wpe's framing with zero GLib/external
 * dependencies.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_mpv.h"

#include <arpa/inet.h>
#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>

char *gmpv_sexp_quote(const char *s) {
    if (!s) {
        char *empty = (char *)malloc(3);
        if (empty) memcpy(empty, "\"\"", 3);
        return empty;
    }
    size_t len = strlen(s);
    size_t cap = len * 2u + 4u;
    char *out = (char *)malloc(cap);
    if (!out) return NULL;
    size_t j = 0;
    out[j++] = '"';
    for (size_t i = 0; i < len; i++) {
        unsigned char c = (unsigned char)s[i];
        if (c == '\\' || c == '"') {
            out[j++] = '\\';
            out[j++] = (char)c;
        } else if (c == '\n') {
            out[j++] = '\\';
            out[j++] = 'n';
        } else if (c == '\r') {
            out[j++] = '\\';
            out[j++] = 'r';
        } else if (c == '\t') {
            out[j++] = '\\';
            out[j++] = 't';
        } else if (c < 0x20u) {
            out[j++] = ' ';
        } else {
            out[j++] = (char)c;
        }
    }
    out[j++] = '"';
    out[j] = '\0';
    return out;
}

void gmpv_load_req_free(gmpv_load_req_t *req) {
    if (!req) return;
    free(req->url);
    free(req->audio_url);
    free(req->title);
    free(req->sub_url);
    free(req->chapters_file);
    free(req->user_agent);
    for (int i = 0; i < req->n_headers && i < GMPV_MAX_HEADERS; i++) {
        free(req->headers[i]);
    }
    memset(req, 0, sizeof(*req));
}

static bool write_all_fd(int fd, const uint8_t *buf, size_t len) {
    size_t off = 0;
    int retries = 0;
    while (off < len) {
        ssize_t n = send(fd, buf + off, len - off, MSG_NOSIGNAL);
        if (n < 0) {
            if (errno == EINTR) continue;
            if ((errno == EAGAIN || errno == EWOULDBLOCK) && retries < 200) {
                retries++;
                usleep(500);
                continue;
            }
            return false;
        }
        if (n == 0) return false;
        off += (size_t)n;
        retries = 0;
    }
    return true;
}

void gmpv_ctrl_send_raw(gmpv_daemon_t *d, const char *sexp, size_t len) {
    if (!d || d->ctrl_client_fd < 0 || !sexp || len == 0 || len > GMPV_MAX_FRAME_LEN) return;
    uint32_t be_len = htonl((uint32_t)len);
    if (!write_all_fd(d->ctrl_client_fd, (const uint8_t *)&be_len, 4) ||
        !write_all_fd(d->ctrl_client_fd, (const uint8_t *)sexp, len)) {
        close(d->ctrl_client_fd);
        d->ctrl_client_fd = -1;
        d->ctrl_rx_len = 0;
    }
}

void gmpv_ctrl_sendf(gmpv_daemon_t *d, const char *fmt, ...) {
    if (!d || d->ctrl_client_fd < 0) return;
    char stack_buf[1024];
    va_list ap, ap2;
    va_start(ap, fmt);
    va_copy(ap2, ap);
    int n = vsnprintf(stack_buf, sizeof(stack_buf), fmt, ap);
    va_end(ap);
    if (n < 0) {
        va_end(ap2);
        return;
    }
    if ((size_t)n < sizeof(stack_buf)) {
        va_end(ap2);
        gmpv_ctrl_send_raw(d, stack_buf, (size_t)n);
        return;
    }
    char *heap = (char *)malloc((size_t)n + 1u);
    if (!heap) {
        va_end(ap2);
        return;
    }
    vsnprintf(heap, (size_t)n + 1u, fmt, ap2);
    va_end(ap2);
    gmpv_ctrl_send_raw(d, heap, (size_t)n);
    free(heap);
}

void gmpv_ctrl_send_ready(gmpv_daemon_t *d) {
    char *qver = gmpv_sexp_quote(d->mpv_version);
    char *qtag = gmpv_sexp_quote(d->surface_tag);
    gmpv_ctrl_sendf(d, "(:ready :version %s :render-mode %s :surface-tag %s :width %u :height %u)",
                    qver ? qver : "\"\"",
                    gmpv_render_mode_kw(d->render_mode),
                    qtag ? qtag : "\"\"",
                    d->width, d->height);
    free(qver);
    free(qtag);
}

void gmpv_ctrl_send_state(gmpv_daemon_t *d, bool force) {
    if (!d || d->ctrl_client_fd < 0) return;
    uint64_t now = gmpv_monotonic_ms();
    if (!force && !d->state_dirty) return;
    if (!force && (now - d->last_state_push_ms) < 120u) return;
    d->last_state_push_ms = now;
    d->state_dirty = false;
    gmpv_ctrl_sendf(d,
                    "(:state :playing %s :paused %s :idle %s :eof %s"
                    " :pos %.3f :dur %.3f :vol %.2f :muted %s :speed %.3f"
                    " :loop %s :sub-vis %s :has-sub %s :video-w %lld :video-h %lld"
                    " :frames %llu :top-rgb %u :bot-rgb %u :render-mode %s)",
                    d->playing ? "t" : "nil",
                    d->paused ? "t" : "nil",
                    d->idle_active ? "t" : "nil",
                    d->eof_reached ? "t" : "nil",
                    d->pos, d->dur, d->vol,
                    d->muted ? "t" : "nil",
                    d->speed,
                    d->loop_file ? "t" : "nil",
                    d->sub_vis ? "t" : "nil",
                    d->has_sub_track ? "t" : "nil",
                    (long long)d->video_w, (long long)d->video_h,
                    (unsigned long long)d->frames_rendered,
                    d->last_top_rgb, d->last_bot_rgb,
                    gmpv_render_mode_kw(d->render_mode));
}

void gmpv_ctrl_send_eof(gmpv_daemon_t *d, const char *reason) {
    char *qr = gmpv_sexp_quote(reason ? reason : "eof");
    gmpv_ctrl_sendf(d, "(:eof :reason %s)", qr ? qr : "\"eof\"");
    free(qr);
}

void gmpv_ctrl_send_error(gmpv_daemon_t *d, const char *message) {
    char *qm = gmpv_sexp_quote(message ? message : "unknown error");
    gmpv_ctrl_sendf(d, "(:error :message %s)", qm ? qm : "\"unknown\"");
    free(qm);
}

void gmpv_ctrl_send_track_loaded(gmpv_daemon_t *d) {
    char *qt = gmpv_sexp_quote(d->current_title);
    gmpv_ctrl_sendf(d, "(:track-loaded :title %s :dur %.3f :video-w %lld :video-h %lld)",
                    qt ? qt : "\"\"",
                    d->dur, (long long)d->video_w, (long long)d->video_h);
    free(qt);
}

/* --------------------------------------------------------------------------
 * Minimal S-expression plist parser: (:OP :K1 V1 :K2 V2 ...)
 * Supports symbols/keywords, quoted strings, numbers, t/nil, and flat string lists.
 * -------------------------------------------------------------------------- */
typedef struct {
    const char *p;
    const char *end;
} sexp_cur_t;

static void skip_ws(sexp_cur_t *c) {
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

static char *read_string(sexp_cur_t *c) {
    if (c->p >= c->end || *c->p != '"') return NULL;
    c->p++;
    size_t cap = 64, len = 0;
    char *buf = (char *)malloc(cap);
    if (!buf) return NULL;
    while (c->p < c->end) {
        char ch = *c->p++;
        if (ch == '"') {
            buf[len] = '\0';
            return buf;
        }
        if (ch == '\\' && c->p < c->end) {
            char esc = *c->p++;
            if (esc == 'n') ch = '\n';
            else if (esc == 'r') ch = '\r';
            else if (esc == 't') ch = '\t';
            else ch = esc;
        }
        if (len + 2u >= cap) {
            cap *= 2u;
            char *nb = (char *)realloc(buf, cap);
            if (!nb) {
                free(buf);
                return NULL;
            }
            buf = nb;
        }
        buf[len++] = ch;
    }
    free(buf);
    return NULL;
}

static char *read_atom(sexp_cur_t *c) {
    skip_ws(c);
    if (c->p >= c->end) return NULL;
    if (*c->p == '"') return read_string(c);
    const char *start = c->p;
    while (c->p < c->end) {
        unsigned char ch = (unsigned char)*c->p;
        if (isspace(ch) || ch == '(' || ch == ')' || ch == '"') break;
        c->p++;
    }
    size_t n = (size_t)(c->p - start);
    if (n == 0) return NULL;
    char *out = (char *)malloc(n + 1u);
    if (!out) return NULL;
    memcpy(out, start, n);
    out[n] = '\0';
    return out;
}

static void skip_value(sexp_cur_t *c) {
    skip_ws(c);
    if (c->p >= c->end) return;
    if (*c->p == '"') {
        char *s = read_string(c);
        free(s);
    } else if (*c->p == '(') {
        c->p++;
        int depth = 1;
        while (c->p < c->end && depth > 0) {
            skip_ws(c);
            if (c->p >= c->end) break;
            if (*c->p == '"') {
                char *s = read_string(c);
                free(s);
            } else if (*c->p == '(') {
                depth++;
                c->p++;
            } else if (*c->p == ')') {
                depth--;
                c->p++;
            } else {
                c->p++;
            }
        }
    } else {
        char *a = read_atom(c);
        free(a);
    }
}

static bool parse_bool_atom(const char *s) {
    if (!s || !s[0]) return false;
    return !(strcasecmp(s, "nil") == 0 || strcmp(s, "0") == 0 || strcasecmp(s, "false") == 0);
}

static void handle_command(gmpv_daemon_t *d, const char *buf, size_t len) {
    sexp_cur_t c = { buf, buf + len };
    skip_ws(&c);
    if (c.p >= c.end || *c.p != '(') return;
    c.p++;

    char *op = read_atom(&c);
    if (!op) return;

    if (strcasecmp(op, ":hello") == 0) {
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":surface-token") == 0) {
                char *v = read_atom(&c);
                if (v && v[0]) {
                    snprintf(d->surface_token, sizeof(d->surface_token), "%.127s", v);
                    snprintf(d->surface_tag, sizeof(d->surface_tag), "generix-mpv:%s:%u",
                             d->surface_token, d->bridge_id);
                }
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        if (!d->gxbr_mapped && d->gxbr_fd >= 0) {
            gmpv_surface_map(d);
        }
        gmpv_ctrl_send_ready(d);
    } else if (strcasecmp(op, ":load") == 0) {
        gmpv_load_req_t req;
        memset(&req, 0, sizeof(req));
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":url") == 0) {
                free(req.url);
                req.url = read_atom(&c);
            } else if (strcasecmp(k, ":audio-url") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0 && v[0]) {
                    free(req.audio_url);
                    req.audio_url = v;
                } else {
                    free(v);
                }
            } else if (strcasecmp(k, ":title") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0) {
                    free(req.title);
                    req.title = v;
                } else {
                    free(v);
                }
            } else if (strcasecmp(k, ":sub-url") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0 && v[0]) {
                    free(req.sub_url);
                    req.sub_url = v;
                } else {
                    free(v);
                }
            } else if (strcasecmp(k, ":chapters-file") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0 && v[0]) {
                    free(req.chapters_file);
                    req.chapters_file = v;
                } else {
                    free(v);
                }
            } else if (strcasecmp(k, ":user-agent") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0 && v[0]) {
                    free(req.user_agent);
                    req.user_agent = v;
                } else {
                    free(v);
                }
            } else if (strcasecmp(k, ":start") == 0) {
                char *v = read_atom(&c);
                if (v) req.start_sec = strtod(v, NULL);
                free(v);
            } else if (strcasecmp(k, ":volume") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0) {
                    req.volume = strtod(v, NULL);
                    req.has_volume = true;
                }
                free(v);
            } else if (strcasecmp(k, ":speed") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0) {
                    req.speed = strtod(v, NULL);
                    req.has_speed = true;
                }
                free(v);
            } else if (strcasecmp(k, ":muted") == 0) {
                char *v = read_atom(&c);
                if (v) {
                    req.muted = parse_bool_atom(v);
                    req.has_muted = true;
                }
                free(v);
            } else if (strcasecmp(k, ":loop") == 0) {
                char *v = read_atom(&c);
                if (v) {
                    req.loop = parse_bool_atom(v);
                    req.has_loop = true;
                }
                free(v);
            } else if (strcasecmp(k, ":headers") == 0) {
                skip_ws(&c);
                if (c.p < c.end && *c.p == '(') {
                    c.p++;
                    while (c.p < c.end) {
                        skip_ws(&c);
                        if (c.p >= c.end || *c.p == ')') {
                            if (c.p < c.end) c.p++;
                            break;
                        }
                        char *hv = read_atom(&c);
                        if (hv && hv[0] && req.n_headers < GMPV_MAX_HEADERS) {
                            req.headers[req.n_headers++] = hv;
                        } else {
                            free(hv);
                        }
                    }
                } else {
                    skip_value(&c);
                }
            } else {
                skip_value(&c);
            }
            free(k);
        }
        if (req.url && req.url[0]) {
            gmpv_engine_load(d, &req);
        }
        gmpv_load_req_free(&req);
    } else if (strcasecmp(op, ":play") == 0) {
        gmpv_engine_play(d);
    } else if (strcasecmp(op, ":pause") == 0) {
        gmpv_engine_pause(d);
    } else if (strcasecmp(op, ":toggle-pause") == 0) {
        gmpv_engine_toggle_pause(d);
    } else if (strcasecmp(op, ":stop") == 0) {
        gmpv_engine_stop(d);
    } else if (strcasecmp(op, ":seek") == 0) {
        double secs = 0.0;
        bool rel = false;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":seconds") == 0) {
                char *v = read_atom(&c);
                if (v) secs = strtod(v, NULL);
                free(v);
            } else if (strcasecmp(k, ":relative") == 0) {
                char *v = read_atom(&c);
                if (v) rel = parse_bool_atom(v);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_engine_seek(d, secs, rel);
    } else if (strcasecmp(op, ":set-volume") == 0) {
        double val = d->vol;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":value") == 0) {
                char *v = read_atom(&c);
                if (v) val = strtod(v, NULL);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_engine_set_volume(d, val);
    } else if (strcasecmp(op, ":set-mute") == 0) {
        bool val = !d->muted;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":value") == 0) {
                char *v = read_atom(&c);
                if (v) val = parse_bool_atom(v);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_engine_set_mute(d, val);
    } else if (strcasecmp(op, ":set-speed") == 0) {
        double val = 1.0;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":value") == 0) {
                char *v = read_atom(&c);
                if (v) val = strtod(v, NULL);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_engine_set_speed(d, val);
    } else if (strcasecmp(op, ":set-loop") == 0) {
        bool val = !d->loop_file;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":value") == 0) {
                char *v = read_atom(&c);
                if (v) val = parse_bool_atom(v);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_engine_set_loop(d, val);
    } else if (strcasecmp(op, ":cycle-sub") == 0) {
        gmpv_engine_cycle_sub(d);
    } else if (strcasecmp(op, ":set-sub-vis") == 0) {
        bool vis = !d->sub_vis;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":value") == 0) {
                char *v = read_atom(&c);
                if (v) vis = parse_bool_atom(v);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_engine_set_sub_vis(d, vis);
    } else if (strcasecmp(op, ":load-sub") == 0) {
        char *path = NULL;
        bool show_p = true;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":path") == 0) {
                free(path);
                path = read_atom(&c);
            } else if (strcasecmp(k, ":show") == 0) {
                char *v = read_atom(&c);
                if (v) show_p = parse_bool_atom(v);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        if (path && path[0]) {
            gmpv_engine_load_sub(d, path, show_p);
        }
        free(path);
    } else if (strcasecmp(op, ":set-sub-style") == 0) {
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":size") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0) d->sub_style.font_size = strtod(v, NULL);
                free(v);
            } else if (strcasecmp(k, ":border-size") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0) d->sub_style.border_size = strtod(v, NULL);
                free(v);
            } else if (strcasecmp(k, ":pos") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0) d->sub_style.pos = (int)strtol(v, NULL, 10);
                free(v);
            } else if (strcasecmp(k, ":color") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0 && v[0]) {
                    snprintf(d->sub_style.color, sizeof(d->sub_style.color), "%.31s", v);
                }
                free(v);
            } else if (strcasecmp(k, ":bg-color") == 0 || strcasecmp(k, ":back-color") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0 && v[0]) {
                    snprintf(d->sub_style.back_color, sizeof(d->sub_style.back_color), "%.31s", v);
                }
                free(v);
            } else if (strcasecmp(k, ":border-color") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0 && v[0]) {
                    snprintf(d->sub_style.border_color, sizeof(d->sub_style.border_color), "%.31s", v);
                }
                free(v);
            } else if (strcasecmp(k, ":border-style") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0) {
                    snprintf(d->sub_style.border_style, sizeof(d->sub_style.border_style), "%.31s", v);
                } else {
                    d->sub_style.border_style[0] = '\0';
                }
                free(v);
            } else if (strcasecmp(k, ":font") == 0) {
                char *v = read_atom(&c);
                if (v && strcasecmp(v, "nil") != 0) {
                    snprintf(d->sub_style.font, sizeof(d->sub_style.font), "%.127s", v);
                } else {
                    d->sub_style.font[0] = '\0';
                }
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_engine_apply_sub_style(d);
    } else if (strcasecmp(op, ":resize") == 0) {
        uint32_t w = d->width, h = d->height;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":width") == 0) {
                char *v = read_atom(&c);
                if (v) w = (uint32_t)strtoul(v, NULL, 10);
                free(v);
            } else if (strcasecmp(k, ":height") == 0) {
                char *v = read_atom(&c);
                if (v) h = (uint32_t)strtoul(v, NULL, 10);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_surface_resize(d, w, h);
    } else if (strcasecmp(op, ":set-visible") == 0) {
        bool vis = true;
        while (c.p < c.end) {
            skip_ws(&c);
            if (c.p >= c.end || *c.p == ')') break;
            char *k = read_atom(&c);
            if (!k) break;
            if (strcasecmp(k, ":visible") == 0) {
                char *v = read_atom(&c);
                if (v) vis = parse_bool_atom(v);
                free(v);
            } else {
                skip_value(&c);
            }
            free(k);
        }
        gmpv_surface_set_visible(d, vis);
    } else if (strcasecmp(op, ":ping") == 0) {
        gmpv_ctrl_send_state(d, true);
    } else if (strcasecmp(op, ":shutdown") == 0) {
        d->running = false;
    }

    free(op);
}

bool gmpv_ctrl_start(gmpv_daemon_t *d, const char *sock_path) {
    if (!d || !sock_path || !sock_path[0]) return false;
    unlink(sock_path);
    int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (fd < 0) return false;

    struct sockaddr_un addr;
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    snprintf(addr.sun_path, sizeof(addr.sun_path), "%.107s", sock_path);
    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        close(fd);
        return false;
    }
    chmod(sock_path, 0600);
    if (listen(fd, 4) < 0) {
        close(fd);
        unlink(sock_path);
        return false;
    }

    d->ctrl_listen_fd = fd;
    snprintf(d->ctrl_sock_path, sizeof(d->ctrl_sock_path), "%.255s", sock_path);
    d->ctrl_rx_cap = 16384u;
    d->ctrl_rx = (uint8_t *)malloc(d->ctrl_rx_cap);
    d->ctrl_rx_len = 0;
    return d->ctrl_rx != NULL;
}

void gmpv_ctrl_stop(gmpv_daemon_t *d) {
    if (!d) return;
    if (d->ctrl_client_fd >= 0) {
        close(d->ctrl_client_fd);
        d->ctrl_client_fd = -1;
    }
    if (d->ctrl_listen_fd >= 0) {
        close(d->ctrl_listen_fd);
        d->ctrl_listen_fd = -1;
    }
    if (d->ctrl_sock_path[0]) {
        unlink(d->ctrl_sock_path);
        d->ctrl_sock_path[0] = '\0';
    }
    free(d->ctrl_rx);
    d->ctrl_rx = NULL;
    d->ctrl_rx_len = 0;
    d->ctrl_rx_cap = 0;
}

void gmpv_ctrl_accept(gmpv_daemon_t *d) {
    if (!d || d->ctrl_listen_fd < 0) return;
    int cfd = accept4(d->ctrl_listen_fd, NULL, NULL, SOCK_NONBLOCK | SOCK_CLOEXEC);
    if (cfd < 0) return;
    if (d->ctrl_client_fd >= 0) {
        close(d->ctrl_client_fd);
    }
    d->ctrl_client_fd = cfd;
    d->ctrl_rx_len = 0;
    gmpv_ctrl_send_ready(d);
}

void gmpv_ctrl_on_readable(gmpv_daemon_t *d) {
    if (!d || d->ctrl_client_fd < 0) return;
    uint8_t tmp[4096];
    for (;;) {
        ssize_t n = recv(d->ctrl_client_fd, tmp, sizeof(tmp), MSG_DONTWAIT);
        if (n == 0) {
            /* Control client closed cleanly — shut down daemon so no orphan survives. */
            close(d->ctrl_client_fd);
            d->ctrl_client_fd = -1;
            d->ctrl_rx_len = 0;
            d->running = false;
            return;
        }
        if (n < 0) {
            if (errno == EINTR) continue;
            if (errno == EAGAIN || errno == EWOULDBLOCK) break;
            close(d->ctrl_client_fd);
            d->ctrl_client_fd = -1;
            d->ctrl_rx_len = 0;
            d->running = false;
            return;
        }
        if (d->ctrl_rx_len + (size_t)n > d->ctrl_rx_cap) {
            size_t ncap = d->ctrl_rx_cap * 2u;
            while (ncap < d->ctrl_rx_len + (size_t)n) ncap *= 2u;
            if (ncap > GMPV_MAX_FRAME_LEN + 16u) {
                close(d->ctrl_client_fd);
                d->ctrl_client_fd = -1;
                d->ctrl_rx_len = 0;
                return;
            }
            uint8_t *nb = (uint8_t *)realloc(d->ctrl_rx, ncap);
            if (!nb) return;
            d->ctrl_rx = nb;
            d->ctrl_rx_cap = ncap;
        }
        memcpy(d->ctrl_rx + d->ctrl_rx_len, tmp, (size_t)n);
        d->ctrl_rx_len += (size_t)n;

        while (d->ctrl_rx_len >= 4u) {
            uint32_t be_len = 0;
            memcpy(&be_len, d->ctrl_rx, 4u);
            uint32_t flen = ntohl(be_len);
            if (flen == 0 || flen > GMPV_MAX_FRAME_LEN) {
                close(d->ctrl_client_fd);
                d->ctrl_client_fd = -1;
                d->ctrl_rx_len = 0;
                return;
            }
            if (d->ctrl_rx_len < 4u + (size_t)flen) break;
            handle_command(d, (const char *)(d->ctrl_rx + 4u), (size_t)flen);
            size_t rem = d->ctrl_rx_len - (4u + (size_t)flen);
            if (rem > 0) memmove(d->ctrl_rx, d->ctrl_rx + 4u + flen, rem);
            d->ctrl_rx_len = rem;
            if (!d->running) return;
        }
    }
}
