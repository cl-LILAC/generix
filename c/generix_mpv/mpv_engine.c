/*
 * c/generix_mpv/mpv_engine.c — libmpv playback, property observation & render context.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_mpv.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#ifdef GMPV_HAVE_GL_DMABUF
#include <mpv/render_gl.h>
#endif

enum {
    PROP_PAUSE        = 1,
    PROP_IDLE_ACTIVE  = 2,
    PROP_EOF_REACHED  = 3,
    PROP_TIME_POS     = 4,
    PROP_DURATION     = 5,
    PROP_VOLUME       = 6,
    PROP_MUTE         = 7,
    PROP_SPEED        = 8,
    PROP_SUB_VIS      = 9,
    PROP_LOOP_FILE    = 10,
    PROP_VIDEO_W      = 11,
    PROP_VIDEO_H      = 12,
    PROP_MEDIA_TITLE  = 13
};

static void signal_efd(int fd) {
    if (fd < 0) return;
    uint64_t one = 1;
    ssize_t r = write(fd, &one, sizeof(one));
    (void)r;
}

static void on_mpv_wakeup(void *ctx) {
    gmpv_daemon_t *d = (gmpv_daemon_t *)ctx;
    signal_efd(d->mpv_wakeup_efd);
}

static void on_mpv_render_update(void *ctx) {
    gmpv_daemon_t *d = (gmpv_daemon_t *)ctx;
    signal_efd(d->render_wakeup_efd);
}

#ifdef GMPV_HAVE_GL_DMABUF
static void *get_egl_proc_address(void *ctx, const char *name) {
    (void)ctx;
    return (void *)eglGetProcAddress(name);
}
#endif

bool gmpv_engine_init(gmpv_daemon_t *d) {
    mpv_handle *mpv = mpv_create();
    if (!mpv) {
        fprintf(stderr, "generix-mpv: mpv_create() failed\n");
        return false;
    }

    mpv_set_option_string(mpv, "vo", "libmpv");
    mpv_set_option_string(mpv, "terminal", "no");
    mpv_set_option_string(mpv, "osc", "no");
    mpv_set_option_string(mpv, "osd-level", "0");
    mpv_set_option_string(mpv, "input-default-bindings", "no");
    mpv_set_option_string(mpv, "input-vo-keyboard", "no");
    mpv_set_option_string(mpv, "idle", "yes");
    mpv_set_option_string(mpv, "keep-open", "yes");
    mpv_set_option_string(mpv, "ytdl", "no");
    mpv_set_option_string(mpv, "sub-visibility", "no");
    mpv_set_option_string(mpv, "sub-ass-override", "force");
    mpv_set_option_string(mpv, "audio-client-name", "generix-mpv");
    mpv_set_option_string(mpv, "cache", "yes");
    mpv_set_option_string(mpv, "demuxer-max-bytes", "64MiB");
    mpv_set_option_string(mpv, "demuxer-max-back-bytes", "32MiB");

    if (d->headless_mode || d->no_audio) {
        mpv_set_option_string(mpv, "ao", "null");
    }

    if (d->render_mode == GMPV_RENDER_DMABUF) {
        mpv_set_option_string(mpv, "hwdec", "auto-safe");
        mpv_set_option_string(mpv, "gpu-hwdec-interop", "auto");
    } else {
        mpv_set_option_string(mpv, "hwdec", "no");
    }

    int rc = mpv_initialize(mpv);
    if (rc < 0) {
        fprintf(stderr, "generix-mpv: mpv_initialize() failed: %s\n", mpv_error_string(rc));
        mpv_destroy(mpv);
        return false;
    }

    d->mpv = mpv;
    d->vol = 100.0;
    d->speed = 1.0;
    d->idle_active = true;
    d->sub_style.font_size = 44.0;
    d->sub_style.border_size = 2.0;
    d->sub_style.pos = 95;
    snprintf(d->sub_style.color, sizeof(d->sub_style.color), "#FFFFFFFF");
    snprintf(d->sub_style.back_color, sizeof(d->sub_style.back_color), "#B8000000");
    snprintf(d->sub_style.border_color, sizeof(d->sub_style.border_color), "#FF000000");
    d->sub_style.border_style[0] = '\0';
    d->sub_style.font[0] = '\0';
    gmpv_engine_apply_sub_style(d);

    char *ver = mpv_get_property_string(mpv, "mpv-version");
    if (ver) {
        snprintf(d->mpv_version, sizeof(d->mpv_version), "%.63s", ver);
        mpv_free(ver);
    } else {
        unsigned long api = mpv_client_api_version();
        snprintf(d->mpv_version, sizeof(d->mpv_version), "libmpv-%lu.%lu",
                 (api >> 16) & 0xFFFFu, api & 0xFFFFu);
    }

    /* Create render context matching negotiated presentation path */
    mpv_render_context *mrc = NULL;
#ifdef GMPV_HAVE_GL_DMABUF
    if (d->render_mode == GMPV_RENDER_DMABUF) {
        mpv_opengl_init_params gl_init = {
            .get_proc_address = get_egl_proc_address,
            .get_proc_address_ctx = NULL,
        };
        mpv_render_param rparams[] = {
            { MPV_RENDER_PARAM_API_TYPE,           (void *)MPV_RENDER_API_TYPE_OPENGL },
            { MPV_RENDER_PARAM_OPENGL_INIT_PARAMS, &gl_init },
            { MPV_RENDER_PARAM_INVALID,            NULL }
        };
        rc = mpv_render_context_create(&mrc, mpv, rparams);
        if (rc < 0) {
            fprintf(stderr, "generix-mpv: OpenGL render context failed (%s), falling back to SW SHM\n",
                    mpv_error_string(rc));
            d->render_mode = (d->gxbr_fd >= 0) ? GMPV_RENDER_SHM : GMPV_RENDER_HEADLESS;
            mpv_set_property_string(mpv, "hwdec", "no");
        }
    }
#endif
    if (!mrc) {
        mpv_render_param rparams[] = {
            { MPV_RENDER_PARAM_API_TYPE, (void *)MPV_RENDER_API_TYPE_SW },
            { MPV_RENDER_PARAM_INVALID,  NULL }
        };
        rc = mpv_render_context_create(&mrc, mpv, rparams);
        if (rc < 0) {
            fprintf(stderr, "generix-mpv: SW render context failed: %s\n", mpv_error_string(rc));
            mpv_terminate_destroy(mpv);
            d->mpv = NULL;
            return false;
        }
    }

    d->mpv_rc = mrc;
    mpv_render_context_set_update_callback(mrc, on_mpv_render_update, d);

    /* Observe properties for zero-polling state updates */
    mpv_observe_property(mpv, PROP_PAUSE,       "pause",        MPV_FORMAT_FLAG);
    mpv_observe_property(mpv, PROP_IDLE_ACTIVE, "idle-active",  MPV_FORMAT_FLAG);
    mpv_observe_property(mpv, PROP_EOF_REACHED, "eof-reached",  MPV_FORMAT_FLAG);
    mpv_observe_property(mpv, PROP_TIME_POS,    "time-pos",     MPV_FORMAT_DOUBLE);
    mpv_observe_property(mpv, PROP_DURATION,    "duration",     MPV_FORMAT_DOUBLE);
    mpv_observe_property(mpv, PROP_VOLUME,      "volume",       MPV_FORMAT_DOUBLE);
    mpv_observe_property(mpv, PROP_MUTE,        "mute",         MPV_FORMAT_FLAG);
    mpv_observe_property(mpv, PROP_SPEED,       "speed",        MPV_FORMAT_DOUBLE);
    mpv_observe_property(mpv, PROP_SUB_VIS,     "sub-visibility", MPV_FORMAT_FLAG);
    mpv_observe_property(mpv, PROP_LOOP_FILE,   "loop-file",    MPV_FORMAT_STRING);
    mpv_observe_property(mpv, PROP_VIDEO_W,     "width",        MPV_FORMAT_INT64);
    mpv_observe_property(mpv, PROP_VIDEO_H,     "height",       MPV_FORMAT_INT64);
    mpv_observe_property(mpv, PROP_MEDIA_TITLE, "media-title",  MPV_FORMAT_STRING);

    mpv_set_wakeup_callback(mpv, on_mpv_wakeup, d);
    return true;
}

void gmpv_engine_shutdown(gmpv_daemon_t *d) {
    if (!d) return;
    if (d->mpv_rc) {
        mpv_render_context_set_update_callback(d->mpv_rc, NULL, NULL);
        mpv_render_context_free(d->mpv_rc);
        d->mpv_rc = NULL;
    }
    if (d->mpv) {
        mpv_set_wakeup_callback(d->mpv, NULL, NULL);
        mpv_terminate_destroy(d->mpv);
        d->mpv = NULL;
    }
}

static void set_string_array_prop(mpv_handle *mpv, const char *prop,
                                  const char *const *items, int count) {
    mpv_node vals[GMPV_MAX_HEADERS];
    int n = (count < 0) ? 0 : (count > GMPV_MAX_HEADERS ? GMPV_MAX_HEADERS : count);
    for (int i = 0; i < n; i++) {
        vals[i].format = MPV_FORMAT_STRING;
        vals[i].u.string = (char *)items[i];
    }
    mpv_node_list list = { .num = n, .values = n > 0 ? vals : NULL, .keys = NULL };
    mpv_node node;
    node.format = MPV_FORMAT_NODE_ARRAY;
    node.u.list = &list;
    mpv_set_property(mpv, prop, MPV_FORMAT_NODE, &node);
}

void gmpv_engine_load(gmpv_daemon_t *d, const gmpv_load_req_t *req) {
    if (!d || !d->mpv || !req || !req->url || !req->url[0]) return;

    if (req->title && req->title[0]) {
        snprintf(d->current_title, sizeof(d->current_title), "%.255s", req->title);
        mpv_set_property_string(d->mpv, "force-media-title", req->title);
    } else {
        d->current_title[0] = '\0';
        mpv_set_property_string(d->mpv, "force-media-title", "");
    }

    if (req->user_agent && req->user_agent[0]) {
        mpv_set_property_string(d->mpv, "user-agent", req->user_agent);
    }

    set_string_array_prop(d->mpv, "http-header-fields",
                          (const char *const *)req->headers, req->n_headers);

    if (req->audio_url && req->audio_url[0]) {
        const char *af[1] = { req->audio_url };
        set_string_array_prop(d->mpv, "audio-files", af, 1);
    } else {
        set_string_array_prop(d->mpv, "audio-files", NULL, 0);
    }

    if (req->sub_url && req->sub_url[0]) {
        const char *sf[1] = { req->sub_url };
        set_string_array_prop(d->mpv, "sub-files", sf, 1);
        d->has_sub_track = true;
    } else {
        set_string_array_prop(d->mpv, "sub-files", NULL, 0);
        d->has_sub_track = false;
    }

    if (req->chapters_file && req->chapters_file[0]) {
        mpv_set_property_string(d->mpv, "chapters-file", req->chapters_file);
    } else {
        mpv_set_property_string(d->mpv, "chapters-file", "");
    }

    if (req->start_sec > 0.5) {
        char start_buf[32];
        snprintf(start_buf, sizeof(start_buf), "%.2f", req->start_sec);
        mpv_set_property_string(d->mpv, "start", start_buf);
    } else {
        mpv_set_property_string(d->mpv, "start", "none");
    }

    if (req->has_volume) gmpv_engine_set_volume(d, req->volume);
    if (req->has_muted)  gmpv_engine_set_mute(d, req->muted);
    if (req->has_speed)  gmpv_engine_set_speed(d, req->speed);
    if (req->has_loop)   gmpv_engine_set_loop(d, req->loop);

    int unpause = 0;
    mpv_set_property(d->mpv, "pause", MPV_FORMAT_FLAG, &unpause);

    /* Ensure GXBR surface is mapped before first frame arrives */
    if (d->gxbr_fd >= 0 && !d->gxbr_mapped) {
        gmpv_surface_map(d);
    }
    if (d->gxbr_fd >= 0 && d->gxbr_mapped && d->current_title[0]) {
        kms_b2k_surface_meta_t sm;
        memset(&sm, 0, sizeof(sm));
        sm.flags = 6u;
        snprintf(sm.app_id, sizeof(sm.app_id), "%.127s", d->surface_tag);
        snprintf(sm.title, sizeof(sm.title), "%.255s", d->current_title);
        kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_SURFACE_META, d->bridge_id,
                            &sm, sizeof(sm), -1);
    }

    const char *cmd[] = { "loadfile", req->url, "replace", NULL };
    int rc = mpv_command(d->mpv, cmd);
    if (rc < 0) {
        snprintf(d->last_error, sizeof(d->last_error), "loadfile failed: %s", mpv_error_string(rc));
        gmpv_ctrl_send_error(d, d->last_error);
        return;
    }

    d->pos = req->start_sec > 0.0 ? req->start_sec : 0.0;
    d->eof_reached = false;
    d->idle_active = false;
    d->paused = false;
    d->playing = true;
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_play(gmpv_daemon_t *d) {
    if (!d || !d->mpv) return;
    int flag = 0;
    mpv_set_property(d->mpv, "pause", MPV_FORMAT_FLAG, &flag);
    d->paused = false;
    d->playing = !d->idle_active;
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_pause(gmpv_daemon_t *d) {
    if (!d || !d->mpv) return;
    int flag = 1;
    mpv_set_property(d->mpv, "pause", MPV_FORMAT_FLAG, &flag);
    d->paused = true;
    d->playing = false;
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_toggle_pause(gmpv_daemon_t *d) {
    if (!d || !d->mpv) return;
    if (d->paused) gmpv_engine_play(d);
    else gmpv_engine_pause(d);
}

void gmpv_engine_stop(gmpv_daemon_t *d) {
    if (!d || !d->mpv) return;
    const char *cmd[] = { "stop", NULL };
    mpv_command(d->mpv, cmd);
    d->playing = false;
    d->paused = false;
    d->idle_active = true;
    d->pos = 0.0;
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_seek(gmpv_daemon_t *d, double seconds, bool relative_p) {
    if (!d || !d->mpv) return;
    char sbuf[32];
    snprintf(sbuf, sizeof(sbuf), "%.3f", seconds);
    const char *cmd[] = { "seek", sbuf, relative_p ? "relative" : "absolute", NULL };
    mpv_command_async(d->mpv, 0, cmd);
    if (relative_p) {
        d->pos += seconds;
        if (d->pos < 0.0) d->pos = 0.0;
    } else {
        d->pos = seconds < 0.0 ? 0.0 : seconds;
    }
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_set_volume(gmpv_daemon_t *d, double value) {
    if (!d || !d->mpv) return;
    if (value < 0.0) value = 0.0;
    if (value > 150.0) value = 150.0;
    mpv_set_property(d->mpv, "volume", MPV_FORMAT_DOUBLE, &value);
    d->vol = value;
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_set_mute(gmpv_daemon_t *d, bool muted) {
    if (!d || !d->mpv) return;
    int flag = muted ? 1 : 0;
    mpv_set_property(d->mpv, "mute", MPV_FORMAT_FLAG, &flag);
    d->muted = muted;
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_set_speed(gmpv_daemon_t *d, double speed) {
    if (!d || !d->mpv) return;
    if (speed < 0.25) speed = 0.25;
    if (speed > 4.0) speed = 4.0;
    mpv_set_property(d->mpv, "speed", MPV_FORMAT_DOUBLE, &speed);
    d->speed = speed;
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_set_loop(gmpv_daemon_t *d, bool loop_p) {
    if (!d || !d->mpv) return;
    mpv_set_property_string(d->mpv, "loop-file", loop_p ? "inf" : "no");
    d->loop_file = loop_p;
    d->state_dirty = true;
    gmpv_ctrl_send_state(d, true);
}

static bool color_is_transparent(const char *c) {
    if (!c || !c[0]) return true;
    /* #AARRGGBB where AA == 00, or explicit "none" / "transparent" */
    if (strcmp(c, "none") == 0 || strcmp(c, "transparent") == 0) return true;
    if (c[0] == '#' && strlen(c) == 9 && c[1] == '0' && c[2] == '0') return true;
    return false;
}

void gmpv_engine_apply_sub_style(gmpv_daemon_t *d) {
    if (!d || !d->mpv) return;
    double sz = d->sub_style.font_size;
    if (sz < 16.0) sz = 16.0;
    if (sz > 120.0) sz = 120.0;
    double bsz = d->sub_style.border_size;
    if (bsz < 0.0) bsz = 0.0;
    if (bsz > 8.0) bsz = 8.0;
    int64_t pos = d->sub_style.pos;
    if (pos < 5) pos = 5;
    if (pos > 100) pos = 100;

    const char *bstyle = d->sub_style.border_style[0]
        ? d->sub_style.border_style
        : (color_is_transparent(d->sub_style.back_color) ? "outline-and-shadow" : "background-box");

    mpv_set_property(d->mpv, "sub-font-size", MPV_FORMAT_DOUBLE, &sz);
    mpv_set_property_string(d->mpv, "sub-color",
                            d->sub_style.color[0] ? d->sub_style.color : "#FFFFFFFF");
    mpv_set_property_string(d->mpv, "sub-back-color",
                            d->sub_style.back_color[0] ? d->sub_style.back_color : "#00000000");
    mpv_set_property_string(d->mpv, "sub-border-color",
                            d->sub_style.border_color[0] ? d->sub_style.border_color : "#FF000000");
    mpv_set_property(d->mpv, "sub-border-size", MPV_FORMAT_DOUBLE, &bsz);
    mpv_set_property_string(d->mpv, "sub-border-style", bstyle);
    mpv_set_property(d->mpv, "sub-pos", MPV_FORMAT_INT64, &pos);
    if (d->sub_style.font[0]) {
        mpv_set_property_string(d->mpv, "sub-font", d->sub_style.font);
    }
    if (d->mpv_rc && d->visible && !d->idle_active) {
        gmpv_surface_render_frame(d);
    }
}

void gmpv_engine_load_sub(gmpv_daemon_t *d, const char *path, bool show_p) {
    if (!d || !d->mpv || !path || !path[0]) return;
    const char *rm_cmd[] = { "sub-remove", NULL };
    mpv_command(d->mpv, rm_cmd);
    const char *add_cmd[] = { "sub-add", path, "select", NULL };
    int rc = mpv_command(d->mpv, add_cmd);
    if (rc < 0) {
        snprintf(d->last_error, sizeof(d->last_error), "sub-add failed: %s", mpv_error_string(rc));
        gmpv_ctrl_send_error(d, d->last_error);
        return;
    }
    d->has_sub_track = true;
    gmpv_engine_apply_sub_style(d);
    gmpv_engine_set_sub_vis(d, show_p);
}

void gmpv_engine_cycle_sub(gmpv_daemon_t *d) {
    if (!d || !d->mpv) return;
    gmpv_engine_set_sub_vis(d, !d->sub_vis);
}

void gmpv_engine_set_sub_vis(gmpv_daemon_t *d, bool vis) {
    if (!d || !d->mpv) return;
    int flag = vis ? 1 : 0;
    mpv_set_property(d->mpv, "sub-visibility", MPV_FORMAT_FLAG, &flag);
    d->sub_vis = vis;
    d->state_dirty = true;
    if (d->mpv_rc && d->visible && !d->idle_active) {
        gmpv_surface_render_frame(d);
    }
    gmpv_ctrl_send_state(d, true);
}

void gmpv_engine_drain_events(gmpv_daemon_t *d) {
    if (!d || !d->mpv) return;
    bool urgent_state = false;
    for (;;) {
        mpv_event *ev = mpv_wait_event(d->mpv, 0.0);
        if (!ev || ev->event_id == MPV_EVENT_NONE) break;

        switch (ev->event_id) {
            case MPV_EVENT_SHUTDOWN:
                d->running = false;
                return;
            case MPV_EVENT_FILE_LOADED:
                d->idle_active = false;
                d->eof_reached = false;
                d->playing = !d->paused;
                gmpv_ctrl_send_track_loaded(d);
                urgent_state = true;
                break;
            case MPV_EVENT_END_FILE: {
                const mpv_event_end_file *ef = (const mpv_event_end_file *)ev->data;
                const char *reason = "eof";
                if (ef) {
                    switch (ef->reason) {
                        case MPV_END_FILE_REASON_EOF:      reason = "eof"; break;
                        case MPV_END_FILE_REASON_STOP:     reason = "stop"; break;
                        case MPV_END_FILE_REASON_QUIT:     reason = "quit"; break;
                        case MPV_END_FILE_REASON_ERROR:    reason = "error"; break;
                        case MPV_END_FILE_REASON_REDIRECT: reason = "redirect"; break;
                        default:                           reason = "other"; break;
                    }
                    if (ef->reason == MPV_END_FILE_REASON_ERROR && ef->error < 0) {
                        snprintf(d->last_error, sizeof(d->last_error), "%s",
                                 mpv_error_string(ef->error));
                        gmpv_ctrl_send_error(d, d->last_error);
                    }
                }
                if (strcmp(reason, "eof") == 0) {
                    d->eof_reached = true;
                    d->playing = false;
                }
                gmpv_ctrl_send_eof(d, reason);
                urgent_state = true;
                break;
            }
            case MPV_EVENT_PROPERTY_CHANGE: {
                const mpv_event_property *p = (const mpv_event_property *)ev->data;
                if (!p || !p->data) break;
                switch (ev->reply_userdata) {
                    case PROP_PAUSE:
                        if (p->format == MPV_FORMAT_FLAG) {
                            d->paused = (*(int *)p->data) != 0;
                            d->playing = (!d->paused && !d->idle_active);
                            urgent_state = true;
                        }
                        break;
                    case PROP_IDLE_ACTIVE:
                        if (p->format == MPV_FORMAT_FLAG) {
                            d->idle_active = (*(int *)p->data) != 0;
                            if (d->idle_active) d->playing = false;
                            urgent_state = true;
                        }
                        break;
                    case PROP_EOF_REACHED:
                        if (p->format == MPV_FORMAT_FLAG) {
                            bool was_eof = d->eof_reached;
                            d->eof_reached = (*(int *)p->data) != 0;
                            if (d->eof_reached && !was_eof) {
                                d->playing = false;
                                gmpv_ctrl_send_eof(d, "eof");
                            }
                            urgent_state = true;
                        }
                        break;
                    case PROP_TIME_POS:
                        if (p->format == MPV_FORMAT_DOUBLE) {
                            d->pos = *(double *)p->data;
                            d->state_dirty = true;
                        }
                        break;
                    case PROP_DURATION:
                        if (p->format == MPV_FORMAT_DOUBLE) {
                            d->dur = *(double *)p->data;
                            urgent_state = true;
                        }
                        break;
                    case PROP_VOLUME:
                        if (p->format == MPV_FORMAT_DOUBLE) {
                            d->vol = *(double *)p->data;
                            urgent_state = true;
                        }
                        break;
                    case PROP_MUTE:
                        if (p->format == MPV_FORMAT_FLAG) {
                            d->muted = (*(int *)p->data) != 0;
                            urgent_state = true;
                        }
                        break;
                    case PROP_SPEED:
                        if (p->format == MPV_FORMAT_DOUBLE) {
                            d->speed = *(double *)p->data;
                            urgent_state = true;
                        }
                        break;
                    case PROP_SUB_VIS:
                        if (p->format == MPV_FORMAT_FLAG) {
                            d->sub_vis = (*(int *)p->data) != 0;
                            urgent_state = true;
                        }
                        break;
                    case PROP_LOOP_FILE:
                        if (p->format == MPV_FORMAT_STRING) {
                            const char *s = *(const char **)p->data;
                            d->loop_file = (s && (strcmp(s, "inf") == 0 || strcmp(s, "yes") == 0));
                            urgent_state = true;
                        }
                        break;
                    case PROP_VIDEO_W:
                        if (p->format == MPV_FORMAT_INT64) {
                            d->video_w = *(int64_t *)p->data;
                            urgent_state = true;
                        }
                        break;
                    case PROP_VIDEO_H:
                        if (p->format == MPV_FORMAT_INT64) {
                            d->video_h = *(int64_t *)p->data;
                            urgent_state = true;
                        }
                        break;
                    case PROP_MEDIA_TITLE:
                        if (p->format == MPV_FORMAT_STRING) {
                            const char *s = *(const char **)p->data;
                            if (s && s[0]) {
                                snprintf(d->current_title, sizeof(d->current_title), "%.255s", s);
                            }
                        }
                        break;
                    default:
                        break;
                }
                break;
            }
            default:
                break;
        }
    }
    if (urgent_state) {
        d->state_dirty = true;
        gmpv_ctrl_send_state(d, true);
    } else if (d->state_dirty) {
        gmpv_ctrl_send_state(d, false);
    }
}
