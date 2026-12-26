/*
 * c/generix_stream.c — Ad-hoc ssh -X-style rootless window streamer for Generix
 * (GXBR v2 over QUIC via libgenerix_quic.so + LZ4 damage-rect encoding).
 *
 * Usage:
 *   # Ad-hoc SSH-bootstrapped streaming (Mosh pattern: SSH auth -> direct QUIC):
 *   generix-stream <host>:<cmd> [--lz4|--raw] [--sink auto|kms|wayland]
 *   generix-stream <host> [--lz4|--raw] [--sink auto|kms|wayland] -- <cmd> [args...]
 *   generix-stream <host> -g|--generix [--attach] [--lz4|--raw] <app-or-title>
 *
 *   # Direct loopback / manual mode (also used by SSH bootstrap & tests):
 *   generix-stream --serve [--bind 0.0.0.0] [--port 0] [--daemonize]
 *                  [--lz4|--raw] [--no-xwayland] [--generix [--attach]] -- <cmd...>
 *   generix-stream --connect <host>:<port> --pin <sha256> [--host-label <name>]
 *                  [--sink auto|kms|wayland] [--kms-socket <path>]
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_quic.h"
#include "generix_stream_audio.h"
#include "generix_stream_gamepad.h"
#include "generix_stream_video.h"
#include "generix_stream_wire.h"
#include "generix_stream_wl_sink.h"
#include "hal_kms_bridge_proto.h"

#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <lz4.h>
#include <poll.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/un.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#define MAX_SURFACES 64u

static volatile sig_atomic_t g_stop = 0;

static void on_sig(int sig) {
    (void)sig;
    g_stop = 1;
}

static uint64_t now_ms(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000ULL + (uint64_t)(ts.tv_nsec / 1000000L);
}

static void set_nonblock_cloexec(int fd) {
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl >= 0) fcntl(fd, F_SETFL, fl | O_NONBLOCK);
    int fdfl = fcntl(fd, F_GETFD, 0);
    if (fdfl >= 0) fcntl(fd, F_SETFD, fdfl | FD_CLOEXEC);
}

static void resolve_sibling_path(const char *argv0, const char *name,
                                 char *out, size_t cap) {
    char exe[512];
    ssize_t n = readlink("/proc/self/exe", exe, sizeof(exe) - 1u);
    if (n > 0) {
        exe[n] = '\0';
        char *slash = strrchr(exe, '/');
        if (slash) {
            *slash = '\0';
            int w = snprintf(out, cap, "%s/%s", exe, name);
            if (w > 0 && (size_t)w < cap && access(out, R_OK) == 0) return;
            /* When invoked from <gen>/bin/generix-stream, check <gen>/build/<name>. */
            if (strchr(name, '/') == NULL) {
                w = snprintf(out, cap, "%s/../build/%s", exe, name);
                if (w > 0 && (size_t)w < cap && access(out, X_OK) == 0) return;
            }
        }
    }
    if (argv0 && strchr(argv0, '/')) {
        snprintf(exe, sizeof(exe), "%s", argv0);
        char *slash = strrchr(exe, '/');
        if (slash) {
            *slash = '\0';
            int w = snprintf(out, cap, "%s/%s", exe, name);
            if (w > 0 && (size_t)w < cap && access(out, R_OK) == 0) return;
            if (strchr(name, '/') == NULL) {
                w = snprintf(out, cap, "%s/../build/%s", exe, name);
                if (w > 0 && (size_t)w < cap && access(out, X_OK) == 0) return;
            }
        }
    }
    snprintf(out, cap, "%s", name);
}

/* Pack (kms_bridge_hdr_t + payload) and send over QUIC reliable control stream */
static int quic_send_gxbr_ctrl(gx_quic_endpoint_t *ep, uint16_t kind, uint32_t bridge_id,
                               const void *payload, uint32_t payload_len) {
    if (!ep || !gx_quic_is_connected(ep)) return -1;
    uint32_t total = (uint32_t)sizeof(kms_bridge_hdr_t) + payload_len;
    uint8_t stack_buf[2048];
    uint8_t *buf = (total <= sizeof(stack_buf)) ? stack_buf : (uint8_t *)malloc(total);
    if (!buf) return -1;

    kms_bridge_hdr_t hdr;
    hdr.magic = KMS_BRIDGE_MAGIC;
    hdr.version = KMS_BRIDGE_PROTO_VER_2;
    hdr.kind = kind;
    hdr.bridge_id = bridge_id;
    hdr.payload_len = payload_len;
    memcpy(buf, &hdr, sizeof(hdr));
    if (payload && payload_len > 0) {
        memcpy(buf + sizeof(hdr), payload, payload_len);
    }

    int rc = gx_quic_send_control(ep, buf, total);
    if (buf != stack_buf) free(buf);
    return rc;
}

/* ==========================================================================
 * SERVER MODE (Remote host: captures via generix-wl-bridge or native Generix,
 * compresses damage rects with LZ4/raw, streams over QUIC)
 * ========================================================================== */
struct srv_surface {
    bool                 in_use;
    bool                 is_popup;
    uint32_t             bridge_id;
    kms_b2k_surface_map_t map_info;
    kms_b2k_popup_map_t   popup_info;

    int                  shm_fd;
    uint8_t             *shm_map;
    size_t               shm_size;
    uint32_t             width;
    uint32_t             height;
    uint32_t             stride;
    uint32_t             pixel_format;
    bool                 has_buffer;
    bool                 sent_initial_frame;

    uint64_t             next_frame_seq;
    uint64_t             acked_frame_seq;
    int64_t              last_uni_stream_id;
    bool                 pending_dirty;
    int32_t              pend_dx, pend_dy;
    uint32_t             pend_dw, pend_dh;

    /* Milestone 2: per-surface hardware H.264 / HEVC encoder */
    gx_video_enc_t      *venc;
    uint32_t             venc_w;
    uint32_t             venc_h;
    uint8_t             *venc_pkt_buf;
    size_t               venc_pkt_cap;

    /* Milestone 3: adaptive --auto LZ4 <-> H.264 motion tracker */
    bool                 auto_use_h264;
    uint32_t             auto_motion_streak;
    uint64_t             auto_last_commit_ms;
    uint64_t             auto_last_motion_ms;
};

struct server_ctx {
    gx_quic_endpoint_t *quic;
    int                 listen_fd;
    int                 sender_fd;
    char                sock_path[256];
    char                host_label[64];

    uint32_t            codec_id;
    bool                auto_codec;
    uint32_t            bitrate_kbps;
    bool                enable_audio;
    bool                enable_gamepad;
    bool                generix_mode;
    bool                attach_mode;
    bool                no_xwayland;
    bool                ever_connected;
    bool                client_explicit_close;
    uint64_t            disconnected_at_ms;
    uint64_t            started_at_ms;

    gx_audio_tx_t      *audio_tx;
    int                 audio_sink_mod_id;
    char                audio_sink_name[96];
    gx_gpad_uinput_t   *gpad_uinput;
    bool                gpad_uinput_tried;

    pid_t               bridge_pid;
    pid_t               app_pid;
    bool                app_spawned;
    char                wl_display[64];
    char                xw_display[64];

    const char         *argv0;
    char              **cmd_argv;
    int                 cmd_argc;

    struct srv_surface  surfaces[MAX_SURFACES];
    uint8_t            *scratch_raw;
    size_t              scratch_raw_cap;
    uint8_t            *scratch_tx;
    size_t              scratch_tx_cap;
};

static struct srv_surface *srv_find_surf(struct server_ctx *sc, uint32_t bid) {
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (sc->surfaces[i].in_use && sc->surfaces[i].bridge_id == bid) {
            return &sc->surfaces[i];
        }
    }
    return NULL;
}

static struct srv_surface *srv_alloc_surf(struct server_ctx *sc, uint32_t bid) {
    struct srv_surface *s = srv_find_surf(sc, bid);
    if (s) return s;
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (!sc->surfaces[i].in_use) {
            s = &sc->surfaces[i];
            memset(s, 0, sizeof(*s));
            s->in_use = true;
            s->bridge_id = bid;
            s->shm_fd = -1;
            s->last_uni_stream_id = -1;
            return s;
        }
    }
    return NULL;
}

static void srv_free_surf(struct srv_surface *s) {
    if (!s || !s->in_use) return;
    if (s->venc) gx_video_enc_destroy(s->venc);
    free(s->venc_pkt_buf);
    if (s->shm_map && s->shm_size > 0) munmap(s->shm_map, s->shm_size);
    if (s->shm_fd >= 0) close(s->shm_fd);
    memset(s, 0, sizeof(*s));
    s->shm_fd = -1;
    s->last_uni_stream_id = -1;
}

static int srv_send_surface_frame(struct server_ctx *sc, struct srv_surface *s,
                                  int32_t dx, int32_t dy, uint32_t dw, uint32_t dh,
                                  bool force_full) {
    if (!sc->quic || !gx_quic_is_connected(sc->quic) || !s->has_buffer || !s->shm_map) {
        return 0;
    }

    bool full = force_full || !s->sent_initial_frame || dw == 0 || dh == 0;
    int32_t x0 = full ? 0 : (dx < 0 ? 0 : dx);
    int32_t y0 = full ? 0 : (dy < 0 ? 0 : dy);
    uint32_t rw = full ? s->width : dw;
    uint32_t rh = full ? s->height : dh;
    if ((uint32_t)x0 + rw > s->width)  rw = (s->width > (uint32_t)x0) ? (s->width - (uint32_t)x0) : 0u;
    if ((uint32_t)y0 + rh > s->height) rh = (s->height > (uint32_t)y0) ? (s->height - (uint32_t)y0) : 0u;
    if (rw == 0 || rh == 0) return 0;

    /* Credit-based pacing: if >2 frames in flight, cancel oldest stale stream or coalesce */
    uint64_t in_flight = (s->next_frame_seq >= s->acked_frame_seq)
                             ? (s->next_frame_seq - s->acked_frame_seq)
                             : 0u;
    if (in_flight >= GX_STREAM_DEFAULT_CREDITS && !force_full) {
        if (s->last_uni_stream_id >= 0) {
            gx_quic_reset_stream(sc->quic, s->last_uni_stream_id, 0x01);
            s->last_uni_stream_id = -1;
        }
        if (!s->pending_dirty) {
            s->pending_dirty = true;
            s->pend_dx = x0; s->pend_dy = y0;
            s->pend_dw = rw; s->pend_dh = rh;
        } else {
            int32_t nx0 = x0 < s->pend_dx ? x0 : s->pend_dx;
            int32_t ny0 = y0 < s->pend_dy ? y0 : s->pend_dy;
            int32_t nx1 = (x0 + (int32_t)rw > s->pend_dx + (int32_t)s->pend_dw)
                              ? (x0 + (int32_t)rw)
                              : (s->pend_dx + (int32_t)s->pend_dw);
            int32_t ny1 = (y0 + (int32_t)rh > s->pend_dy + (int32_t)s->pend_dh)
                              ? (y0 + (int32_t)rh)
                              : (s->pend_dy + (int32_t)s->pend_dh);
            s->pend_dx = nx0; s->pend_dy = ny0;
            s->pend_dw = (uint32_t)(nx1 - nx0);
            s->pend_dh = (uint32_t)(ny1 - ny0);
        }
        return 0;
    }

    /* Milestone 3: Adaptive --auto codec selection (LZ4 for crisp UI/static,
     * automatic hardware H.264 promotion during sustained full-area motion,
     * and crisp LZ4 restoration once motion calms down). */
    uint32_t active_codec = sc->codec_id;
    if (sc->auto_codec) {
        uint64_t tnow = now_ms();
        uint64_t dt = (s->auto_last_commit_ms > 0 && tnow >= s->auto_last_commit_ms)
                          ? (tnow - s->auto_last_commit_ms)
                          : 1000ULL;
        s->auto_last_commit_ms = tnow;
        uint64_t dmg_area = (uint64_t)rw * (uint64_t)rh;
        uint64_t full_area = (uint64_t)s->width * (uint64_t)s->height;
        bool big_fast = (dt <= 90ULL) && (full_area > 0) && (dmg_area * 10u >= full_area * 4u);
        if (big_fast) {
            s->auto_motion_streak++;
            s->auto_last_motion_ms = tnow;
            if (!s->auto_use_h264 && s->auto_motion_streak >= 5u) {
                s->auto_use_h264 = true;
                force_full = true;
            }
        } else {
            s->auto_motion_streak = 0;
            if (s->auto_use_h264 &&
                (tnow - s->auto_last_motion_ms) >= 1500ULL) {
                s->auto_use_h264 = false;
                force_full = true;
            }
        }
        active_codec = s->auto_use_h264 ? GXBR_CODEC_H264 : GXBR_CODEC_LZ4_RECT;
    }

    /* Milestone 2: Hardware H.264 / HEVC video encode path */
    if (active_codec == GXBR_CODEC_H264 || active_codec == GXBR_CODEC_HEVC) {
        bool force_idr = full || force_full || !s->venc || s->venc_w != s->width || s->venc_h != s->height;
        if (!s->venc || s->venc_w != s->width || s->venc_h != s->height) {
            if (s->venc) { gx_video_enc_destroy(s->venc); s->venc = NULL; }
            s->venc = gx_video_enc_create(active_codec, s->width, s->height, 60u, sc->bitrate_kbps);
            s->venc_w = s->width;
            s->venc_h = s->height;
        }
        if (s->venc) {
            uint32_t pkt_len = 0;
            bool is_kf = false;
            int erc = gx_video_enc_encode_bgra(s->venc, s->shm_map, s->stride, force_idr,
                                               &s->venc_pkt_buf, &s->venc_pkt_cap,
                                               &pkt_len, &is_kf);
            if (erc == 0 && pkt_len > 0) {
                size_t tx_need = sizeof(gx_stream_frame_hdr_t) + pkt_len;
                if (tx_need > sc->scratch_tx_cap) {
                    uint8_t *nb = (uint8_t *)realloc(sc->scratch_tx, tx_need);
                    if (!nb) return -1;
                    sc->scratch_tx = nb;
                    sc->scratch_tx_cap = tx_need;
                }
                uint64_t fseq = ++s->next_frame_seq;
                gx_stream_frame_hdr_t fhdr;
                memset(&fhdr, 0, sizeof(fhdr));
                fhdr.magic = GX_STREAM_FRAME_MAGIC;
                fhdr.bridge_id = s->bridge_id;
                fhdr.frame_seq = fseq;
                fhdr.width = s->width;
                fhdr.height = s->height;
                fhdr.full_stride = s->stride;
                fhdr.pixel_format = s->pixel_format;
                fhdr.codec_id = active_codec;
                fhdr.flags = is_kf ? GX_STREAM_FRAME_FLAG_FULL : 0u;
                fhdr.damage_x = 0;
                fhdr.damage_y = 0;
                fhdr.damage_w = s->width;
                fhdr.damage_h = s->height;
                fhdr.raw_len = s->width * s->height * 4u;
                fhdr.payload_len = pkt_len;
                memcpy(sc->scratch_tx, &fhdr, sizeof(fhdr));
                memcpy(sc->scratch_tx + sizeof(fhdr), s->venc_pkt_buf, pkt_len);
                int64_t uni_sid = -1;
                int qrc = gx_quic_send_frame(sc->quic, sc->scratch_tx, (uint32_t)tx_need, &uni_sid);
                if (qrc == 0) {
                    s->last_uni_stream_id = uni_sid;
                    s->sent_initial_frame = true;
                    s->pending_dirty = false;
                }
                return qrc;
            }
            if (erc == 1) return 0; /* encoder buffering */
        }
    }

    size_t row_bytes = (size_t)rw * 4u;
    size_t raw_len = row_bytes * (size_t)rh;
    if (raw_len > sc->scratch_raw_cap) {
        uint8_t *nb = (uint8_t *)realloc(sc->scratch_raw, raw_len);
        if (!nb) return -1;
        sc->scratch_raw = nb;
        sc->scratch_raw_cap = raw_len;
    }

    for (uint32_t row = 0; row < rh; row++) {
        memcpy(sc->scratch_raw + (size_t)row * row_bytes,
               s->shm_map + (size_t)(y0 + (int32_t)row) * s->stride + (size_t)x0 * 4u,
               row_bytes);
    }

    uint32_t use_codec = active_codec;
    size_t max_payload = (use_codec == GXBR_CODEC_LZ4_RECT)
                             ? (size_t)LZ4_compressBound((int)raw_len)
                             : raw_len;
    size_t tx_need = sizeof(gx_stream_frame_hdr_t) + max_payload;
    if (tx_need > sc->scratch_tx_cap) {
        uint8_t *nb = (uint8_t *)realloc(sc->scratch_tx, tx_need);
        if (!nb) return -1;
        sc->scratch_tx = nb;
        sc->scratch_tx_cap = tx_need;
    }

    uint32_t payload_len = (uint32_t)raw_len;
    uint8_t *dst_payload = sc->scratch_tx + sizeof(gx_stream_frame_hdr_t);
    if (use_codec == GXBR_CODEC_LZ4_RECT) {
        int csz = LZ4_compress_default((const char *)sc->scratch_raw,
                                       (char *)dst_payload,
                                       (int)raw_len, (int)max_payload);
        if (csz > 0 && (size_t)csz < raw_len) {
            payload_len = (uint32_t)csz;
        } else {
            /* Incompressible noise: send raw cleanly */
            use_codec = GXBR_CODEC_RAW;
            memcpy(dst_payload, sc->scratch_raw, raw_len);
            payload_len = (uint32_t)raw_len;
        }
    } else {
        memcpy(dst_payload, sc->scratch_raw, raw_len);
    }

    uint64_t fseq = ++s->next_frame_seq;
    gx_stream_frame_hdr_t fhdr;
    memset(&fhdr, 0, sizeof(fhdr));
    fhdr.magic = GX_STREAM_FRAME_MAGIC;
    fhdr.bridge_id = s->bridge_id;
    fhdr.frame_seq = fseq;
    fhdr.width = s->width;
    fhdr.height = s->height;
    fhdr.full_stride = s->stride;
    fhdr.pixel_format = s->pixel_format;
    fhdr.codec_id = use_codec;
    fhdr.flags = full ? GX_STREAM_FRAME_FLAG_FULL : 0u;
    fhdr.damage_x = x0;
    fhdr.damage_y = y0;
    fhdr.damage_w = rw;
    fhdr.damage_h = rh;
    fhdr.raw_len = (uint32_t)raw_len;
    fhdr.payload_len = payload_len;
    memcpy(sc->scratch_tx, &fhdr, sizeof(fhdr));

    int64_t uni_sid = -1;
    int rc = gx_quic_send_frame(sc->quic, sc->scratch_tx,
                                (uint32_t)(sizeof(fhdr) + payload_len), &uni_sid);
    if (rc == 0) {
        s->last_uni_stream_id = uni_sid;
        s->sent_initial_frame = true;
        s->pending_dirty = false;
    }
    return rc;
}

static void srv_replay_state_to_client(struct server_ctx *sc) {
    kms_b2k_hello_v2_t hello;
    memset(&hello, 0, sizeof(hello));
    hello.peer_kind = sc->generix_mode ? GXBR_PEER_NATIVE_GENERIX : GXBR_PEER_REMOTE_STREAM;
    hello.capabilities = GXBR_CAP_CODEC_LZ4 | GXBR_CAP_CODEC_H264 | GXBR_CAP_CODEC_HEVC |
                         GXBR_CAP_AUDIO_OPUS | GXBR_CAP_POINTER_REL | GXBR_CAP_GAMEPAD |
                         GXBR_CAP_HANDOFF;
    snprintf(hello.host_label, sizeof(hello.host_label), "%s", sc->host_label);
    quic_send_gxbr_ctrl(sc->quic, KMS_B2K_HELLO_V2, 0, &hello, sizeof(hello));

    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        struct srv_surface *s = &sc->surfaces[i];
        if (!s->in_use) continue;
        s->sent_initial_frame = false;
        s->acked_frame_seq = s->next_frame_seq;
        if (s->is_popup) {
            quic_send_gxbr_ctrl(sc->quic, KMS_B2K_POPUP_MAP, s->bridge_id,
                                &s->popup_info, sizeof(s->popup_info));
        } else {
            quic_send_gxbr_ctrl(sc->quic, KMS_B2K_SURFACE_MAP, s->bridge_id,
                                &s->map_info, sizeof(s->map_info));
        }
        if (s->has_buffer) {
            srv_send_surface_frame(sc, s, 0, 0, s->width, s->height, true);
        }
    }
}

static void srv_on_quic_connected(void *user) {
    struct server_ctx *sc = (struct server_ctx *)user;
    sc->ever_connected = true;
    sc->disconnected_at_ms = 0;
    srv_replay_state_to_client(sc);
}

static void srv_on_quic_disconnected(void *user, int reason) {
    (void)reason;
    struct server_ctx *sc = (struct server_ctx *)user;
    if (sc->disconnected_at_ms == 0) {
        sc->disconnected_at_ms = now_ms();
    }
}

static void srv_on_quic_ctrl(void *user, const uint8_t *data, uint32_t len) {
    struct server_ctx *sc = (struct server_ctx *)user;
    if (len < sizeof(kms_bridge_hdr_t)) return;
    kms_bridge_hdr_t hdr;
    memcpy(&hdr, data, sizeof(hdr));
    if (hdr.magic != KMS_BRIDGE_MAGIC) return;
    const uint8_t *payload = data + sizeof(hdr);
    uint32_t plen = len - (uint32_t)sizeof(hdr);

    if (hdr.kind == KMS_K2B_FRAME_ACK && plen >= sizeof(kms_k2b_frame_ack_t)) {
        kms_k2b_frame_ack_t ack;
        memcpy(&ack, payload, sizeof(ack));
        struct srv_surface *s = srv_find_surf(sc, hdr.bridge_id);
        if (s) {
            if (ack.frame_seq > s->acked_frame_seq) s->acked_frame_seq = ack.frame_seq;
            if (s->pending_dirty) {
                srv_send_surface_frame(sc, s, s->pend_dx, s->pend_dy, s->pend_dw, s->pend_dh, false);
            }
        }
        return;
    }

    if (hdr.kind == KMS_K2B_INPUT_GAMEPAD && plen >= sizeof(kms_k2b_gamepad_t)) {
        kms_k2b_gamepad_t gp;
        memcpy(&gp, payload, sizeof(gp));
        if (!sc->gpad_uinput && !sc->gpad_uinput_tried) {
            sc->gpad_uinput_tried = true;
            sc->gpad_uinput = gx_gpad_uinput_create("Generix Stream Virtual Gamepad");
        }
        if (sc->gpad_uinput) gx_gpad_uinput_apply(sc->gpad_uinput, &gp);
    }

    if (hdr.kind == KMS_K2B_SURFACE_CLOSE) {
        sc->client_explicit_close = true;
    }

    if (sc->sender_fd >= 0) {
        kms_bridge_send_msg(sc->sender_fd, hdr.kind, hdr.bridge_id,
                            plen ? payload : NULL, plen, -1);
    }
}

static void srv_spawn_foreign_app(struct server_ctx *sc) {
    if (sc->app_spawned || sc->cmd_argc <= 0) return;
    sc->app_spawned = true;

    pid_t pid = fork();
    if (pid == 0) {
        if (sc->wl_display[0]) setenv("WAYLAND_DISPLAY", sc->wl_display, 1);
        if (sc->xw_display[0]) setenv("DISPLAY", sc->xw_display, 1);
        else unsetenv("DISPLAY");
        if (sc->audio_sink_name[0]) setenv("PULSE_SINK", sc->audio_sink_name, 1);
        execvp(sc->cmd_argv[0], sc->cmd_argv);
        fprintf(stderr, "[generix-stream] execvp(%s) failed: %s\n",
                sc->cmd_argv[0], strerror(errno));
        _exit(127);
    }
    if (pid > 0) sc->app_pid = pid;
}

static void srv_handle_sender_msg(struct server_ctx *sc, const kms_bridge_hdr_t *hdr,
                                  const uint8_t *payload, int recv_fd) {
    switch (hdr->kind) {
    case KMS_B2K_HELLO: {
        if (hdr->payload_len >= sizeof(kms_b2k_hello_t)) {
            const kms_b2k_hello_t *h = (const kms_b2k_hello_t *)payload;
            snprintf(sc->wl_display, sizeof(sc->wl_display), "%.*s",
                     (int)sizeof(h->wayland_display), h->wayland_display);
            snprintf(sc->xw_display, sizeof(sc->xw_display), "%.*s",
                     (int)sizeof(h->xwayland_display), h->xwayland_display);
            if (!sc->generix_mode) {
                srv_spawn_foreign_app(sc);
            }
        }
        if (recv_fd >= 0) close(recv_fd);
        break;
    }

    case KMS_B2K_SURFACE_MAP: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_surface_map_t) || hdr->bridge_id == 0) break;
        struct srv_surface *s = srv_alloc_surf(sc, hdr->bridge_id);
        if (s) {
            s->is_popup = false;
            memcpy(&s->map_info, payload, sizeof(s->map_info));
            s->sent_initial_frame = false;
            quic_send_gxbr_ctrl(sc->quic, KMS_B2K_SURFACE_MAP, hdr->bridge_id,
                                payload, hdr->payload_len);
        }
        break;
    }

    case KMS_B2K_SURFACE_META: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_surface_meta_t)) break;
        struct srv_surface *s = srv_find_surf(sc, hdr->bridge_id);
        if (s) {
            const kms_b2k_surface_meta_t *m = (const kms_b2k_surface_meta_t *)payload;
            memcpy(s->map_info.app_id, m->app_id, sizeof(s->map_info.app_id));
            memcpy(s->map_info.title, m->title, sizeof(s->map_info.title));
        }
        quic_send_gxbr_ctrl(sc->quic, KMS_B2K_SURFACE_META, hdr->bridge_id,
                            payload, hdr->payload_len);
        break;
    }

    case KMS_B2K_POPUP_MAP: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_popup_map_t) || hdr->bridge_id == 0) break;
        struct srv_surface *s = srv_alloc_surf(sc, hdr->bridge_id);
        if (s) {
            s->is_popup = true;
            memcpy(&s->popup_info, payload, sizeof(s->popup_info));
            s->sent_initial_frame = false;
            quic_send_gxbr_ctrl(sc->quic, KMS_B2K_POPUP_MAP, hdr->bridge_id,
                                payload, hdr->payload_len);
        }
        break;
    }

    case KMS_B2K_SURFACE_UNMAP:
    case KMS_B2K_POPUP_UNMAP: {
        if (recv_fd >= 0) close(recv_fd);
        struct srv_surface *s = srv_find_surf(sc, hdr->bridge_id);
        if (s) srv_free_surf(s);
        quic_send_gxbr_ctrl(sc->quic, hdr->kind, hdr->bridge_id, NULL, 0);
        break;
    }

    case KMS_B2K_SURFACE_COMMIT_SHM: {
        if (hdr->payload_len < sizeof(kms_b2k_commit_shm_t)) {
            if (recv_fd >= 0) close(recv_fd);
            break;
        }
        const kms_b2k_commit_shm_t *c = (const kms_b2k_commit_shm_t *)payload;
        struct srv_surface *s = srv_find_surf(sc, hdr->bridge_id);
        if (s && c->width > 0 && c->height > 0 && c->stride >= c->width * 4u) {
            size_t need = (size_t)c->stride * (size_t)c->height;
            bool resized = (s->width != c->width || s->height != c->height);
            if (c->has_fd && recv_fd >= 0 && c->shm_size >= need) {
                if (s->shm_map && s->shm_size > 0) {
                    munmap(s->shm_map, s->shm_size);
                    s->shm_map = NULL;
                    s->shm_size = 0;
                }
                if (s->shm_fd >= 0) {
                    close(s->shm_fd);
                    s->shm_fd = -1;
                }
                void *m = mmap(NULL, c->shm_size, PROT_READ, MAP_SHARED, recv_fd, 0);
                if (m != MAP_FAILED) {
                    s->shm_fd = recv_fd;
                    recv_fd = -1;
                    s->shm_map = (uint8_t *)m;
                    s->shm_size = c->shm_size;
                }
            }
            if (s->shm_map && s->shm_size >= need) {
                s->width = c->width;
                s->height = c->height;
                s->stride = c->stride;
                s->pixel_format = c->format;
                s->has_buffer = true;
                srv_send_surface_frame(sc, s, c->damage_x, c->damage_y,
                                       c->damage_w, c->damage_h, resized);
            }
        }
        if (recv_fd >= 0) close(recv_fd);
        break;
    }

    case KMS_B2K_CURSOR_SHAPE:
    case KMS_B2K_CLIPBOARD_TEXT:
    case KMS_B2K_SURFACE_REQUEST: {
        if (recv_fd >= 0) close(recv_fd);
        quic_send_gxbr_ctrl(sc->quic, hdr->kind, hdr->bridge_id, payload, hdr->payload_len);
        break;
    }

    default:
        if (recv_fd >= 0) close(recv_fd);
        break;
    }
}

static const char *ensure_xdg_runtime_dir(char *buf, size_t cap) {
    const char *cur = getenv("XDG_RUNTIME_DIR");
    if (cur && cur[0] && access(cur, W_OK | X_OK) == 0) {
        snprintf(buf, cap, "%s", cur);
        return buf;
    }
    uid_t uid = geteuid();
    snprintf(buf, cap, "/run/user/%u", (unsigned)uid);
    if (access(buf, W_OK | X_OK) == 0) {
        setenv("XDG_RUNTIME_DIR", buf, 1);
        return buf;
    }
    snprintf(buf, cap, "/tmp/runtime-%u", (unsigned)uid);
    mkdir(buf, 0700);
    chmod(buf, 0700);
    setenv("XDG_RUNTIME_DIR", buf, 1);
    return buf;
}

static int run_server(const char *argv0, const char *bind_ip, uint16_t port_hint,
                      bool daemonize, uint32_t codec_id, bool auto_codec,
                      uint32_t bitrate_kbps, bool enable_audio, bool enable_gamepad,
                      bool generix_mode, bool attach_mode, bool no_xwayland,
                      int cmd_argc, char **cmd_argv) {
    char rt_buf[128];
    const char *rt = ensure_xdg_runtime_dir(rt_buf, sizeof(rt_buf));

    int ready_pipe[2] = { -1, -1 };
    if (daemonize) {
        if (pipe2(ready_pipe, O_CLOEXEC) != 0) return 1;
        pid_t pid = fork();
        if (pid < 0) return 1;
        if (pid > 0) {
            close(ready_pipe[1]);
            char line[256];
            ssize_t n = read(ready_pipe[0], line, sizeof(line) - 1u);
            close(ready_pipe[0]);
            if (n > 0) {
                line[n] = '\0';
                fputs(line, stdout);
                fflush(stdout);
                return 0;
            }
            return 1;
        }
        close(ready_pipe[0]);
        setsid();
        /* Immediately detach stdin/stdout/stderr from SSH BEFORE spawning any
         * child (generix-wl-bridge, Xwayland, pactl, sbcl, or user apps), so
         * SSH exits immediately once GXQUIC is emitted and never hangs on
         * an inherited stderr pipe. */
        int dn = open("/dev/null", O_RDWR);
        if (dn >= 0) {
            dup2(dn, 0);
            dup2(dn, 1);
            char log_path[256];
            snprintf(log_path, sizeof(log_path), "%s/generix-stream-srv-%d.log",
                     rt, (int)getpid());
            int lfd = open(log_path, O_WRONLY | O_CREAT | O_TRUNC, 0600);
            if (lfd >= 0) {
                dup2(lfd, 2);
                close(lfd);
            } else {
                dup2(dn, 2);
            }
            if (dn > 2) close(dn);
        }
    }

    struct server_ctx sc;
    memset(&sc, 0, sizeof(sc));
    sc.listen_fd = -1;
    sc.sender_fd = -1;
    sc.codec_id = codec_id;
    sc.auto_codec = auto_codec;
    sc.bitrate_kbps = bitrate_kbps;
    sc.enable_audio = enable_audio;
    sc.enable_gamepad = enable_gamepad;
    sc.audio_sink_mod_id = -1;
    sc.generix_mode = generix_mode;
    sc.attach_mode = attach_mode;
    sc.no_xwayland = no_xwayland;
    sc.argv0 = argv0;
    sc.cmd_argc = cmd_argc;
    sc.cmd_argv = cmd_argv;
    sc.started_at_ms = now_ms();
    if (gethostname(sc.host_label, sizeof(sc.host_label) - 1u) != 0) {
        snprintf(sc.host_label, sizeof(sc.host_label), "remote");
    }
    char *dot = strchr(sc.host_label, '.');
    if (dot) *dot = '\0';

    snprintf(sc.sock_path, sizeof(sc.sock_path), "%s/gx-stream-srv-%d.sock", rt, (int)getpid());
    unlink(sc.sock_path);

    sc.listen_fd = socket(AF_UNIX, SOCK_SEQPACKET | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (sc.listen_fd < 0) return 1;
    struct sockaddr_un uaddr;
    memset(&uaddr, 0, sizeof(uaddr));
    uaddr.sun_family = AF_UNIX;
    snprintf(uaddr.sun_path, sizeof(uaddr.sun_path), "%.107s", sc.sock_path);
    if (bind(sc.listen_fd, (struct sockaddr *)&uaddr, sizeof(uaddr)) != 0 ||
        listen(sc.listen_fd, 4) != 0) {
        close(sc.listen_fd);
        return 1;
    }
    chmod(sc.sock_path, 0600);

    gx_quic_config_t qcfg;
    memset(&qcfg, 0, sizeof(qcfg));
    qcfg.idle_timeout_ms = GX_STREAM_GRACE_MS;
    qcfg.allow_reconnect = true;
    qcfg.cbs.on_connected = srv_on_quic_connected;
    qcfg.cbs.on_disconnected = srv_on_quic_disconnected;
    qcfg.cbs.on_control_msg = srv_on_quic_ctrl;
    qcfg.user_data = &sc;

    uint16_t bound_port = 0;
    char pin[GX_QUIC_CERT_SHA256_HEX_LEN + 1u] = {0};
    sc.quic = gx_quic_server_create(bind_ip, port_hint, &qcfg, &bound_port, pin, sizeof(pin));
    if (!sc.quic) {
        close(sc.listen_fd);
        unlink(sc.sock_path);
        return 1;
    }

    /* Spawn the local capture sender (generix-wl-bridge or native Generix helper) */
    if (!generix_mode) {
        char bridge_bin[512];
        resolve_sibling_path(argv0, "generix-wl-bridge", bridge_bin, sizeof(bridge_bin));
        pid_t bpid = fork();
        if (bpid == 0) {
            if (daemonize) {
                int dn = open("/dev/null", O_RDWR);
                if (dn >= 0) { dup2(dn, 0); dup2(dn, 1); close(dn); }
            }
            const char *bargs[8];
            int bi = 0;
            bargs[bi++] = bridge_bin;
            bargs[bi++] = "--socket";
            bargs[bi++] = sc.sock_path;
            bargs[bi++] = "--shm-only";
            if (no_xwayland) bargs[bi++] = "--no-xwayland";
            bargs[bi] = NULL;
            execvp(bridge_bin, (char *const *)bargs);
            fprintf(stderr, "[generix-stream] failed to exec %s: %s\n", bridge_bin, strerror(errno));
            _exit(127);
        }
        if (bpid > 0) sc.bridge_pid = bpid;
    } else if (cmd_argc > 0) {
        char helper[512];
        resolve_sibling_path(argv0, "../scripts/generix-stream-native.lisp", helper, sizeof(helper));
        if (access(helper, R_OK) != 0) {
            snprintf(helper, sizeof(helper), "scripts/generix-stream-native.lisp");
        }
        pid_t bpid = fork();
        if (bpid == 0) {
            if (daemonize) {
                int dn = open("/dev/null", O_RDWR);
                if (dn >= 0) { dup2(dn, 0); dup2(dn, 1); close(dn); }
            }
            const char *bargs[12];
            int bi = 0;
            bargs[bi++] = "sbcl";
            bargs[bi++] = "--noinform";
            bargs[bi++] = "--non-interactive";
            bargs[bi++] = "--script";
            bargs[bi++] = helper;
            bargs[bi++] = sc.sock_path;
            bargs[bi++] = attach_mode ? "attach" : "launch";
            bargs[bi++] = cmd_argv[0];
            bargs[bi] = NULL;
            execvp("sbcl", (char *const *)bargs);
            fprintf(stderr, "[generix-stream] failed to exec sbcl for native stream: %s\n", strerror(errno));
            _exit(127);
        }
        if (bpid > 0) sc.bridge_pid = bpid;
    }

    if (sc.enable_audio) {
        char tag[32], mon[128] = {0};
        snprintf(tag, sizeof(tag), "%d", (int)getpid());
        sc.audio_sink_mod_id = gx_audio_create_virtual_sink(tag, sc.audio_sink_name,
                                                            sizeof(sc.audio_sink_name),
                                                            mon, sizeof(mon));
        sc.audio_tx = gx_audio_tx_create(true,
                                         (sc.audio_sink_mod_id > 0 && mon[0]) ? mon : NULL,
                                         96000u);
    }

    /* Emit Mosh-style bootstrap line */
    char boot_line[160];
    int blen = snprintf(boot_line, sizeof(boot_line), "GXQUIC %u %s\n", (unsigned)bound_port, pin);
    if (daemonize) {
        if (write(ready_pipe[1], boot_line, (size_t)blen) < 0) {}
        close(ready_pipe[1]);
    } else {
        fputs(boot_line, stdout);
        fflush(stdout);
    }

    uint8_t rx_buf[65536];
    uint8_t audio_dgram[GX_AUDIO_MAX_DGRAM];
    while (!g_stop) {
        struct pollfd pfds[4];
        nfds_t nfds = 0;
        int idx_quic = (int)nfds;
        pfds[nfds++] = (struct pollfd){ .fd = gx_quic_fd(sc.quic), .events = POLLIN };
        int idx_listen = -1, idx_sender = -1, idx_audio = -1;
        if (sc.listen_fd >= 0) {
            idx_listen = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = sc.listen_fd, .events = POLLIN };
        }
        if (sc.sender_fd >= 0) {
            idx_sender = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = sc.sender_fd, .events = POLLIN };
        }
        if (sc.audio_tx && gx_audio_tx_wake_fd(sc.audio_tx) >= 0) {
            idx_audio = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = gx_audio_tx_wake_fd(sc.audio_tx), .events = POLLIN };
        }

        int t = gx_quic_next_timeout_ms(sc.quic);
        if (t > 25) t = 25;
        poll(pfds, nfds, t);

        gx_quic_step(sc.quic);
        (void)idx_quic;

        if (idx_audio >= 0 && (pfds[idx_audio].revents & POLLIN) && sc.audio_tx) {
            uint32_t dlen;
            while ((dlen = gx_audio_tx_pop_dgram(sc.audio_tx, audio_dgram, sizeof(audio_dgram))) > 0) {
                if (gx_quic_is_connected(sc.quic)) {
                    gx_quic_send_datagram(sc.quic, audio_dgram, dlen);
                }
            }
        }

        if (idx_listen >= 0 && (pfds[idx_listen].revents & POLLIN)) {
            int cfd = accept(sc.listen_fd, NULL, NULL);
            if (cfd >= 0) {
                set_nonblock_cloexec(cfd);
                if (sc.sender_fd >= 0) close(sc.sender_fd);
                sc.sender_fd = cfd;
            }
        }

        if (idx_sender >= 0 && (pfds[idx_sender].revents & (POLLIN | POLLHUP | POLLERR))) {
            for (;;) {
                kms_bridge_hdr_t hdr;
                int rfd = -1;
                int rc = kms_bridge_recv_msg(sc.sender_fd, &hdr, rx_buf, sizeof(rx_buf), &rfd);
                if (rc == 1) {
                    srv_handle_sender_msg(&sc, &hdr, rx_buf, rfd);
                    continue;
                }
                if (rc == 0) {
                    close(sc.sender_fd);
                    sc.sender_fd = -1;
                    g_stop = 1;
                    break;
                }
                if (errno == EAGAIN || errno == EWOULDBLOCK) break;
                close(sc.sender_fd);
                sc.sender_fd = -1;
                g_stop = 1;
                break;
            }
        }

        /* Reap child app; stop when launched app exits */
        if (sc.app_pid > 0) {
            int st = 0;
            if (waitpid(sc.app_pid, &st, WNOHANG) == sc.app_pid) {
                sc.app_pid = 0;
                g_stop = 1;
            }
        }
        if (sc.bridge_pid > 0) {
            int st = 0;
            if (waitpid(sc.bridge_pid, &st, WNOHANG) == sc.bridge_pid) {
                sc.bridge_pid = 0;
                if (sc.sender_fd < 0) g_stop = 1;
            }
        }

        /* Grace timeout checks */
        uint64_t now = now_ms();
        if (!sc.ever_connected && (now - sc.started_at_ms) > GX_STREAM_GRACE_MS * 2u) {
            break;
        }
        if (sc.ever_connected && !gx_quic_is_connected(sc.quic)) {
            if (sc.client_explicit_close) break;
            if (sc.disconnected_at_ms > 0 && (now - sc.disconnected_at_ms) > GX_STREAM_GRACE_MS) {
                break;
            }
        }
    }

    if (sc.audio_tx) gx_audio_tx_destroy(sc.audio_tx);
    if (sc.audio_sink_mod_id > 0) gx_audio_destroy_virtual_sink(sc.audio_sink_mod_id);
    if (sc.gpad_uinput) gx_gpad_uinput_destroy(sc.gpad_uinput);
    if (sc.quic) {
        gx_quic_close(sc.quic, 0);
        gx_quic_destroy(sc.quic);
    }
    if (sc.app_pid > 0) { kill(sc.app_pid, SIGTERM); waitpid(sc.app_pid, NULL, WNOHANG); }
    if (sc.bridge_pid > 0) { kill(sc.bridge_pid, SIGTERM); waitpid(sc.bridge_pid, NULL, WNOHANG); }
    for (uint32_t i = 0; i < MAX_SURFACES; i++) srv_free_surf(&sc.surfaces[i]);
    if (sc.sender_fd >= 0) close(sc.sender_fd);
    if (sc.listen_fd >= 0) close(sc.listen_fd);
    unlink(sc.sock_path);
    free(sc.scratch_raw);
    free(sc.scratch_tx);
    return 0;
}

/* ==========================================================================
 * CLIENT MODE (Receiving host: QUIC -> LZ4 decode -> KMS GXBR or Wayland sink)
 * ========================================================================== */
struct cli_kms_surface {
    bool     in_use;
    uint32_t bridge_id;
    int      shm_fd;
    uint8_t *shm_map;
    size_t   shm_cap;
    uint32_t width;
    uint32_t height;
    uint32_t stride;
    bool     fd_sent;
};

struct cli_vdec_slot {
    bool            in_use;
    uint32_t        bridge_id;
    uint32_t        codec_id;
    gx_video_dec_t *dec;
};

struct client_ctx {
    gx_quic_endpoint_t   *quic;
    bool                  use_kms_sink;
    int                   kms_fd;
    gx_wl_sink_t         *wl_sink;
    bool                  enable_audio;
    bool                  enable_gamepad;
    gx_audio_rx_t        *audio_rx;
    gx_gpad_reader_t     *gpad_reader;

    char                  host_label[64];
    bool                  ever_connected;
    bool                  user_closing;
    uint64_t              disconnected_at_ms;
    uint64_t              last_reconnect_ms;
    uint32_t              mapped_surfaces;

    struct cli_kms_surface kms_surfs[MAX_SURFACES];
    struct cli_vdec_slot   vdecs[MAX_SURFACES];
    uint8_t               *decode_buf;
    size_t                 decode_cap;
};

static gx_video_dec_t *cli_get_vdec(struct client_ctx *cc, uint32_t bid, uint32_t codec_id) {
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (cc->vdecs[i].in_use && cc->vdecs[i].bridge_id == bid) {
            if (cc->vdecs[i].codec_id != codec_id) {
                gx_video_dec_destroy(cc->vdecs[i].dec);
                cc->vdecs[i].dec = gx_video_dec_create(codec_id);
                cc->vdecs[i].codec_id = codec_id;
            }
            return cc->vdecs[i].dec;
        }
    }
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (!cc->vdecs[i].in_use) {
            cc->vdecs[i].in_use = true;
            cc->vdecs[i].bridge_id = bid;
            cc->vdecs[i].codec_id = codec_id;
            cc->vdecs[i].dec = gx_video_dec_create(codec_id);
            return cc->vdecs[i].dec;
        }
    }
    return NULL;
}

static void cli_free_vdec(struct client_ctx *cc, uint32_t bid) {
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (cc->vdecs[i].in_use && cc->vdecs[i].bridge_id == bid) {
            gx_video_dec_destroy(cc->vdecs[i].dec);
            memset(&cc->vdecs[i], 0, sizeof(cc->vdecs[i]));
        }
    }
}

static void cli_on_quic_datagram(void *user, const uint8_t *data, uint32_t len) {
    struct client_ctx *cc = (struct client_ctx *)user;
    if (!cc->audio_rx) {
        bool use_pulse = !(getenv("GENERIX_AUDIO_NO_PULSE") &&
                           strcmp(getenv("GENERIX_AUDIO_NO_PULSE"), "1") == 0);
        cc->audio_rx = gx_audio_rx_create(use_pulse, cc->host_label);
    }
    if (cc->audio_rx) {
        gx_audio_rx_feed_dgram(cc->audio_rx, data, len, NULL, 0);
    }
}

static struct cli_kms_surface *cli_find_kms_surf(struct client_ctx *cc, uint32_t bid) {
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (cc->kms_surfs[i].in_use && cc->kms_surfs[i].bridge_id == bid) {
            return &cc->kms_surfs[i];
        }
    }
    return NULL;
}

static struct cli_kms_surface *cli_alloc_kms_surf(struct client_ctx *cc, uint32_t bid) {
    struct cli_kms_surface *s = cli_find_kms_surf(cc, bid);
    if (s) return s;
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        if (!cc->kms_surfs[i].in_use) {
            s = &cc->kms_surfs[i];
            memset(s, 0, sizeof(*s));
            s->in_use = true;
            s->bridge_id = bid;
            s->shm_fd = -1;
            return s;
        }
    }
    return NULL;
}

static void cli_free_kms_surf(struct cli_kms_surface *s) {
    if (!s || !s->in_use) return;
    if (s->shm_map && s->shm_cap > 0) munmap(s->shm_map, s->shm_cap);
    if (s->shm_fd >= 0) close(s->shm_fd);
    memset(s, 0, sizeof(*s));
    s->shm_fd = -1;
}

static int cli_ensure_kms_shm(struct cli_kms_surface *s, uint32_t w, uint32_t h) {
    uint32_t stride = w * 4u;
    size_t need = (size_t)stride * (size_t)h;
    if (s->shm_map && s->shm_cap >= need) {
        s->width = w;
        s->height = h;
        s->stride = stride;
        return 0;
    }
    if (s->shm_map && s->shm_cap > 0) {
        munmap(s->shm_map, s->shm_cap);
        s->shm_map = NULL;
        s->shm_cap = 0;
    }
    if (s->shm_fd >= 0) { close(s->shm_fd); s->shm_fd = -1; }

    int fd = memfd_create("gx-stream-kms-shm", MFD_CLOEXEC);
    if (fd < 0) return -1;
    if (ftruncate(fd, (off_t)need) != 0) { close(fd); return -1; }
    void *m = mmap(NULL, need, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (m == MAP_FAILED) { close(fd); return -1; }
    s->shm_fd = fd;
    s->shm_map = (uint8_t *)m;
    s->shm_cap = need;
    s->width = w;
    s->height = h;
    s->stride = stride;
    s->fd_sent = false;
    return 0;
}

static void cli_on_wl_k2b(void *user, uint16_t kind, uint32_t bridge_id,
                          const void *payload, uint32_t payload_len) {
    struct client_ctx *cc = (struct client_ctx *)user;
    if (kind == KMS_K2B_SURFACE_CLOSE) cc->user_closing = true;
    quic_send_gxbr_ctrl(cc->quic, kind, bridge_id, payload, payload_len);
}

static void cli_on_quic_connected(void *user) {
    struct client_ctx *cc = (struct client_ctx *)user;
    bool first = !cc->ever_connected;
    cc->ever_connected = true;
    cc->disconnected_at_ms = 0;
    if (first) {
        fprintf(stderr, "[generix-stream] QUIC connected (%s)\n", cc->host_label);
    }

    if (cc->use_kms_sink && cc->kms_fd >= 0) {
        kms_b2k_hello_v2_t h;
        memset(&h, 0, sizeof(h));
        h.peer_kind = GXBR_PEER_REMOTE_STREAM;
        h.capabilities = GXBR_CAP_CODEC_LZ4 | GXBR_CAP_HANDOFF;
        snprintf(h.host_label, sizeof(h.host_label), "%s", cc->host_label);
        kms_bridge_send_msg(cc->kms_fd, KMS_B2K_HELLO_V2, 0, &h, sizeof(h), -1);
    }
}

static void cli_on_quic_disconnected(void *user, int reason) {
    (void)reason;
    struct client_ctx *cc = (struct client_ctx *)user;
    if (cc->disconnected_at_ms == 0) {
        cc->disconnected_at_ms = now_ms();
    }
}

static void cli_on_quic_ctrl(void *user, const uint8_t *data, uint32_t len) {
    struct client_ctx *cc = (struct client_ctx *)user;
    if (len < sizeof(kms_bridge_hdr_t)) return;
    kms_bridge_hdr_t hdr;
    memcpy(&hdr, data, sizeof(hdr));
    if (hdr.magic != KMS_BRIDGE_MAGIC) return;
    const uint8_t *payload = data + sizeof(hdr);
    uint32_t plen = len - (uint32_t)sizeof(hdr);

    if (hdr.kind == KMS_B2K_HELLO_V2 && plen >= sizeof(kms_b2k_hello_v2_t)) {
        const kms_b2k_hello_v2_t *h = (const kms_b2k_hello_v2_t *)payload;
        if (cc->host_label[0] == '\0' && h->host_label[0] != '\0') {
            snprintf(cc->host_label, sizeof(cc->host_label), "%.*s",
                     (int)sizeof(h->host_label), h->host_label);
        }
        if (cc->use_kms_sink && cc->kms_fd >= 0) {
            kms_b2k_hello_v2_t fwd = *h;
            if (cc->host_label[0] != '\0') {
                snprintf(fwd.host_label, sizeof(fwd.host_label), "%s", cc->host_label);
            }
            kms_bridge_send_msg(cc->kms_fd, KMS_B2K_HELLO_V2, 0, &fwd, sizeof(fwd), -1);
        }
        return;
    }

    if (hdr.kind == KMS_B2K_SURFACE_MAP) {
        cc->mapped_surfaces++;
        if (cc->use_kms_sink) {
            cli_alloc_kms_surf(cc, hdr.bridge_id);
            kms_bridge_send_msg(cc->kms_fd, hdr.kind, hdr.bridge_id, payload, plen, -1);
        } else if (cc->wl_sink && plen >= sizeof(kms_b2k_surface_map_t)) {
            const kms_b2k_surface_map_t *m = (const kms_b2k_surface_map_t *)payload;
            char app_id[129], title[257];
            snprintf(app_id, sizeof(app_id), "%.*s", (int)sizeof(m->app_id), m->app_id);
            snprintf(title,  sizeof(title),  "%.*s", (int)sizeof(m->title),  m->title);
            gx_wl_sink_map_surface(cc->wl_sink, hdr.bridge_id, app_id, title, m->init_w, m->init_h);
        }
        return;
    }

    if (hdr.kind == KMS_B2K_SURFACE_META) {
        if (cc->use_kms_sink) {
            kms_bridge_send_msg(cc->kms_fd, hdr.kind, hdr.bridge_id, payload, plen, -1);
        } else if (cc->wl_sink && plen >= sizeof(kms_b2k_surface_meta_t)) {
            const kms_b2k_surface_meta_t *m = (const kms_b2k_surface_meta_t *)payload;
            char app_id[129], title[257];
            snprintf(app_id, sizeof(app_id), "%.*s", (int)sizeof(m->app_id), m->app_id);
            snprintf(title,  sizeof(title),  "%.*s", (int)sizeof(m->title),  m->title);
            gx_wl_sink_update_meta(cc->wl_sink, hdr.bridge_id, app_id, title);
        }
        return;
    }

    if (hdr.kind == KMS_B2K_SURFACE_UNMAP) {
        if (cc->mapped_surfaces > 0) cc->mapped_surfaces--;
        cli_free_vdec(cc, hdr.bridge_id);
        if (cc->use_kms_sink) {
            struct cli_kms_surface *s = cli_find_kms_surf(cc, hdr.bridge_id);
            if (s) cli_free_kms_surf(s);
            kms_bridge_send_msg(cc->kms_fd, hdr.kind, hdr.bridge_id, NULL, 0, -1);
        } else if (cc->wl_sink) {
            gx_wl_sink_unmap_surface(cc->wl_sink, hdr.bridge_id);
        }
        return;
    }

    if (cc->use_kms_sink && cc->kms_fd >= 0) {
        if (hdr.kind == KMS_B2K_POPUP_MAP) {
            cli_alloc_kms_surf(cc, hdr.bridge_id);
        } else if (hdr.kind == KMS_B2K_POPUP_UNMAP) {
            struct cli_kms_surface *s = cli_find_kms_surf(cc, hdr.bridge_id);
            if (s) cli_free_kms_surf(s);
        }
        kms_bridge_send_msg(cc->kms_fd, hdr.kind, hdr.bridge_id,
                            plen ? payload : NULL, plen, -1);
    }
}

static void cli_on_quic_frame(void *user, int64_t stream_id,
                              const uint8_t *data, uint32_t len) {
    (void)stream_id;
    struct client_ctx *cc = (struct client_ctx *)user;
    if (len < sizeof(gx_stream_frame_hdr_t)) return;

    gx_stream_frame_hdr_t fh;
    memcpy(&fh, data, sizeof(fh));
    if (fh.magic != GX_STREAM_FRAME_MAGIC || fh.width == 0 || fh.height == 0) return;
    if (sizeof(fh) + fh.payload_len > len) return;

    const uint8_t *src = data + sizeof(fh);
    const uint8_t *rect_pixels = NULL;
    uint32_t rect_stride = fh.damage_w * 4u;
    size_t expect_raw = (size_t)rect_stride * (size_t)fh.damage_h;
    if (fh.raw_len != expect_raw || expect_raw == 0) return;

    uint64_t t0 = now_ms();
    if (fh.codec_id == GXBR_CODEC_LZ4_RECT) {
        if (expect_raw > cc->decode_cap) {
            uint8_t *nb = (uint8_t *)realloc(cc->decode_buf, expect_raw);
            if (!nb) return;
            cc->decode_buf = nb;
            cc->decode_cap = expect_raw;
        }
        int dsz = LZ4_decompress_safe((const char *)src, (char *)cc->decode_buf,
                                      (int)fh.payload_len, (int)expect_raw);
        if (dsz != (int)expect_raw) return;
        rect_pixels = cc->decode_buf;
    } else if (fh.codec_id == GXBR_CODEC_RAW) {
        if (fh.payload_len != expect_raw) return;
        rect_pixels = src;
    } else if (fh.codec_id == GXBR_CODEC_H264 || fh.codec_id == GXBR_CODEC_HEVC) {
        gx_video_dec_t *dec = cli_get_vdec(cc, fh.bridge_id, fh.codec_id);
        if (!dec) return;
        size_t full_bytes = (size_t)fh.width * (size_t)fh.height * 4u;
        if (full_bytes > cc->decode_cap) {
            uint8_t *nb = (uint8_t *)realloc(cc->decode_buf, full_bytes);
            if (!nb) return;
            cc->decode_buf = nb;
            cc->decode_cap = full_bytes;
        }
        int drc = gx_video_dec_decode_to_bgra(dec, src, fh.payload_len,
                                              cc->decode_buf, fh.width, fh.height,
                                              fh.width * 4u);
        if (drc != 0) {
            /* Send ACK even if decoder needs one more packet */
            kms_k2b_frame_ack_t ack = { fh.frame_seq, GX_STREAM_DEFAULT_CREDITS, 0u };
            quic_send_gxbr_ctrl(cc->quic, KMS_K2B_FRAME_ACK, fh.bridge_id, &ack, sizeof(ack));
            return;
        }
        fh.damage_x = 0;
        fh.damage_y = 0;
        fh.damage_w = fh.width;
        fh.damage_h = fh.height;
        rect_stride = fh.width * 4u;
        rect_pixels = cc->decode_buf;
    } else {
        return;
    }

    if (cc->use_kms_sink && cc->kms_fd >= 0) {
        struct cli_kms_surface *s = cli_find_kms_surf(cc, fh.bridge_id);
        if (s && cli_ensure_kms_shm(s, fh.width, fh.height) == 0) {
            int32_t x0 = fh.damage_x < 0 ? 0 : fh.damage_x;
            int32_t y0 = fh.damage_y < 0 ? 0 : fh.damage_y;
            uint32_t rw = fh.damage_w;
            uint32_t rh = fh.damage_h;
            if ((uint32_t)x0 + rw > fh.width)  rw = fh.width - (uint32_t)x0;
            if ((uint32_t)y0 + rh > fh.height) rh = fh.height - (uint32_t)y0;
            for (uint32_t row = 0; row < rh; row++) {
                memcpy(s->shm_map + (size_t)(y0 + (int32_t)row) * s->stride + (size_t)x0 * 4u,
                       rect_pixels + (size_t)row * rect_stride,
                       (size_t)rw * 4u);
            }
            kms_b2k_commit_shm_t c;
            memset(&c, 0, sizeof(c));
            c.width = s->width;
            c.height = s->height;
            c.stride = s->stride;
            c.format = fh.pixel_format;
            c.shm_size = (uint32_t)s->shm_cap;
            c.has_fd = s->fd_sent ? 0u : 1u;
            c.damage_x = x0;
            c.damage_y = y0;
            c.damage_w = rw;
            c.damage_h = rh;
            kms_bridge_send_msg(cc->kms_fd, KMS_B2K_SURFACE_COMMIT_SHM, fh.bridge_id,
                                &c, sizeof(c), s->fd_sent ? -1 : s->shm_fd);
            s->fd_sent = true;
        }
    } else if (cc->wl_sink) {
        gx_wl_sink_commit_pixels(cc->wl_sink, fh.bridge_id, fh.width, fh.height,
                                 fh.pixel_format, fh.damage_x, fh.damage_y,
                                 fh.damage_w, fh.damage_h, rect_pixels, rect_stride);
    }

    uint64_t dt_us = (now_ms() - t0) * 1000ULL;
    kms_k2b_frame_ack_t ack = { fh.frame_seq, GX_STREAM_DEFAULT_CREDITS, (uint32_t)dt_us };
    quic_send_gxbr_ctrl(cc->quic, KMS_K2B_FRAME_ACK, fh.bridge_id, &ack, sizeof(ack));
}

struct kms_sock_cand {
    char   path[256];
    time_t mtime_sec;
    long   mtime_nsec;
};

static int cmp_kms_sock_cand_desc(const void *a, const void *b) {
    const struct kms_sock_cand *ca = (const struct kms_sock_cand *)a;
    const struct kms_sock_cand *cb = (const struct kms_sock_cand *)b;
    if (ca->mtime_sec != cb->mtime_sec) return (cb->mtime_sec > ca->mtime_sec) ? 1 : -1;
    if (ca->mtime_nsec != cb->mtime_nsec) return (cb->mtime_nsec > ca->mtime_nsec) ? 1 : -1;
    return strcmp(cb->path, ca->path);
}

static int try_connect_kms_socket(const char *path) {
    if (!path || !path[0]) return -1;
    struct sockaddr_un uaddr;
    memset(&uaddr, 0, sizeof(uaddr));
    uaddr.sun_family = AF_UNIX;
    if (strlen(path) >= sizeof(uaddr.sun_path)) {
        errno = ENAMETOOLONG;
        return -1;
    }
    snprintf(uaddr.sun_path, sizeof(uaddr.sun_path), "%s", path);
    int fd = socket(AF_UNIX, SOCK_SEQPACKET | SOCK_CLOEXEC, 0);
    if (fd < 0) return -1;
    if (connect(fd, (struct sockaddr *)&uaddr, sizeof(uaddr)) != 0) {
        int saved = errno;
        close(fd);
        errno = saved;
        return -1;
    }
    return fd;
}

static void collect_kms_sockets_in_dir(const char *dir_path, uid_t uid,
                                       struct kms_sock_cand *cands,
                                       size_t *count, size_t max_cands) {
    if (!dir_path || !dir_path[0] || *count >= max_cands) return;
    DIR *dp = opendir(dir_path);
    if (!dp) return;
    const char *prefix = "generix-kms-bridge-";
    size_t plen = strlen(prefix);
    struct dirent *de;
    while ((de = readdir(dp)) != NULL && *count < max_cands) {
        const char *name = de->d_name;
        size_t nlen = strlen(name);
        if (nlen <= plen + 5u) continue;
        if (strncmp(name, prefix, plen) != 0) continue;
        if (strcmp(name + nlen - 5u, ".sock") != 0) continue;

        /* Skip sockets clearly belonging to a dead PID (generix-kms-bridge-<pid>-<seq>.sock). */
        char *endp = NULL;
        long pid_val = strtol(name + plen, &endp, 10);
        if (pid_val > 0 && endp && *endp == '-') {
            if (kill((pid_t)pid_val, 0) != 0 && errno == ESRCH) continue;
        }

        char full[256];
        int w = snprintf(full, sizeof(full), "%s/%s", dir_path, name);
        if (w <= 0 || (size_t)w >= sizeof(full)) continue;

        struct stat st;
        if (stat(full, &st) != 0) continue;
        if (!S_ISSOCK(st.st_mode)) continue;
        if (st.st_uid != uid) continue;

        snprintf(cands[*count].path, sizeof(cands[*count].path), "%s", full);
        cands[*count].mtime_sec = st.st_mtim.tv_sec;
        cands[*count].mtime_nsec = st.st_mtim.tv_nsec;
        (*count)++;
    }
    closedir(dp);
}

static void copy_path_bounded(char *dst, size_t cap, const char *src) {
    if (!dst || cap == 0) return;
    if (!src) { dst[0] = '\0'; return; }
    size_t n = strlen(src);
    if (n >= cap) n = cap - 1u;
    memcpy(dst, src, n);
    dst[n] = '\0';
}

/* Auto-discover and connect to the active Generix KMS GXBR socket.
 * Priority:
 *   1. Explicit --kms-socket argument (strict: no fallback if it fails).
 *   2. GENERIX_KMS_BRIDGE_SOCK environment variable (falls through if stale).
 *   3. Newest live `generix-kms-bridge-*.sock` in $XDG_RUNTIME_DIR,
 *      /run/user/<uid>, or /tmp (handles SIDE2 terminals & SSH shells). */
static int connect_kms_bridge_auto(const char *kms_sock_arg,
                                   char *connected_out, size_t out_cap) {
    if (connected_out && out_cap > 0) connected_out[0] = '\0';

    if (kms_sock_arg && kms_sock_arg[0]) {
        int fd = try_connect_kms_socket(kms_sock_arg);
        if (fd >= 0) copy_path_bounded(connected_out, out_cap, kms_sock_arg);
        return fd;
    }

    const char *env_sock = getenv("GENERIX_KMS_BRIDGE_SOCK");
    if (env_sock && env_sock[0]) {
        int fd = try_connect_kms_socket(env_sock);
        if (fd >= 0) {
            copy_path_bounded(connected_out, out_cap, env_sock);
            return fd;
        }
    }

    uid_t uid = geteuid();
    char run_user[64];
    snprintf(run_user, sizeof(run_user), "/run/user/%u", (unsigned)uid);
    const char *xdg = getenv("XDG_RUNTIME_DIR");
    const char *dirs[3] = { xdg, run_user, "/tmp" };

    struct kms_sock_cand cands[32];
    size_t count = 0;
    for (int i = 0; i < 3; i++) {
        if (!dirs[i] || !dirs[i][0]) continue;
        bool dup = false;
        for (int j = 0; j < i; j++) {
            if (dirs[j] && strcmp(dirs[j], dirs[i]) == 0) { dup = true; break; }
        }
        if (dup) continue;
        collect_kms_sockets_in_dir(dirs[i], uid, cands, &count, 32);
    }
    if (count > 1) {
        qsort(cands, count, sizeof(cands[0]), cmp_kms_sock_cand_desc);
    }
    for (size_t i = 0; i < count; i++) {
        int fd = try_connect_kms_socket(cands[i].path);
        if (fd >= 0) {
            copy_path_bounded(connected_out, out_cap, cands[i].path);
            return fd;
        }
    }
    errno = ENOENT;
    return -1;
}

static int run_client(const char *remote_host, uint16_t remote_port,
                      const char *pin_hex, const char *host_label,
                      const char *sink_mode, const char *kms_sock_arg,
                      bool enable_audio, bool enable_gamepad) {
    struct client_ctx cc;
    memset(&cc, 0, sizeof(cc));
    cc.kms_fd = -1;
    cc.enable_audio = enable_audio;
    cc.enable_gamepad = enable_gamepad;
    snprintf(cc.host_label, sizeof(cc.host_label), "%s",
             (host_label && host_label[0]) ? host_label : remote_host);

    bool want_kms = (strcmp(sink_mode, "kms") == 0);
    bool want_auto = (strcmp(sink_mode, "auto") == 0);
    char connected_kms[256] = {0};

    if (want_kms || want_auto) {
        int fd = connect_kms_bridge_auto(kms_sock_arg, connected_kms, sizeof(connected_kms));
        if (fd >= 0) {
            set_nonblock_cloexec(fd);
            cc.use_kms_sink = true;
            cc.kms_fd = fd;
            if (!kms_sock_arg || !kms_sock_arg[0]) {
                fprintf(stderr, "[generix-stream] auto-selected KMS bridge: %s\n", connected_kms);
            }
        } else if (want_kms || (kms_sock_arg && kms_sock_arg[0])) {
            fprintf(stderr, "[generix-stream] KMS bridge connect failed (%s): %s\n",
                    (kms_sock_arg && kms_sock_arg[0]) ? kms_sock_arg : "auto-discover",
                    strerror(errno));
            return 1;
        }
    }

    if (!cc.use_kms_sink) {
        gx_wl_sink_cbs_t wcbs = { .on_k2b_msg = cli_on_wl_k2b };
        cc.wl_sink = gx_wl_sink_create(cc.host_label, wcbs, &cc);
        if (!cc.wl_sink) {
            fprintf(stderr, "[generix-stream] failed to connect KMS bridge (auto) or Wayland sink (WAYLAND_DISPLAY=%s)\n",
                    getenv("WAYLAND_DISPLAY") ? getenv("WAYLAND_DISPLAY") : "<unset>");
            return 1;
        }
        cc.use_kms_sink = false;
    }

    gx_quic_config_t qcfg;
    memset(&qcfg, 0, sizeof(qcfg));
    qcfg.idle_timeout_ms = GX_STREAM_GRACE_MS;
    qcfg.cbs.on_connected = cli_on_quic_connected;
    qcfg.cbs.on_disconnected = cli_on_quic_disconnected;
    qcfg.cbs.on_control_msg = cli_on_quic_ctrl;
    qcfg.cbs.on_frame_msg = cli_on_quic_frame;
    qcfg.cbs.on_datagram = cli_on_quic_datagram;
    qcfg.user_data = &cc;

    if (cc.enable_gamepad) {
        cc.gpad_reader = gx_gpad_reader_create();
    }

    cc.quic = gx_quic_client_create(remote_host, remote_port, pin_hex, &qcfg);
    if (!cc.quic) {
        fprintf(stderr, "[generix-stream] failed to create QUIC client to %s:%u\n",
                remote_host, (unsigned)remote_port);
        if (cc.kms_fd >= 0) close(cc.kms_fd);
        if (cc.wl_sink) gx_wl_sink_destroy(cc.wl_sink);
        return 1;
    }
    gx_quic_step(cc.quic);

    uint8_t rx_buf[65536];
    uint64_t start_ms = now_ms();
    while (!g_stop) {
        struct pollfd pfds[2];
        nfds_t nfds = 0;
        pfds[nfds++] = (struct pollfd){ .fd = gx_quic_fd(cc.quic), .events = POLLIN };
        int idx_sink = -1;
        if (cc.use_kms_sink && cc.kms_fd >= 0) {
            idx_sink = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = cc.kms_fd, .events = POLLIN };
        } else if (cc.wl_sink) {
            idx_sink = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = gx_wl_sink_fd(cc.wl_sink), .events = POLLIN };
            gx_wl_sink_flush(cc.wl_sink);
        }

        int t = gx_quic_next_timeout_ms(cc.quic);
        if (t > 25) t = 25;
        poll(pfds, nfds, t);

        gx_quic_step(cc.quic);

        if (cc.gpad_reader && gx_quic_is_connected(cc.quic)) {
            kms_k2b_gamepad_t gp;
            if (gx_gpad_reader_poll(cc.gpad_reader, &gp)) {
                quic_send_gxbr_ctrl(cc.quic, KMS_K2B_INPUT_GAMEPAD, 0, &gp, sizeof(gp));
            }
        }

        if (idx_sink >= 0 && (pfds[idx_sink].revents & (POLLIN | POLLHUP | POLLERR))) {
            if (cc.use_kms_sink) {
                for (;;) {
                    kms_bridge_hdr_t hdr;
                    int rfd = -1;
                    int rc = kms_bridge_recv_msg(cc.kms_fd, &hdr, rx_buf, sizeof(rx_buf), &rfd);
                    if (rfd >= 0) close(rfd);
                    if (rc == 1) {
                        if (hdr.kind == KMS_K2B_SURFACE_CLOSE) cc.user_closing = true;
                        quic_send_gxbr_ctrl(cc.quic, hdr.kind, hdr.bridge_id,
                                            hdr.payload_len ? rx_buf : NULL, hdr.payload_len);
                        continue;
                    }
                    if (rc == 0 || (rc < 0 && errno != EAGAIN && errno != EWOULDBLOCK)) {
                        g_stop = 1;
                    }
                    break;
                }
            } else if (cc.wl_sink) {
                if (gx_wl_sink_dispatch(cc.wl_sink) != 0) {
                    g_stop = 1;
                }
            }
        }

        if (gx_quic_pin_failed(cc.quic)) {
            fprintf(stderr, "[generix-stream] TLS certificate SHA-256 pin mismatch! Aborting.\n");
            break;
        }

        uint64_t now = now_ms();
        if (!cc.ever_connected) {
            if ((now - start_ms) > GX_STREAM_GRACE_MS) {
                fprintf(stderr, "[generix-stream] timed out connecting to %s:%u\n",
                        remote_host, (unsigned)remote_port);
                break;
            }
        } else if (gx_quic_is_closed(cc.quic) || !gx_quic_is_connected(cc.quic)) {
            if (cc.user_closing) break;
            if (cc.disconnected_at_ms == 0) cc.disconnected_at_ms = now;
            if ((now - cc.disconnected_at_ms) > GX_STREAM_GRACE_MS) {
                fprintf(stderr, "[generix-stream] 15s reconnect grace expired; disconnecting.\n");
                break;
            }
            if ((now - cc.last_reconnect_ms) >= 1000ULL) {
                cc.last_reconnect_ms = now;
                gx_quic_client_reconnect(cc.quic);
                gx_quic_step(cc.quic);

        if (cc.gpad_reader && gx_quic_is_connected(cc.quic)) {
            kms_k2b_gamepad_t gp;
            if (gx_gpad_reader_poll(cc.gpad_reader, &gp)) {
                quic_send_gxbr_ctrl(cc.quic, KMS_K2B_INPUT_GAMEPAD, 0, &gp, sizeof(gp));
            }
        }
            }
        }
    }

    if (cc.quic) {
        gx_quic_close(cc.quic, 0);
        gx_quic_destroy(cc.quic);
    }
    if (cc.audio_rx) gx_audio_rx_destroy(cc.audio_rx);
    if (cc.gpad_reader) gx_gpad_reader_destroy(cc.gpad_reader);
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        cli_free_kms_surf(&cc.kms_surfs[i]);
        if (cc.vdecs[i].in_use) gx_video_dec_destroy(cc.vdecs[i].dec);
    }
    if (cc.kms_fd >= 0) close(cc.kms_fd);
    if (cc.wl_sink) gx_wl_sink_destroy(cc.wl_sink);
    free(cc.decode_buf);
    return 0;
}

/* ==========================================================================
 * SSH BOOTSTRAP (Mosh pattern: SSH starts remote --serve --daemonize,
 * prints "GXQUIC <port> <pin>", SSH exits, client connects direct QUIC)
 * ========================================================================== */
static void append_shell_quoted(char *dst, size_t cap, const char *arg) {
    size_t len = strlen(dst);
    if (len + 4u >= cap) return;
    dst[len++] = '\'';
    for (const char *p = arg; *p && len + 5u < cap; p++) {
        if (*p == '\'') {
            memcpy(dst + len, "'\\''", 4);
            len += 4;
        } else {
            dst[len++] = *p;
        }
    }
    dst[len++] = '\'';
    dst[len] = '\0';
}

static const char *codec_flag_name(uint32_t codec_id, bool auto_codec) {
    if (auto_codec) return "--auto";
    switch (codec_id) {
    case GXBR_CODEC_RAW:  return "--raw";
    case GXBR_CODEC_H264: return "--hardware";
    case GXBR_CODEC_HEVC: return "--hevc";
    default:              return "--lz4";
    }
}

/* POSIX /bin/sh bootstrap snippet (contains zero single quotes so it passes
 * cleanly through both POSIX login shells and glish via `ssh host "/bin/sh -c '...' _ ..."`).
 * Resolves `generix-stream` on $PATH first, then falls back to the remote host's
 * active per-user or system LILAC desktop generation (`bin/` or `build/`), and
 * finally the newest installed `gen-*` generation. */
static const char *REMOTE_BIN_RESOLVER_SH =
    "BIN=$(command -v generix-stream 2>/dev/null || true); "
    "if [ -z \"$BIN\" ]; then "
      "U=$(id -u); "
      "for sf in \"/var/lib/lilac/generations/desktop/~users/$U/state.sexp\" "
                 "/var/lib/lilac/generations/desktop/state.sexp; do "
        "[ -r \"$sf\" ] || continue; "
        "L=$(cat \"$sf\"); "
        "case \"$L\" in *:ACTIVE\\ \\\"*\\\"*) "
          "A=${L#*:ACTIVE \\\"}; A=${A%%\\\"*}; D=${sf%/state.sexp}; "
          "for p in \"$D/$A/bin/generix-stream\" \"$D/$A/build/generix-stream\"; do "
            "if [ -x \"$p\" ]; then BIN=\"$p\"; break 2; fi; "
          "done;; "
        "esac; "
      "done; "
    "fi; "
    "if [ -z \"$BIN\" ]; then "
      "U=$(id -u); "
      "for p in "
        "/var/lib/lilac/generations/desktop/~users/\"$U\"/gen-*/bin/generix-stream "
        "/var/lib/lilac/generations/desktop/~users/\"$U\"/gen-*/build/generix-stream "
        "/var/lib/lilac/generations/desktop/gen-*/bin/generix-stream "
        "/var/lib/lilac/generations/desktop/gen-*/build/generix-stream; do "
        "[ -x \"$p\" ] && BIN=\"$p\"; "
      "done; "
    "fi; "
    "[ -n \"$BIN\" ] || { echo \"[generix-stream] generix-stream not found on remote host\" >&2; exit 127; }; "
    "exec \"$BIN\" \"$@\"";

static int run_ssh_bootstrap(const char *host, const char *remote_bin,
                             uint32_t codec_id, bool auto_codec, uint32_t bitrate_kbps,
                             bool enable_audio, bool enable_gamepad,
                             bool generix_mode, bool attach_mode,
                             bool no_xwayland, const char *sink_mode,
                             const char *kms_sock_arg,
                             int cmd_argc, char **cmd_argv) {
    char rcmd[4096];
    char br_flag[48] = {0};
    if (bitrate_kbps > 0) snprintf(br_flag, sizeof(br_flag), " --bitrate %u", bitrate_kbps);
    if (remote_bin && remote_bin[0]) {
        snprintf(rcmd, sizeof(rcmd), "/bin/sh -c 'exec \"$@\"' _ ");
        append_shell_quoted(rcmd, sizeof(rcmd), remote_bin);
    } else {
        snprintf(rcmd, sizeof(rcmd), "/bin/sh -c '%s' _", REMOTE_BIN_RESOLVER_SH);
    }
    size_t cur = strlen(rcmd);
    snprintf(rcmd + cur, sizeof(rcmd) - cur, " --serve --daemonize %s%s%s%s%s%s%s --",
             codec_flag_name(codec_id, auto_codec),
             br_flag,
             enable_audio ? " --audio" : "",
             enable_gamepad ? " --gamepad" : "",
             generix_mode ? " --generix" : "",
             attach_mode ? " --attach" : "",
             no_xwayland ? " --no-xwayland" : "");
    for (int i = 0; i < cmd_argc; i++) {
        size_t l = strlen(rcmd);
        if (l + 2u < sizeof(rcmd)) {
            rcmd[l] = ' ';
            rcmd[l + 1u] = '\0';
        }
        append_shell_quoted(rcmd, sizeof(rcmd), cmd_argv[i]);
    }

    int pfd[2];
    if (pipe(pfd) != 0) return 1;
    pid_t pid = fork();
    if (pid < 0) { close(pfd[0]); close(pfd[1]); return 1; }
    if (pid == 0) {
        close(pfd[0]);
        dup2(pfd[1], 1);
        close(pfd[1]);
        const char *sargs[] = {
            "ssh", "-n", "-o", "BatchMode=yes", "-o", "ConnectTimeout=10",
            host, rcmd, NULL
        };
        execvp("ssh", (char *const *)sargs);
        _exit(127);
    }
    close(pfd[1]);

    char buf[512];
    size_t got = 0;
    while (got + 1u < sizeof(buf)) {
        ssize_t n = read(pfd[0], buf + got, sizeof(buf) - 1u - got);
        if (n <= 0) break;
        got += (size_t)n;
        if (memchr(buf, '\n', got)) break;
    }
    buf[got] = '\0';
    close(pfd[0]);

    int st = 0;
    bool reaped = false;
    for (int i = 0; i < 50; i++) {
        if (waitpid(pid, &st, WNOHANG) == pid) {
            reaped = true;
            break;
        }
        struct timespec ts = { 0, 10000000L }; /* 10ms */
        nanosleep(&ts, NULL);
    }
    if (!reaped) {
        /* Older remote daemons may keep SSH stderr open via child bridges;
         * once GXQUIC is parsed, terminate SSH cleanly so QUIC starts now. */
        kill(pid, SIGTERM);
        waitpid(pid, &st, 0);
    }

    unsigned port = 0;
    char pin[128] = {0};
    const char *line = strstr(buf, "GXQUIC ");
    if (!line || sscanf(line, "GXQUIC %u %64s", &port, pin) != 2 ||
        port == 0 || strlen(pin) != GX_QUIC_CERT_SHA256_HEX_LEN) {
        fprintf(stderr, "[generix-stream] SSH bootstrap failed (output: %s)\n",
                got ? buf : "<empty>");
        return 1;
    }

    /* Strip optional user@ prefix for UDP connect host */
    const char *udp_host = strchr(host, '@');
    udp_host = udp_host ? (udp_host + 1) : host;
    char short_label[64];
    snprintf(short_label, sizeof(short_label), "%.63s", udp_host);
    char *dot = strchr(short_label, '.');
    if (dot) *dot = '\0';

    fprintf(stderr, "[generix-stream] bootstrapped %s:%u, connecting QUIC...\n",
            udp_host, port);
    return run_client(udp_host, (uint16_t)port, pin, short_label, sink_mode, kms_sock_arg,
                      enable_audio, enable_gamepad);
}

static void print_usage(void) {
    fprintf(stderr,
        "Usage:\n"
        "  generix-stream <host>:<cmd> [--lz4|--raw|--hardware|--hevc|--auto] [--audio] [--gamepad] [--sink auto|kms|wayland]\n"
        "  generix-stream <host> [--lz4|--raw|--hardware|--hevc|--auto] [--bitrate <kbps>] [--audio] [--gamepad] -- <cmd> [args...]\n"
        "  generix-stream <host> -g|--generix [--attach] [--lz4|--hardware|--hevc|--auto] [--audio] <app-or-title>\n"
        "  generix-stream --serve [--bind 0.0.0.0] [--port 0] [--daemonize] [--lz4|--raw|--hardware|--hevc|--auto] [--audio] [--generix] -- <cmd...>\n"
        "  generix-stream --connect <host>:<port> --pin <sha256> [--host-label <name>] [--audio] [--gamepad] [--sink auto|kms|wayland] [--kms-socket <path>]\n");
}

int main(int argc, char **argv) {
    signal(SIGINT, on_sig);
    signal(SIGTERM, on_sig);
    signal(SIGPIPE, SIG_IGN);

    bool serve_mode = false;
    bool daemonize = false;
    bool generix_mode = false;
    bool attach_mode = false;
    bool no_xwayland = false;
    bool enable_audio = false;
    bool enable_gamepad = false;
    bool auto_codec = false;
    uint32_t codec_id = GXBR_CODEC_LZ4_RECT;
    uint32_t bitrate_kbps = 0;

    const char *bind_ip = "0.0.0.0";
    uint16_t port_hint = 0;
    const char *connect_arg = NULL;
    const char *pin_arg = NULL;
    const char *host_label = NULL;
    const char *sink_mode = "auto";
    const char *kms_sock_arg = NULL;
    const char *remote_bin = NULL;
    const char *target_host = NULL;

    char *inline_cmd_storage[2] = { NULL, NULL };
    int cmd_argc = 0;
    char **cmd_argv = NULL;

    for (int i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--") == 0) {
            cmd_argc = argc - (i + 1);
            cmd_argv = &argv[i + 1];
            break;
        } else if (strcmp(argv[i], "--serve") == 0) {
            serve_mode = true;
        } else if (strcmp(argv[i], "--daemonize") == 0) {
            daemonize = true;
        } else if (strcmp(argv[i], "--bind") == 0 && i + 1 < argc) {
            bind_ip = argv[++i];
        } else if (strcmp(argv[i], "--port") == 0 && i + 1 < argc) {
            port_hint = (uint16_t)atoi(argv[++i]);
        } else if (strcmp(argv[i], "--connect") == 0 && i + 1 < argc) {
            connect_arg = argv[++i];
        } else if (strcmp(argv[i], "--pin") == 0 && i + 1 < argc) {
            pin_arg = argv[++i];
        } else if (strcmp(argv[i], "--host-label") == 0 && i + 1 < argc) {
            host_label = argv[++i];
        } else if (strcmp(argv[i], "--sink") == 0 && i + 1 < argc) {
            sink_mode = argv[++i];
        } else if (strcmp(argv[i], "--kms-socket") == 0 && i + 1 < argc) {
            kms_sock_arg = argv[++i];
        } else if (strcmp(argv[i], "--remote-bin") == 0 && i + 1 < argc) {
            remote_bin = argv[++i];
        } else if (strcmp(argv[i], "--lz4") == 0) {
            codec_id = GXBR_CODEC_LZ4_RECT;
            auto_codec = false;
        } else if (strcmp(argv[i], "--raw") == 0) {
            codec_id = GXBR_CODEC_RAW;
            auto_codec = false;
        } else if (strcmp(argv[i], "--hardware") == 0 || strcmp(argv[i], "--h264") == 0) {
            codec_id = GXBR_CODEC_H264;
            auto_codec = false;
        } else if (strcmp(argv[i], "--hevc") == 0 || strcmp(argv[i], "--h265") == 0) {
            codec_id = GXBR_CODEC_HEVC;
            auto_codec = false;
        } else if (strcmp(argv[i], "--auto") == 0) {
            codec_id = GXBR_CODEC_LZ4_RECT;
            auto_codec = true;
        } else if (strcmp(argv[i], "--bitrate") == 0 && i + 1 < argc) {
            bitrate_kbps = (uint32_t)atoi(argv[++i]);
        } else if (strcmp(argv[i], "--audio") == 0) {
            enable_audio = true;
        } else if (strcmp(argv[i], "--gamepad") == 0) {
            enable_gamepad = true;
        } else if (strcmp(argv[i], "-g") == 0 || strcmp(argv[i], "--generix") == 0) {
            generix_mode = true;
        } else if (strcmp(argv[i], "--attach") == 0) {
            attach_mode = true;
        } else if (strcmp(argv[i], "--no-xwayland") == 0) {
            no_xwayland = true;
        } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
            print_usage();
            return 0;
        } else if (!target_host && argv[i][0] != '-') {
            target_host = argv[i];
        } else if (cmd_argc == 0 && argv[i][0] != '-') {
            inline_cmd_storage[0] = argv[i];
            cmd_argc = 1;
            cmd_argv = inline_cmd_storage;
        } else {
            fprintf(stderr, "[generix-stream] unknown option: %s\n", argv[i]);
            print_usage();
            return 2;
        }
    }

    if (serve_mode) {
        return run_server(argv[0], bind_ip, port_hint, daemonize, codec_id, auto_codec,
                          bitrate_kbps, enable_audio, enable_gamepad, generix_mode,
                          attach_mode, no_xwayland, cmd_argc, cmd_argv);
    }

    if (connect_arg) {
        if (!pin_arg) {
            fprintf(stderr, "[generix-stream] --connect requires --pin <64-hex-sha256>\n");
            return 2;
        }
        char chost[256];
        const char *colon = strrchr(connect_arg, ':');
        if (!colon) {
            fprintf(stderr, "[generix-stream] --connect expects <host>:<port>\n");
            return 2;
        }
        size_t hlen = (size_t)(colon - connect_arg);
        if (hlen >= sizeof(chost)) hlen = sizeof(chost) - 1u;
        memcpy(chost, connect_arg, hlen);
        chost[hlen] = '\0';
        uint16_t cport = (uint16_t)atoi(colon + 1);
        return run_client(chost, cport, pin_arg, host_label, sink_mode, kms_sock_arg,
                          enable_audio, enable_gamepad);
    }

    if (target_host) {
        /* Support <host>:<cmd> shorthand */
        char host_copy[256];
        const char *colon = strchr(target_host, ':');
        if (colon && cmd_argc == 0) {
            size_t hlen = (size_t)(colon - target_host);
            if (hlen >= sizeof(host_copy)) hlen = sizeof(host_copy) - 1u;
            memcpy(host_copy, target_host, hlen);
            host_copy[hlen] = '\0';
            inline_cmd_storage[0] = (char *)(colon + 1);
            cmd_argc = 1;
            cmd_argv = inline_cmd_storage;
            target_host = host_copy;
        }
        if (cmd_argc <= 0) {
            fprintf(stderr, "[generix-stream] missing remote command or Generix app name\n");
            print_usage();
            return 2;
        }
        return run_ssh_bootstrap(target_host, remote_bin, codec_id, auto_codec, bitrate_kbps,
                                 enable_audio, enable_gamepad, generix_mode,
                                 attach_mode, no_xwayland, sink_mode, kms_sock_arg,
                                 cmd_argc, cmd_argv);
    }

    print_usage();
    return 2;
}
