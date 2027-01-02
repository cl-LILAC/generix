/*
 * c/hal_kms_bridge_proto.h — Wayland-agnostic IPC wire protocol between
 * build/libhal_kms.so (Tier 0 bare-metal KMS compositor) and an out-of-process
 * rootless compatibility bridge (build/generix-wl-bridge on Linux, or a future
 * virtio-gpu / vsock VM bridge on a bare-metal LILAC kernel).
 *
 * Transport: AF_UNIX SOCK_SEQPACKET + optional single SCM_RIGHTS fd (Linux
 * DMA-BUF for zero-copy GPU textures, or memfd for zero-socket-copy SHM).
 *
 * ZERO Wayland / ZERO wlroots headers: pure POSIX C11.
 */

#ifndef GENERIX_HAL_KMS_BRIDGE_PROTO_H
#define GENERIX_HAL_KMS_BRIDGE_PROTO_H

#include <errno.h>
#include <stdbool.h>
#include <stdint.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <unistd.h>

#define KMS_BRIDGE_MAGIC       0x52425847u /* "GXBR" */
#define KMS_BRIDGE_PROTO_VER   1u
#define KMS_BRIDGE_PROTO_VER_2 2u
#define KMS_BRIDGE_MAX_CLIP    65000u
#define KMS_BRIDGE_MAX_FDS     4

/* Peer kinds for KMS_B2K_HELLO_V2 */
#define GXBR_PEER_LOCAL_WL_BRIDGE 0u
#define GXBR_PEER_REMOTE_STREAM   1u
#define GXBR_PEER_NATIVE_GENERIX  2u

/* Capability flags for KMS_B2K_HELLO_V2 */
#define GXBR_CAP_CODEC_LZ4        (1u << 0)
#define GXBR_CAP_CODEC_H264       (1u << 1)
#define GXBR_CAP_CODEC_HEVC       (1u << 2)
#define GXBR_CAP_CODEC_AV1        (1u << 3)
#define GXBR_CAP_AUDIO_OPUS       (1u << 4)
#define GXBR_CAP_POINTER_REL      (1u << 5)
#define GXBR_CAP_GAMEPAD          (1u << 6)
#define GXBR_CAP_HANDOFF          (1u << 7)

/* Frame codecs for KMS_B2K_SURFACE_COMMIT_CODEC */
#define GXBR_CODEC_RAW            0u
#define GXBR_CODEC_LZ4_RECT       1u
#define GXBR_CODEC_H264           2u
#define GXBR_CODEC_HEVC           3u
#define GXBR_CODEC_AV1            4u

enum kms_bridge_msg_kind {
    /* Bridge -> KMS compositor */
    KMS_B2K_HELLO                 = 1,
    KMS_B2K_SURFACE_MAP           = 2,
    KMS_B2K_SURFACE_META          = 3,
    KMS_B2K_SURFACE_COMMIT_DMABUF = 4, /* carries 1 SCM_RIGHTS DMA-BUF fd */
    KMS_B2K_SURFACE_COMMIT_SHM    = 5, /* carries optional 1 SCM_RIGHTS memfd */
    KMS_B2K_SURFACE_UNMAP         = 6,
    KMS_B2K_SURFACE_REQUEST       = 7,
    KMS_B2K_CLIPBOARD_TEXT        = 8,
    KMS_B2K_POPUP_MAP             = 9,
    KMS_B2K_POPUP_UNMAP           = 10,
    KMS_B2K_CURSOR_SHAPE          = 11,
    KMS_B2K_CLIPBOARD_DATA        = 12, /* carries 1 SCM_RIGHTS memfd */
    /* GXBR v2 extensions (networked streaming & reserved M2/M3 slots) */
    KMS_B2K_HELLO_V2              = 13,
    KMS_B2K_SURFACE_COMMIT_CODEC  = 14, /* coded/compressed frame header */
    KMS_B2K_AUDIO_OPUS            = 15, /* reserved: Opus audio packet (M2) */
    KMS_B2K_POINTER_LOCK          = 16, /* reserved: pointer lock hint (M2) */
    KMS_B2K_SURFACE_HANDOFF       = 17, /* reserved: live window handoff (M3) */

    /* KMS compositor -> Bridge */
    KMS_K2B_SURFACE_CONFIGURE     = 101,
    KMS_K2B_SURFACE_FOCUS         = 102,
    KMS_K2B_SURFACE_CLOSE         = 103,
    KMS_K2B_SURFACE_NAV_TAP       = 104,
    KMS_K2B_INPUT_KEY             = 105,
    KMS_K2B_INPUT_POINTER_MOTION  = 106,
    KMS_K2B_INPUT_POINTER_BUTTON  = 107,
    KMS_K2B_INPUT_POINTER_AXIS    = 108,
    KMS_K2B_CLIPBOARD_TEXT        = 109,
    KMS_K2B_OUTPUT_INFO           = 110,
    KMS_K2B_XKB_CONFIG            = 111,
    KMS_K2B_XWAYLAND_SCALE        = 112,
    KMS_K2B_CLIPBOARD_DATA        = 113, /* carries 1 SCM_RIGHTS memfd */
    /* GXBR v2 extensions */
    KMS_K2B_FRAME_ACK             = 114, /* credit-based frame pacing */
    KMS_K2B_INPUT_POINTER_REL     = 115, /* reserved: relative pointer deltas (M2) */
    KMS_K2B_INPUT_GAMEPAD         = 116, /* reserved: gamepad state (M2) */
    KMS_K2B_SURFACE_POSITION      = 117  /* authoritative logical desktop (x, y) & z-order */
};

/* SHM pixel formats for KMS_B2K_SURFACE_COMMIT_SHM */
#define KMS_BRIDGE_SHM_ARGB8888 0u /* Premultiplied B,G,R,A bytes */
#define KMS_BRIDGE_SHM_XRGB8888 1u /* Opaque B,G,R,X bytes (alpha forced to 255) */

typedef struct kms_bridge_hdr {
    uint32_t magic;
    uint16_t version;
    uint16_t kind;
    uint32_t bridge_id;
    uint32_t payload_len;
} kms_bridge_hdr_t;

typedef struct kms_b2k_hello {
    char wayland_display[64];
    char xwayland_display[64];
} kms_b2k_hello_t;

typedef struct kms_b2k_surface_map {
    uint32_t parent_bridge_id;
    uint32_t kind;         /* HAL_SURFACE_TOPLEVEL / POPUP */
    uint32_t init_w;
    uint32_t init_h;
    uint32_t flags;        /* bit 0=transient, bit 1=CSD, bit 2=deco-valid */
    char     app_id[128];
    char     title[256];
} kms_b2k_surface_map_t;

typedef struct kms_b2k_surface_meta {
    uint32_t flags;        /* bit 1=CSD, bit 2=deco-valid */
    uint32_t urgent;
    char     app_id[128];
    char     title[256];
} kms_b2k_surface_meta_t;

typedef struct kms_b2k_commit_dmabuf {
    uint32_t width;
    uint32_t height;
    uint32_t drm_format;
    uint32_t stride;
    uint32_t offset;
    uint32_t pad;
    uint64_t modifier;
    int32_t  damage_x;
    int32_t  damage_y;
    uint32_t damage_w;
    uint32_t damage_h;
    /* Extended fields (checked via payload_len for backward compatibility) */
    uint32_t logical_w;
    uint32_t logical_h;
    uint32_t n_planes;
    uint32_t strides[KMS_BRIDGE_MAX_FDS];
    uint32_t offsets[KMS_BRIDGE_MAX_FDS];
} kms_b2k_commit_dmabuf_t;

typedef struct kms_b2k_commit_shm {
    uint32_t width;
    uint32_t height;
    uint32_t stride;
    uint32_t format;       /* KMS_BRIDGE_SHM_ARGB8888 / XRGB8888 */
    uint32_t shm_size;
    uint32_t has_fd;       /* 1 if a fresh memfd is attached via SCM_RIGHTS */
    int32_t  damage_x;
    int32_t  damage_y;
    uint32_t damage_w;
    uint32_t damage_h;
    /* Extended fields (checked via payload_len for backward compatibility) */
    uint32_t logical_w;
    uint32_t logical_h;
} kms_b2k_commit_shm_t;

typedef struct kms_b2k_surface_request {
    uint32_t request_kind; /* HAL_REQ_* */
    uint32_t edges;
} kms_b2k_surface_request_t;

typedef struct kms_k2b_configure {
    uint32_t width;
    uint32_t height;
    uint32_t state_flags;
} kms_k2b_configure_t;

typedef struct kms_k2b_nav_tap {
    uint32_t keysym;
} kms_k2b_nav_tap_t;

typedef struct kms_k2b_input_key {
    uint32_t keycode;
    uint32_t keysym;
    uint32_t modifiers;
    uint32_t state;
} kms_k2b_input_key_t;

typedef struct kms_k2b_pointer_motion {
    float sx;
    float sy;
} kms_k2b_pointer_motion_t;

typedef struct kms_k2b_pointer_button {
    uint32_t button;
    uint32_t state;
    uint32_t modifiers;
} kms_k2b_pointer_button_t;

/* Flags packed into kms_k2b_pointer_axis_t.source (low byte = wl_pointer_axis_source) */
#define KMS_AXIS_SOURCE_MASK 0xFFu
#define KMS_AXIS_FLAG_V120   (1u << 8)  /* discrete carries raw value120, not whole detents */
#define KMS_AXIS_FLAG_STOP_V (1u << 9)  /* emit vertical axis_stop (delta = 0.0) */
#define KMS_AXIS_FLAG_STOP_H (1u << 10) /* emit horizontal axis_stop (delta = 0.0) */

typedef struct kms_k2b_pointer_axis {
    uint32_t source;
    int32_t  discrete;
    float    dx;
    float    dy;
} kms_k2b_pointer_axis_t;

typedef struct kms_k2b_output_info {
    uint32_t width;
    uint32_t height;
    uint32_t refresh_mhz;
    float    scale;
} kms_k2b_output_info_t;

typedef struct kms_b2k_popup_map {
    uint32_t parent_bridge_id;
    int32_t  rel_x;
    int32_t  rel_y;
    uint32_t width;
    uint32_t height;
} kms_b2k_popup_map_t;

typedef struct kms_b2k_cursor_shape {
    uint32_t shape; /* HAL_CURSOR_* */
} kms_b2k_cursor_shape_t;

typedef struct kms_bridge_clip_data {
    uint32_t data_len;
    char     mime_type[128];
} kms_bridge_clip_data_t;

typedef struct kms_k2b_xkb_config {
    char    layout[64];
    char    variant[64];
    char    options[128];
    int32_t repeat_rate_hz;
    int32_t repeat_delay_ms;
} kms_k2b_xkb_config_t;

typedef struct kms_k2b_xwayland_scale {
    uint32_t native_p;
} kms_k2b_xwayland_scale_t;

/* GXBR v2 payloads */
typedef struct kms_b2k_hello_v2 {
    uint32_t peer_kind;          /* GXBR_PEER_* */
    uint32_t capabilities;       /* GXBR_CAP_* bitmask */
    char     host_label[64];     /* e.g. "z13-lilac" (empty for local) */
    char     wayland_display[64];
    char     xwayland_display[64];
} kms_b2k_hello_v2_t;

typedef struct kms_b2k_commit_codec {
    uint32_t width;
    uint32_t height;
    uint32_t stride;
    uint32_t pixel_format;       /* KMS_BRIDGE_SHM_ARGB8888 / XRGB8888 */
    uint32_t codec_id;           /* GXBR_CODEC_* */
    uint32_t flags;              /* bit 0 = keyframe / full frame */
    uint64_t frame_seq;
    int32_t  damage_x;
    int32_t  damage_y;
    uint32_t damage_w;
    uint32_t damage_h;
    uint32_t raw_len;
    uint32_t payload_len;
} kms_b2k_commit_codec_t;

typedef struct kms_b2k_audio_opus {
    uint32_t sample_rate;
    uint16_t channels;
    uint16_t frame_samples;
    uint64_t seq;
    uint32_t payload_len;
    uint32_t reserved;
} kms_b2k_audio_opus_t;

typedef struct kms_b2k_pointer_lock {
    uint32_t locked_p;
    uint32_t reserved;
} kms_b2k_pointer_lock_t;

typedef struct kms_b2k_surface_handoff {
    uint64_t handoff_token;
    uint32_t flags;
    uint32_t reserved;
    char     target_host[64];
} kms_b2k_surface_handoff_t;

typedef struct kms_k2b_frame_ack {
    uint64_t frame_seq;
    uint32_t credits;
    uint32_t decode_us;
} kms_k2b_frame_ack_t;

typedef struct kms_k2b_pointer_rel {
    float dx;
    float dy;
    float unaccel_dx;
    float unaccel_dy;
} kms_k2b_pointer_rel_t;

typedef struct kms_k2b_gamepad {
    uint32_t pad_id;
    uint32_t buttons;
    int16_t  axes[6];
} kms_k2b_gamepad_t;

typedef struct kms_k2b_surface_pos {
    int32_t  x;
    int32_t  y;
    uint32_t z_order;
} kms_k2b_surface_pos_t;

/* Inline SEQPACKET send/recv with optional SCM_RIGHTS fds (0..KMS_BRIDGE_MAX_FDS) */
static inline int kms_bridge_send_msg_fds(int fd, uint16_t kind, uint32_t bridge_id,
                                          const void *payload, uint32_t payload_len,
                                          const int *pass_fds, int nfds) {
    if (fd < 0) return -1;
    if (nfds < 0 || nfds > KMS_BRIDGE_MAX_FDS) return -1;
    kms_bridge_hdr_t hdr;
    hdr.magic = KMS_BRIDGE_MAGIC;
    hdr.version = KMS_BRIDGE_PROTO_VER;
    hdr.kind = kind;
    hdr.bridge_id = bridge_id;
    hdr.payload_len = payload_len;

    struct iovec iov[2];
    iov[0].iov_base = &hdr;
    iov[0].iov_len = sizeof(hdr);
    size_t iovlen = 1;
    if (payload && payload_len > 0) {
        iov[1].iov_base = (void *)payload;
        iov[1].iov_len = payload_len;
        iovlen = 2;
    }

    struct msghdr msg;
    memset(&msg, 0, sizeof(msg));
    msg.msg_iov = iov;
    msg.msg_iovlen = iovlen;

    union {
        char buf[CMSG_SPACE(sizeof(int) * KMS_BRIDGE_MAX_FDS)];
        struct cmsghdr align;
    } cmsg_u;
    if (pass_fds && nfds > 0) {
        size_t fd_bytes = (size_t)nfds * sizeof(int);
        memset(&cmsg_u, 0, sizeof(cmsg_u));
        msg.msg_control = cmsg_u.buf;
        msg.msg_controllen = CMSG_SPACE(fd_bytes);
        struct cmsghdr *cm = CMSG_FIRSTHDR(&msg);
        cm->cmsg_level = SOL_SOCKET;
        cm->cmsg_type = SCM_RIGHTS;
        cm->cmsg_len = CMSG_LEN(fd_bytes);
        memcpy(CMSG_DATA(cm), pass_fds, fd_bytes);
    }

    ssize_t n;
    do {
        n = sendmsg(fd, &msg, MSG_NOSIGNAL);
    } while (n < 0 && errno == EINTR);
    return (n >= (ssize_t)sizeof(hdr)) ? 0 : -1;
}

static inline int kms_bridge_send_msg(int fd, uint16_t kind, uint32_t bridge_id,
                                      const void *payload, uint32_t payload_len,
                                      int pass_fd) {
    if (pass_fd >= 0) {
        return kms_bridge_send_msg_fds(fd, kind, bridge_id, payload, payload_len, &pass_fd, 1);
    }
    return kms_bridge_send_msg_fds(fd, kind, bridge_id, payload, payload_len, NULL, 0);
}

/* Returns: 1 on complete message, 0 on clean EOF, -1 on EAGAIN/error (check errno). */
static inline int kms_bridge_recv_msg_fds(int fd, kms_bridge_hdr_t *out_hdr,
                                          void *payload_buf, uint32_t payload_cap,
                                          int *out_fds, int max_fds, int *out_nfds) {
    if (out_nfds) *out_nfds = 0;
    if (out_fds) {
        for (int i = 0; i < max_fds; i++) out_fds[i] = -1;
    }
    if (fd < 0 || !out_hdr) return -1;

    struct iovec iov[2];
    iov[0].iov_base = out_hdr;
    iov[0].iov_len = sizeof(*out_hdr);
    size_t iovlen = 1;
    if (payload_buf && payload_cap > 0) {
        iov[1].iov_base = payload_buf;
        iov[1].iov_len = payload_cap;
        iovlen = 2;
    }

    union {
        char buf[CMSG_SPACE(sizeof(int) * (KMS_BRIDGE_MAX_FDS + 2))];
        struct cmsghdr align;
    } cmsg_u;
    memset(&cmsg_u, 0, sizeof(cmsg_u));

    struct msghdr msg;
    memset(&msg, 0, sizeof(msg));
    msg.msg_iov = iov;
    msg.msg_iovlen = iovlen;
    msg.msg_control = cmsg_u.buf;
    msg.msg_controllen = sizeof(cmsg_u.buf);

    ssize_t n;
    do {
        n = recvmsg(fd, &msg, MSG_CMSG_CLOEXEC);
    } while (n < 0 && errno == EINTR);
    if (n == 0) return 0;
    if (n < 0) return -1;

    int got_fds[KMS_BRIDGE_MAX_FDS + 2];
    int ngot = 0;
    for (struct cmsghdr *cm = CMSG_FIRSTHDR(&msg); cm; cm = CMSG_NXTHDR(&msg, cm)) {
        if (cm->cmsg_level == SOL_SOCKET && cm->cmsg_type == SCM_RIGHTS &&
            cm->cmsg_len >= CMSG_LEN(sizeof(int))) {
            size_t data_len = cm->cmsg_len - CMSG_LEN(0);
            int count = (int)(data_len / sizeof(int));
            const int *src = (const int *)CMSG_DATA(cm);
            for (int i = 0; i < count; i++) {
                int rfd = src[i];
                if (ngot < KMS_BRIDGE_MAX_FDS + 2) {
                    got_fds[ngot++] = rfd;
                } else if (rfd >= 0) {
                    close(rfd);
                }
            }
        }
    }

    if (n < (ssize_t)sizeof(*out_hdr) ||
        out_hdr->magic != KMS_BRIDGE_MAGIC ||
        out_hdr->version < KMS_BRIDGE_PROTO_VER ||
        out_hdr->version > KMS_BRIDGE_PROTO_VER_2) {
        for (int i = 0; i < ngot; i++) {
            if (got_fds[i] >= 0) close(got_fds[i]);
        }
        errno = EPROTO;
        return -1;
    }

    int keep = (out_fds && max_fds > 0) ? (ngot < max_fds ? ngot : max_fds) : 0;
    for (int i = 0; i < keep; i++) out_fds[i] = got_fds[i];
    for (int i = keep; i < ngot; i++) {
        if (got_fds[i] >= 0) close(got_fds[i]);
    }
    if (out_nfds) *out_nfds = keep;
    return 1;
}

static inline int kms_bridge_recv_msg(int fd, kms_bridge_hdr_t *out_hdr,
                                      void *payload_buf, uint32_t payload_cap,
                                      int *out_fd) {
    int fds[1] = { -1 };
    int nfds = 0;
    int rc = kms_bridge_recv_msg_fds(fd, out_hdr, payload_buf, payload_cap,
                                     out_fd ? fds : NULL, out_fd ? 1 : 0, &nfds);
    if (out_fd) *out_fd = (nfds > 0) ? fds[0] : -1;
    return rc;
}

#endif /* GENERIX_HAL_KMS_BRIDGE_PROTO_H */
