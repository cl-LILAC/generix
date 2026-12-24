/*
 * c/gxbr_client.c — Zero-allocation C11 GXBR v2 client shim for SBCL CFFI.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "gxbr_client.h"
#include "hal_kms_bridge_proto.h"

#include <errno.h>
#include <fcntl.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <unistd.h>

struct gxbr_client {
    int      fd;
    bool     alive;
    int      shm_fd;
    uint8_t *shm_map;
    size_t   shm_cap;
    bool     fd_sent;
    uint32_t last_w;
    uint32_t last_h;
};

static void free_shm(gxbr_client_t *c) {
    if (c->shm_map && c->shm_cap > 0) {
        munmap(c->shm_map, c->shm_cap);
        c->shm_map = NULL;
        c->shm_cap = 0;
    }
    if (c->shm_fd >= 0) {
        close(c->shm_fd);
        c->shm_fd = -1;
    }
    c->fd_sent = false;
}

static bool ensure_shm(gxbr_client_t *c, size_t need) {
    if (c->shm_fd >= 0 && c->shm_map && c->shm_cap >= need) {
        return true;
    }
    free_shm(c);
    size_t cap = (need + 4095u) & ~(size_t)4095u;
    int fd = memfd_create("gx-native-stream-shm", MFD_CLOEXEC);
    if (fd < 0) return false;
    if (ftruncate(fd, (off_t)cap) != 0) { close(fd); return false; }
    void *m = mmap(NULL, cap, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (m == MAP_FAILED) { close(fd); return false; }
    c->shm_fd = fd;
    c->shm_map = (uint8_t *)m;
    c->shm_cap = cap;
    c->fd_sent = false;
    return true;
}

gxbr_client_t *gxbr_client_connect(const char *sock_path, const char *host_label) {
    if (!sock_path || !sock_path[0]) return NULL;
    int fd = socket(AF_UNIX, SOCK_SEQPACKET | SOCK_CLOEXEC, 0);
    if (fd < 0) return NULL;

    struct sockaddr_un addr;
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    snprintf(addr.sun_path, sizeof(addr.sun_path), "%.107s", sock_path);
    if (connect(fd, (struct sockaddr *)&addr, sizeof(addr)) != 0) {
        close(fd);
        return NULL;
    }
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl >= 0) fcntl(fd, F_SETFL, fl | O_NONBLOCK);

    gxbr_client_t *c = (gxbr_client_t *)calloc(1, sizeof(*c));
    if (!c) { close(fd); return NULL; }
    c->fd = fd;
    c->alive = true;
    c->shm_fd = -1;

    kms_b2k_hello_v2_t h;
    memset(&h, 0, sizeof(h));
    h.peer_kind = GXBR_PEER_NATIVE_GENERIX;
    h.capabilities = GXBR_CAP_CODEC_LZ4 | GXBR_CAP_HANDOFF;
    if (host_label && host_label[0]) {
        snprintf(h.host_label, sizeof(h.host_label), "%.63s", host_label);
    }
    kms_bridge_send_msg(c->fd, KMS_B2K_HELLO_V2, 0, &h, sizeof(h), -1);
    return c;
}

void gxbr_client_destroy(gxbr_client_t *c) {
    if (!c) return;
    free_shm(c);
    if (c->fd >= 0) {
        close(c->fd);
        c->fd = -1;
    }
    c->alive = false;
    free(c);
}

int gxbr_client_is_alive(const gxbr_client_t *c) {
    return (c && c->alive && c->fd >= 0) ? 1 : 0;
}

int gxbr_client_surface_map(gxbr_client_t *c, uint32_t bridge_id,
                            const char *app_id, const char *title,
                            uint32_t init_w, uint32_t init_h) {
    if (!c || !c->alive) return -1;
    kms_b2k_surface_map_t m;
    memset(&m, 0, sizeof(m));
    m.kind = 1u; /* HAL_SURFACE_TOPLEVEL */
    m.init_w = init_w;
    m.init_h = init_h;
    if (app_id) snprintf(m.app_id, sizeof(m.app_id), "%.127s", app_id);
    if (title)  snprintf(m.title,  sizeof(m.title),  "%.255s", title);
    return kms_bridge_send_msg(c->fd, KMS_B2K_SURFACE_MAP, bridge_id, &m, sizeof(m), -1);
}

int gxbr_client_surface_meta(gxbr_client_t *c, uint32_t bridge_id,
                             const char *app_id, const char *title) {
    if (!c || !c->alive) return -1;
    kms_b2k_surface_meta_t m;
    memset(&m, 0, sizeof(m));
    if (app_id) snprintf(m.app_id, sizeof(m.app_id), "%.127s", app_id);
    if (title)  snprintf(m.title,  sizeof(m.title),  "%.255s", title);
    return kms_bridge_send_msg(c->fd, KMS_B2K_SURFACE_META, bridge_id, &m, sizeof(m), -1);
}

int gxbr_client_surface_unmap(gxbr_client_t *c, uint32_t bridge_id) {
    if (!c || !c->alive) return -1;
    return kms_bridge_send_msg(c->fd, KMS_B2K_SURFACE_UNMAP, bridge_id, NULL, 0, -1);
}

int gxbr_client_commit_bgra(gxbr_client_t *c, uint32_t bridge_id,
                            uint32_t width, uint32_t height, uint32_t src_stride,
                            int32_t dmg_x, int32_t dmg_y,
                            uint32_t dmg_w, uint32_t dmg_h,
                            const uint8_t *src_pixels) {
    if (!c || !c->alive || !src_pixels || width == 0 || height == 0) return -1;
    uint32_t dst_stride = width * 4u;
    size_t need = (size_t)dst_stride * (size_t)height;
    if (src_stride < dst_stride) return -1;
    if (!ensure_shm(c, need)) return -1;

    bool resized = (c->last_w != width || c->last_h != height || !c->fd_sent);
    int32_t x0 = resized ? 0 : (dmg_x < 0 ? 0 : dmg_x);
    int32_t y0 = resized ? 0 : (dmg_y < 0 ? 0 : dmg_y);
    uint32_t rw = resized ? width : (dmg_w ? dmg_w : width);
    uint32_t rh = resized ? height : (dmg_h ? dmg_h : height);
    if ((uint32_t)x0 + rw > width)  rw = width - (uint32_t)x0;
    if ((uint32_t)y0 + rh > height) rh = height - (uint32_t)y0;

    for (uint32_t row = 0; row < rh; row++) {
        size_t yy = (size_t)(y0 + (int32_t)row);
        memcpy(c->shm_map + yy * dst_stride + (size_t)x0 * 4u,
               src_pixels + yy * src_stride + (size_t)x0 * 4u,
               (size_t)rw * 4u);
    }

    kms_b2k_commit_shm_t cm;
    memset(&cm, 0, sizeof(cm));
    cm.width = width;
    cm.height = height;
    cm.stride = dst_stride;
    cm.format = KMS_BRIDGE_SHM_XRGB8888;
    cm.shm_size = (uint32_t)c->shm_cap;
    cm.has_fd = c->fd_sent ? 0u : 1u;
    cm.damage_x = x0;
    cm.damage_y = y0;
    cm.damage_w = rw;
    cm.damage_h = rh;

    int rc = kms_bridge_send_msg(c->fd, KMS_B2K_SURFACE_COMMIT_SHM, bridge_id,
                                 &cm, sizeof(cm), c->fd_sent ? -1 : c->shm_fd);
    if (rc == 0) {
        c->fd_sent = true;
        c->last_w = width;
        c->last_h = height;
    } else if (errno == EPIPE || errno == ECONNRESET) {
        c->alive = false;
    }
    return rc;
}

int gxbr_client_poll_event(gxbr_client_t *c, gxbr_client_event_t *out_ev) {
    if (!c || !c->alive || !out_ev) return -1;
    uint8_t buf[4096];
    kms_bridge_hdr_t hdr;
    int rfd = -1;
    int rc = kms_bridge_recv_msg(c->fd, &hdr, buf, sizeof(buf), &rfd);
    if (rfd >= 0) close(rfd);
    if (rc == 0) {
        c->alive = false;
        memset(out_ev, 0, sizeof(*out_ev));
        out_ev->kind = 0xFFFFFFFFu;
        return -1;
    }
    if (rc < 0) {
        if (errno == EAGAIN || errno == EWOULDBLOCK) return 0;
        c->alive = false;
        memset(out_ev, 0, sizeof(*out_ev));
        out_ev->kind = 0xFFFFFFFFu;
        return -1;
    }

    memset(out_ev, 0, sizeof(*out_ev));
    out_ev->kind = hdr.kind;
    out_ev->bridge_id = hdr.bridge_id;

    switch (hdr.kind) {
    case KMS_K2B_SURFACE_CONFIGURE:
        if (hdr.payload_len >= sizeof(kms_k2b_configure_t)) {
            const kms_k2b_configure_t *cfg = (const kms_k2b_configure_t *)buf;
            out_ev->u0 = cfg->width;
            out_ev->u1 = cfg->height;
            out_ev->u2 = cfg->state_flags;
        }
        break;
    case KMS_K2B_INPUT_KEY:
        if (hdr.payload_len >= sizeof(kms_k2b_input_key_t)) {
            const kms_k2b_input_key_t *k = (const kms_k2b_input_key_t *)buf;
            out_ev->u0 = k->keycode;
            out_ev->u1 = k->keysym;
            out_ev->u2 = k->modifiers;
            out_ev->u3 = k->state;
        }
        break;
    case KMS_K2B_INPUT_POINTER_MOTION:
        if (hdr.payload_len >= sizeof(kms_k2b_pointer_motion_t)) {
            const kms_k2b_pointer_motion_t *pm = (const kms_k2b_pointer_motion_t *)buf;
            out_ev->f0 = pm->sx;
            out_ev->f1 = pm->sy;
        }
        break;
    case KMS_K2B_INPUT_POINTER_BUTTON:
        if (hdr.payload_len >= sizeof(kms_k2b_pointer_button_t)) {
            const kms_k2b_pointer_button_t *pb = (const kms_k2b_pointer_button_t *)buf;
            out_ev->u0 = pb->button;
            out_ev->u1 = pb->state;
            out_ev->u2 = pb->modifiers;
        }
        break;
    case KMS_K2B_INPUT_POINTER_AXIS:
        if (hdr.payload_len >= sizeof(kms_k2b_pointer_axis_t)) {
            const kms_k2b_pointer_axis_t *pa = (const kms_k2b_pointer_axis_t *)buf;
            out_ev->u0 = pa->source;
            memcpy(&out_ev->u1, &pa->discrete, sizeof(int32_t));
            out_ev->f0 = pa->dx;
            out_ev->f1 = pa->dy;
        }
        break;
    case KMS_K2B_OUTPUT_INFO:
        if (hdr.payload_len >= sizeof(kms_k2b_output_info_t)) {
            const kms_k2b_output_info_t *oi = (const kms_k2b_output_info_t *)buf;
            out_ev->u0 = oi->width;
            out_ev->u1 = oi->height;
            out_ev->u3 = oi->refresh_mhz;
            out_ev->f0 = oi->scale;
        }
        break;
    case KMS_K2B_INPUT_POINTER_REL:
        if (hdr.payload_len >= sizeof(kms_k2b_pointer_rel_t)) {
            const kms_k2b_pointer_rel_t *pr = (const kms_k2b_pointer_rel_t *)buf;
            out_ev->f0 = pr->dx;
            out_ev->f1 = pr->dy;
        }
        break;
    case KMS_K2B_INPUT_GAMEPAD:
        if (hdr.payload_len >= sizeof(kms_k2b_gamepad_t)) {
            const kms_k2b_gamepad_t *gp = (const kms_k2b_gamepad_t *)buf;
            out_ev->u0 = gp->pad_id;
            out_ev->u1 = gp->buttons;
            out_ev->u2 = ((uint32_t)(uint16_t)gp->axes[0]) |
                         (((uint32_t)(uint16_t)gp->axes[1]) << 16);
            out_ev->u3 = ((uint32_t)(uint16_t)gp->axes[2]) |
                         (((uint32_t)(uint16_t)gp->axes[3]) << 16);
        }
        break;
    default:
        break;
    }
    return 1;
}
