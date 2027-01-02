/*
 * c/hal_kms_bridge.c — Multi-peer out-of-process foreign-surface bridge server
 * for build/libhal_kms.so (Phase C + GXBR v2 remote streaming).
 *
 * ZERO Wayland / ZERO wlroots dependencies: pure POSIX AF_UNIX SOCK_SEQPACKET
 * + SCM_RIGHTS (DMA-BUF / memfd) IPC server. Supports up to KMS_MAX_BRIDGE_PEERS
 * simultaneous peers (e.g., local generix-wl-bridge + N remote generix-stream
 * peers). If any peer crashes or is killed, only that peer's surfaces are
 * cleanly unmapped while the Generix desktop and sibling peers stay untouched.
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "hal_kms_priv.h"
#include "hal_kms_bridge_proto.h"

#include <errno.h>
#include <fcntl.h>
#include <linux/input-event-codes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <unistd.h>
#include <xkbcommon/xkbcommon-keysyms.h>

#define KMS_MOD_ALT  (1u << 3)
#define KMS_MOD_LOGO (1u << 6)

static _Atomic uint32_t g_bridge_seq = 0;

static void set_nonblock_cloexec(int fd) {
    int fl = fcntl(fd, F_GETFL, 0);
    if (fl >= 0) fcntl(fd, F_SETFL, fl | O_NONBLOCK);
    int fdfl = fcntl(fd, F_GETFD, 0);
    if (fdfl >= 0) fcntl(fd, F_SETFD, fdfl | FD_CLOEXEC);
}

static struct kms_foreign_surface *find_by_peer_bridge_id_locked(hal_ctx_t *ctx,
                                                                 int peer_idx,
                                                                 uint32_t bridge_id) {
    if (!ctx->foreign_surfaces || bridge_id == 0 || peer_idx < 0) return NULL;
    for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
        struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
        if (fs->in_use && !fs->pending_destroy &&
            fs->peer_idx == peer_idx && fs->bridge_id == bridge_id) {
            return fs;
        }
    }
    return NULL;
}

static struct kms_foreign_surface *find_by_handle_locked(hal_ctx_t *ctx, hal_handle_t h) {
    if (!ctx->foreign_surfaces || h == HAL_HANDLE_NULL) return NULL;
    uint32_t idx = kms_handle_index(h);
    if (idx >= KMS_MAX_FOREIGN_SURFACES) return NULL;
    struct kms_foreign_surface *fs = &ctx->foreign_surfaces[idx];
    if (!fs->in_use || fs->pending_destroy || fs->gen != kms_handle_gen(h)) return NULL;
    return fs;
}

static int peer_fd_locked(const hal_ctx_t *ctx, int peer_idx) {
    if (!ctx || peer_idx < 0 || (uint32_t)peer_idx >= KMS_MAX_BRIDGE_PEERS) return -1;
    if (!ctx->bridge_peers[peer_idx].active) return -1;
    return ctx->bridge_peers[peer_idx].fd;
}

static void close_fd_list(int *fds, int nfds) {
    if (!fds) return;
    for (int i = 0; i < nfds; i++) {
        if (fds[i] >= 0) {
            close(fds[i]);
            fds[i] = -1;
        }
    }
}

static void release_surface_cpu_resources_locked(struct kms_foreign_surface *fs) {
    for (int p = 0; p < 4; p++) {
        if (fs->pending_dmabuf_fds[p] >= 0) {
            close(fs->pending_dmabuf_fds[p]);
            fs->pending_dmabuf_fds[p] = -1;
        }
    }
    fs->pending_dmabuf_n_planes = 0;
    if (fs->shm_map && fs->shm_size > 0) {
        munmap(fs->shm_map, fs->shm_size);
        fs->shm_map = NULL;
        fs->shm_size = 0;
    }
    if (fs->shm_fd >= 0) {
        close(fs->shm_fd);
        fs->shm_fd = -1;
    }
}

static void format_title_with_host(char *out, size_t cap,
                                   const char *host_label,
                                   const char *raw_title, size_t raw_max) {
    char clean[257];
    snprintf(clean, sizeof(clean), "%.*s", (int)raw_max, raw_title ? raw_title : "");
    if (host_label && host_label[0] != '\0') {
        char prefix[72];
        int plen = snprintf(prefix, sizeof(prefix), "[%.63s] ", host_label);
        if (plen > 0 && strncmp(clean, prefix, (size_t)plen) != 0 && cap > (size_t)plen + 1u) {
            size_t rem = cap - (size_t)plen - 1u;
            memcpy(out, prefix, (size_t)plen);
            size_t clen = strlen(clean);
            if (clen > rem) clen = rem;
            memcpy(out + plen, clean, clen);
            out[plen + clen] = '\0';
            return;
        }
    }
    snprintf(out, cap, "%s", clean);
}

bool kms_bridge_init(hal_ctx_t *ctx) {
    if (!ctx) return false;
    ctx->bridge_listen_fd = -1;
    ctx->focused_foreign_peer_idx = -1;
    ctx->focused_foreign_bridge_id = 0;
    ctx->hovered_foreign_peer_idx = -1;
    ctx->hovered_foreign_bridge_id = 0;
    ctx->pressed_foreign_peer_idx = -1;
    ctx->pressed_foreign_bridge_id = 0;
    ctx->pressed_buttons_mask = 0;
    for (uint32_t p = 0; p < KMS_MAX_BRIDGE_PEERS; p++) {
        memset(&ctx->bridge_peers[p], 0, sizeof(ctx->bridge_peers[p]));
        ctx->bridge_peers[p].fd = -1;
    }
    ctx->foreign_surfaces = (struct kms_foreign_surface *)calloc(
        KMS_MAX_FOREIGN_SURFACES, sizeof(struct kms_foreign_surface));
    if (!ctx->foreign_surfaces) return false;
    for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
        ctx->foreign_surfaces[i].peer_idx = -1;
        for (int p = 0; p < 4; p++) ctx->foreign_surfaces[i].pending_dmabuf_fds[p] = -1;
        ctx->foreign_surfaces[i].shm_fd = -1;
    }

    const char *bind_path = getenv("GENERIX_KMS_BRIDGE_BIND");
    const char *env_path = (bind_path && bind_path[0] != '\0')
        ? bind_path
        : getenv("GENERIX_KMS_BRIDGE_SOCK");
    bool use_env_path = false;
    if (env_path && env_path[0] != '\0') {
        if (bind_path && bind_path[0] != '\0') {
            use_env_path = true;
        } else {
            /* Never unlink an inherited GENERIX_KMS_BRIDGE_SOCK that belongs to
             * an already-live parent Generix KMS compositor (e.g. child runs). */
            struct sockaddr_un probe;
            memset(&probe, 0, sizeof(probe));
            probe.sun_family = AF_UNIX;
            bool live = false;
            if (strlen(env_path) < sizeof(probe.sun_path)) {
                snprintf(probe.sun_path, sizeof(probe.sun_path), "%s", env_path);
                int pfd = socket(AF_UNIX, SOCK_SEQPACKET | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
                if (pfd >= 0) {
                    live = (connect(pfd, (struct sockaddr *)&probe, sizeof(probe)) == 0);
                    close(pfd);
                }
            }
            use_env_path = !live;
        }
    }
    if (use_env_path) {
        snprintf(ctx->bridge_sock_path, sizeof(ctx->bridge_sock_path), "%s", env_path);
    } else {
        const char *rt = getenv("XDG_RUNTIME_DIR");
        if (!rt || rt[0] == '\0') rt = "/tmp";
        uint32_t seq = atomic_fetch_add(&g_bridge_seq, 1) + 1u;
        snprintf(ctx->bridge_sock_path, sizeof(ctx->bridge_sock_path),
                 "%s/generix-kms-bridge-%d-%u.sock", rt, (int)getpid(), seq);
    }

    unlink(ctx->bridge_sock_path);
    int fd = socket(AF_UNIX, SOCK_SEQPACKET | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (fd < 0) {
        fprintf(stderr, "[hal_kms] bridge socket() failed: %s\n", strerror(errno));
        return false;
    }

    struct sockaddr_un addr;
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    if (strlen(ctx->bridge_sock_path) >= sizeof(addr.sun_path)) {
        close(fd);
        return false;
    }
    snprintf(addr.sun_path, sizeof(addr.sun_path), "%s", ctx->bridge_sock_path);

    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) != 0 || listen(fd, 16) != 0) {
        fprintf(stderr, "[hal_kms] bridge bind/listen(%s) failed: %s\n",
                ctx->bridge_sock_path, strerror(errno));
        close(fd);
        return false;
    }
    chmod(ctx->bridge_sock_path, 0600);
    ctx->bridge_listen_fd = fd;
    return true;
}

void kms_bridge_shutdown(hal_ctx_t *ctx) {
    if (!ctx) return;
    kms_bridge_disconnect_all(ctx);
    if (ctx->bridge_listen_fd >= 0) {
        close(ctx->bridge_listen_fd);
        ctx->bridge_listen_fd = -1;
    }
    if (ctx->bridge_sock_path[0] != '\0') {
        unlink(ctx->bridge_sock_path);
        ctx->bridge_sock_path[0] = '\0';
    }
    if (ctx->foreign_surfaces) {
        pthread_mutex_lock(&ctx->foreign_lock);
        for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
            struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
            if (fs->in_use) {
                release_surface_cpu_resources_locked(fs);
                kms_gl_destroy_foreign_gl(ctx, fs);
                fs->in_use = false;
            }
        }
        free(ctx->foreign_surfaces);
        ctx->foreign_surfaces = NULL;
        pthread_mutex_unlock(&ctx->foreign_lock);
    }
}

static void send_output_info_to_fd(hal_ctx_t *ctx, int cfd) {
    if (cfd < 0) return;
    kms_k2b_output_info_t info;
    memset(&info, 0, sizeof(info));
    info.width = 1280u;
    info.height = 720u;
    info.refresh_mhz = 60000u;
    info.scale = 1.0f;

    pthread_mutex_lock(&ctx->out_lock);
    uint32_t enabled_count = 0u;
    uint32_t first_idx = 0u;
    float max_scale = 1.0f;
    uint32_t max_refresh = 60000u;
    int32_t max_log_x = 0;
    int32_t max_log_y = 0;
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        const struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use || !o->enabled) continue;
        if (enabled_count == 0u) first_idx = i;
        enabled_count++;
        float sc = (o->scale > 0.1f) ? o->scale : 1.0f;
        if (sc > max_scale) max_scale = sc;
        if (o->refresh_mhz > max_refresh) max_refresh = o->refresh_mhz;
        uint32_t lw = 0, lh = 0;
        kms_output_logical_size(o, &lw, &lh);
        int32_t ex = o->x + (int32_t)lw;
        int32_t ey = o->y + (int32_t)lh;
        if (ex > max_log_x) max_log_x = ex;
        if (ey > max_log_y) max_log_y = ey;
    }
    if (enabled_count == 1u) {
        const struct kms_output *o = &ctx->outputs[first_idx];
        uint32_t pw = o->width;
        uint32_t ph = o->height;
        if (o->transform & 1u) {
            uint32_t tmp = pw; pw = ph; ph = tmp;
        }
        info.width = pw ? pw : 1280u;
        info.height = ph ? ph : 720u;
        info.refresh_mhz = o->refresh_mhz ? o->refresh_mhz : 60000u;
        info.scale = (o->scale > 0.1f) ? o->scale : 1.0f;
    } else if (enabled_count > 1u) {
        /* Report the full multi-monitor logical bounding box scaled by max_scale so
         * the bridge's virtual output & XWayland root screen cover every monitor
         * without clipping X11 windows or pointer input placed on secondary heads. */
        float w_f = (float)(max_log_x > 0 ? max_log_x : 1280) * max_scale + 0.5f;
        float h_f = (float)(max_log_y > 0 ? max_log_y : 720) * max_scale + 0.5f;
        if (w_f < 1.0f) w_f = 1280.0f;
        if (h_f < 1.0f) h_f = 720.0f;
        if (w_f > 16384.0f) w_f = 16384.0f;
        if (h_f > 16384.0f) h_f = 16384.0f;
        info.width = (uint32_t)w_f;
        info.height = (uint32_t)h_f;
        info.refresh_mhz = max_refresh;
        info.scale = max_scale;
    }
    pthread_mutex_unlock(&ctx->out_lock);

    kms_bridge_send_msg(cfd, KMS_K2B_OUTPUT_INFO, 0, &info, sizeof(info), -1);
}

void kms_bridge_send_surface_position(hal_ctx_t *ctx, int peer_idx,
                                      uint32_t bridge_id, int32_t x, int32_t y,
                                      uint32_t z_order) {
    if (!ctx || peer_idx < 0 || bridge_id == 0u) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = peer_fd_locked(ctx, peer_idx);
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0) return;

    kms_k2b_surface_pos_t pos = { x, y, z_order };
    kms_bridge_send_msg(cfd, KMS_K2B_SURFACE_POSITION, bridge_id, &pos, sizeof(pos), -1);
}

static void send_xkb_to_fd(hal_ctx_t *ctx, int cfd) {
    if (cfd < 0) return;
    kms_k2b_xkb_config_t cfg;
    memset(&cfg, 0, sizeof(cfg));
    pthread_mutex_lock(&ctx->input_lock);
    snprintf(cfg.layout,  sizeof(cfg.layout),  "%s", ctx->xkb_layout);
    snprintf(cfg.variant, sizeof(cfg.variant), "%s", ctx->xkb_variant);
    snprintf(cfg.options, sizeof(cfg.options), "%s", ctx->xkb_options);
    cfg.repeat_rate_hz = ctx->repeat_rate_hz;
    cfg.repeat_delay_ms = ctx->repeat_delay_ms;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_bridge_send_msg(cfd, KMS_K2B_XKB_CONFIG, 0, &cfg, sizeof(cfg), -1);
}

static uint32_t collect_active_peer_fds(hal_ctx_t *ctx, int out_fds[KMS_MAX_BRIDGE_PEERS]) {
    uint32_t n = 0;
    pthread_mutex_lock(&ctx->foreign_lock);
    for (uint32_t p = 0; p < KMS_MAX_BRIDGE_PEERS; p++) {
        if (ctx->bridge_peers[p].active && ctx->bridge_peers[p].fd >= 0) {
            out_fds[n++] = ctx->bridge_peers[p].fd;
        }
    }
    pthread_mutex_unlock(&ctx->foreign_lock);
    return n;
}

void kms_bridge_send_output_info(hal_ctx_t *ctx) {
    if (!ctx) return;
    int fds[KMS_MAX_BRIDGE_PEERS];
    uint32_t n = collect_active_peer_fds(ctx, fds);
    for (uint32_t i = 0; i < n; i++) {
        send_output_info_to_fd(ctx, fds[i]);
    }
}

void kms_bridge_disconnect_peer(hal_ctx_t *ctx, int peer_idx) {
    if (!ctx || peer_idx < 0 || (uint32_t)peer_idx >= KMS_MAX_BRIDGE_PEERS) return;
    hal_handle_t unmap_handles[KMS_MAX_FOREIGN_SURFACES];
    uint32_t unmap_count = 0;

    pthread_mutex_lock(&ctx->foreign_lock);
    struct kms_bridge_peer *peer = &ctx->bridge_peers[peer_idx];
    bool was_local_wl = (peer->active && peer->peer_kind == GXBR_PEER_LOCAL_WL_BRIDGE);
    if (peer->fd >= 0) {
        close(peer->fd);
        peer->fd = -1;
    }
    peer->active = false;
    peer->peer_kind = 0;
    peer->capabilities = 0;
    peer->host_label[0] = '\0';

    if (was_local_wl) {
        ctx->bridge_wayland_display[0] = '\0';
        ctx->bridge_xwayland_display[0] = '\0';
    }
    if (ctx->focused_foreign_peer_idx == peer_idx) {
        ctx->focused_foreign_peer_idx = -1;
        ctx->focused_foreign_bridge_id = 0;
    }
    if (ctx->hovered_foreign_peer_idx == peer_idx) {
        ctx->hovered_foreign_peer_idx = -1;
        ctx->hovered_foreign_bridge_id = 0;
    }
    if (ctx->pressed_foreign_peer_idx == peer_idx) {
        ctx->pressed_foreign_peer_idx = -1;
        ctx->pressed_foreign_bridge_id = 0;
        ctx->pressed_buttons_mask = 0;
    }

    if (ctx->foreign_surfaces) {
        for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
            struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
            if (fs->in_use && !fs->pending_destroy && fs->peer_idx == peer_idx) {
                if (!fs->is_popup) {
                    unmap_handles[unmap_count++] = fs->handle;
                }
                fs->pending_destroy = true;
                fs->has_buffer = false;
                fs->placed = false;
                release_surface_cpu_resources_locked(fs);
            }
        }
    }
    pthread_mutex_unlock(&ctx->foreign_lock);

    for (uint32_t i = 0; i < unmap_count; i++) {
        hal_event_t ev;
        memset(&ev, 0, sizeof(ev));
        ev.kind = HAL_EV_SURFACE_UNMAP;
        ev.time_ns = kms_monotonic_ns();
        ev.target = unmap_handles[i];
        kms_push_event(ctx, &ev);
    }
    if (unmap_count > 0) {
        atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
        kms_wake_render_thread(ctx);
    }
}

void kms_bridge_disconnect_all(hal_ctx_t *ctx) {
    if (!ctx) return;
    for (uint32_t p = 0; p < KMS_MAX_BRIDGE_PEERS; p++) {
        if (ctx->bridge_peers[p].active || ctx->bridge_peers[p].fd >= 0) {
            kms_bridge_disconnect_peer(ctx, (int)p);
        }
    }
}

void kms_bridge_accept(hal_ctx_t *ctx) {
    if (!ctx || ctx->bridge_listen_fd < 0) return;
    for (;;) {
        int cfd = accept(ctx->bridge_listen_fd, NULL, NULL);
        if (cfd < 0) {
            if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) return;
            return;
        }
        set_nonblock_cloexec(cfd);

        int slot = -1;
        pthread_mutex_lock(&ctx->foreign_lock);
        for (uint32_t p = 0; p < KMS_MAX_BRIDGE_PEERS; p++) {
            if (!ctx->bridge_peers[p].active) {
                slot = (int)p;
                memset(&ctx->bridge_peers[p], 0, sizeof(ctx->bridge_peers[p]));
                ctx->bridge_peers[p].active = true;
                ctx->bridge_peers[p].fd = cfd;
                ctx->bridge_peers[p].peer_kind = GXBR_PEER_LOCAL_WL_BRIDGE;
                break;
            }
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (slot < 0) {
            close(cfd);
            return;
        }

        send_output_info_to_fd(ctx, cfd);
        send_xkb_to_fd(ctx, cfd);
        pthread_mutex_lock(&ctx->input_lock);
        int xw_native = ctx->xw_scale_native;
        pthread_mutex_unlock(&ctx->input_lock);
        kms_k2b_xwayland_scale_t xs = { xw_native ? 1u : 0u };
        kms_bridge_send_msg(cfd, KMS_K2B_XWAYLAND_SCALE, 0, &xs, sizeof(xs), -1);
    }
}

static void handle_bridge_msg(hal_ctx_t *ctx, int peer_idx,
                              const kms_bridge_hdr_t *hdr,
                              const uint8_t *payload, int *recv_fds, int recv_nfds) {
    int recv_fd = (recv_fds && recv_nfds > 0) ? recv_fds[0] : -1;
    if (hdr->kind != KMS_B2K_SURFACE_COMMIT_DMABUF && recv_fds && recv_nfds > 1) {
        close_fd_list(recv_fds + 1, recv_nfds - 1);
    }
    switch (hdr->kind) {
    case KMS_B2K_HELLO: {
        if (hdr->payload_len >= sizeof(kms_b2k_hello_t)) {
            const kms_b2k_hello_t *h = (const kms_b2k_hello_t *)payload;
            pthread_mutex_lock(&ctx->foreign_lock);
            ctx->bridge_peers[peer_idx].peer_kind = GXBR_PEER_LOCAL_WL_BRIDGE;
            ctx->bridge_peers[peer_idx].host_label[0] = '\0';
            snprintf(ctx->bridge_wayland_display, sizeof(ctx->bridge_wayland_display),
                     "%.*s", (int)sizeof(h->wayland_display), h->wayland_display);
            snprintf(ctx->bridge_xwayland_display, sizeof(ctx->bridge_xwayland_display),
                     "%.*s", (int)sizeof(h->xwayland_display), h->xwayland_display);
            pthread_mutex_unlock(&ctx->foreign_lock);
        }
        if (recv_fd >= 0) close(recv_fd);
        break;
    }

    case KMS_B2K_HELLO_V2: {
        if (hdr->payload_len >= sizeof(kms_b2k_hello_v2_t)) {
            const kms_b2k_hello_v2_t *h = (const kms_b2k_hello_v2_t *)payload;
            pthread_mutex_lock(&ctx->foreign_lock);
            ctx->bridge_peers[peer_idx].peer_kind = h->peer_kind;
            ctx->bridge_peers[peer_idx].capabilities = h->capabilities;
            snprintf(ctx->bridge_peers[peer_idx].host_label,
                     sizeof(ctx->bridge_peers[peer_idx].host_label),
                     "%.*s", (int)sizeof(h->host_label), h->host_label);
            if (h->peer_kind == GXBR_PEER_LOCAL_WL_BRIDGE) {
                snprintf(ctx->bridge_wayland_display, sizeof(ctx->bridge_wayland_display),
                         "%.*s", (int)sizeof(h->wayland_display), h->wayland_display);
                snprintf(ctx->bridge_xwayland_display, sizeof(ctx->bridge_xwayland_display),
                         "%.*s", (int)sizeof(h->xwayland_display), h->xwayland_display);
            }
            pthread_mutex_unlock(&ctx->foreign_lock);
        }
        if (recv_fd >= 0) close(recv_fd);
        break;
    }

    case KMS_B2K_SURFACE_MAP: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_surface_map_t) || hdr->bridge_id == 0) break;
        const kms_b2k_surface_map_t *m = (const kms_b2k_surface_map_t *)payload;

        hal_handle_t handle = HAL_HANDLE_NULL;
        hal_handle_t parent_h = HAL_HANDLE_NULL;
        char host_label[64] = {0};

        pthread_mutex_lock(&ctx->foreign_lock);
        snprintf(host_label, sizeof(host_label), "%s", ctx->bridge_peers[peer_idx].host_label);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        if (!fs) {
            for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
                if (!ctx->foreign_surfaces[i].in_use && !ctx->foreign_surfaces[i].pending_destroy) {
                    fs = &ctx->foreign_surfaces[i];
                    memset(fs, 0, sizeof(*fs));
                    fs->in_use = true;
                    fs->peer_idx = peer_idx;
                    fs->gen = ++ctx->foreign_gen;
                    fs->handle = kms_make_handle(fs->gen, i);
                    fs->bridge_id = hdr->bridge_id;
                    for (int p = 0; p < 4; p++) fs->pending_dmabuf_fds[p] = -1;
                    fs->shm_fd = -1;
                    break;
                }
            }
        }
        if (fs) {
            handle = fs->handle;
            fs->buf_w = m->init_w;
            fs->buf_h = m->init_h;
            fs->logical_w = m->init_w;
            fs->logical_h = m->init_h;
            if (m->parent_bridge_id) {
                struct kms_foreign_surface *p =
                    find_by_peer_bridge_id_locked(ctx, peer_idx, m->parent_bridge_id);
                if (p) parent_h = p->handle;
            }
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (handle != HAL_HANDLE_NULL) {
            char app_id[129], title[320];
            snprintf(app_id, sizeof(app_id), "%.*s", (int)sizeof(m->app_id), m->app_id);
            format_title_with_host(title, sizeof(title), host_label, m->title, sizeof(m->title));
            uint32_t app_off = 0, app_len = 0, tit_off = 0, tit_len = 0;
            kms_ring_push_string(ctx, app_id, &app_off, &app_len);
            kms_ring_push_string(ctx, title,  &tit_off, &tit_len);

            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_SURFACE_MAP;
            ev.flags = m->flags;
            ev.time_ns = kms_monotonic_ns();
            ev.target = handle;
            ev.u.surface_map.parent = parent_h;
            ev.u.surface_map.kind = m->kind ? m->kind : HAL_SURFACE_TOPLEVEL;
            ev.u.surface_map.init_w = m->init_w ? m->init_w : 640u;
            ev.u.surface_map.init_h = m->init_h ? m->init_h : 480u;
            ev.u.surface_map.app_id_off = app_off;
            ev.u.surface_map.app_id_len = app_len;
            ev.u.surface_map.title_off = tit_off;
            ev.u.surface_map.title_len = tit_len;
            kms_push_event(ctx, &ev);
        }
        break;
    }

    case KMS_B2K_SURFACE_META: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_surface_meta_t)) break;
        const kms_b2k_surface_meta_t *m = (const kms_b2k_surface_meta_t *)payload;

        char host_label[64] = {0};
        pthread_mutex_lock(&ctx->foreign_lock);
        snprintf(host_label, sizeof(host_label), "%s", ctx->bridge_peers[peer_idx].host_label);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        hal_handle_t handle = fs ? fs->handle : HAL_HANDLE_NULL;
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (handle != HAL_HANDLE_NULL) {
            char app_id[129], title[320];
            snprintf(app_id, sizeof(app_id), "%.*s", (int)sizeof(m->app_id), m->app_id);
            format_title_with_host(title, sizeof(title), host_label, m->title, sizeof(m->title));
            uint32_t app_off = 0, app_len = 0, tit_off = 0, tit_len = 0;
            kms_ring_push_string(ctx, app_id, &app_off, &app_len);
            kms_ring_push_string(ctx, title,  &tit_off, &tit_len);

            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_SURFACE_META;
            ev.flags = m->flags;
            ev.time_ns = kms_monotonic_ns();
            ev.target = handle;
            ev.u.surface_meta.title_off = tit_off;
            ev.u.surface_meta.title_len = tit_len;
            ev.u.surface_meta.app_id_off = app_off;
            ev.u.surface_meta.app_id_len = app_len;
            ev.u.surface_meta.urgent = m->urgent;
            kms_push_event(ctx, &ev);
        }
        break;
    }

    case KMS_B2K_SURFACE_COMMIT_DMABUF: {
        const size_t min_len = offsetof(kms_b2k_commit_dmabuf_t, logical_w);
        if (hdr->payload_len < min_len || !recv_fds || recv_nfds < 1 || recv_fds[0] < 0) {
            close_fd_list(recv_fds, recv_nfds);
            break;
        }
        const kms_b2k_commit_dmabuf_t *c = (const kms_b2k_commit_dmabuf_t *)payload;
        bool has_ext = (hdr->payload_len >= sizeof(kms_b2k_commit_dmabuf_t));
        uint32_t np = (has_ext && c->n_planes >= 1u && c->n_planes <= 4u) ? c->n_planes : 1u;
        if ((int)np > recv_nfds) np = (uint32_t)recv_nfds;
        uint32_t lw = (has_ext && c->logical_w > 0) ? c->logical_w : c->width;
        uint32_t lh = (has_ext && c->logical_h > 0) ? c->logical_h : c->height;
        bool emit_commit = false;
        hal_handle_t handle = HAL_HANDLE_NULL;

        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        if (fs && c->width > 0 && c->height > 0 && np >= 1u) {
            for (int p = 0; p < 4; p++) {
                if (fs->pending_dmabuf_fds[p] >= 0) {
                    close(fs->pending_dmabuf_fds[p]);
                    fs->pending_dmabuf_fds[p] = -1;
                }
            }
            fs->pending_dmabuf_n_planes = np;
            for (uint32_t p = 0; p < np; p++) {
                fs->pending_dmabuf_fds[p] = recv_fds[p];
                recv_fds[p] = -1;
                fs->pending_dmabuf_strides[p] = has_ext ? c->strides[p] : c->stride;
                fs->pending_dmabuf_offsets[p] = has_ext ? c->offsets[p] : c->offset;
            }
            fs->pending_dmabuf_w = c->width;
            fs->pending_dmabuf_h = c->height;
            fs->pending_dmabuf_fmt = c->drm_format;
            fs->pending_dmabuf_mod = c->modifier;
            fs->buffer_is_dmabuf = true;
            fs->buffer_opaque = false;
            fs->has_buffer = true;
            fs->dirty = true;
            fs->buf_w = c->width;
            fs->buf_h = c->height;
            if (fs->logical_w != lw || fs->logical_h != lh) {
                fs->logical_w = lw;
                fs->logical_h = lh;
                emit_commit = !fs->is_popup;
            }
            handle = fs->handle;
            atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        close_fd_list(recv_fds, recv_nfds);
        if (emit_commit && handle != HAL_HANDLE_NULL) {
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_SURFACE_COMMIT;
            ev.time_ns = kms_monotonic_ns();
            ev.target = handle;
            ev.u.surface_commit.buf_w = lw;
            ev.u.surface_commit.buf_h = lh;
            ev.u.surface_commit.damage_x = c->damage_x;
            ev.u.surface_commit.damage_y = c->damage_y;
            ev.u.surface_commit.damage_w = c->damage_w;
            ev.u.surface_commit.damage_h = c->damage_h;
            kms_push_event(ctx, &ev);
        }
        break;
    }

    case KMS_B2K_SURFACE_COMMIT_SHM: {
        const size_t min_len = offsetof(kms_b2k_commit_shm_t, logical_w);
        if (hdr->payload_len < min_len) {
            if (recv_fd >= 0) close(recv_fd);
            break;
        }
        const kms_b2k_commit_shm_t *c = (const kms_b2k_commit_shm_t *)payload;
        bool has_ext = (hdr->payload_len >= sizeof(kms_b2k_commit_shm_t));
        uint32_t lw = (has_ext && c->logical_w > 0) ? c->logical_w : c->width;
        uint32_t lh = (has_ext && c->logical_h > 0) ? c->logical_h : c->height;
        bool emit_commit = false;
        hal_handle_t handle = HAL_HANDLE_NULL;

        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        if (fs && c->width > 0 && c->height > 0 && c->stride >= c->width * 4u) {
            size_t need = (size_t)c->stride * (size_t)c->height;
            if (c->has_fd && recv_fd >= 0 && c->shm_size >= need) {
                if (fs->shm_map && fs->shm_size > 0) {
                    munmap(fs->shm_map, fs->shm_size);
                    fs->shm_map = NULL;
                    fs->shm_size = 0;
                }
                if (fs->shm_fd >= 0) {
                    close(fs->shm_fd);
                    fs->shm_fd = -1;
                }
                void *mapped = mmap(NULL, c->shm_size, PROT_READ, MAP_SHARED, recv_fd, 0);
                if (mapped != MAP_FAILED) {
                    fs->shm_fd = recv_fd;
                    recv_fd = -1;
                    fs->shm_map = (uint8_t *)mapped;
                    fs->shm_size = c->shm_size;
                }
            }
            if (fs->shm_map && fs->shm_size >= need) {
                fs->shm_w = c->width;
                fs->shm_h = c->height;
                fs->shm_stride = c->stride;
                fs->buffer_is_dmabuf = false;
                fs->buffer_opaque = (c->format == KMS_BRIDGE_SHM_XRGB8888);
                fs->has_buffer = true;
                fs->dirty = true;
                fs->buf_w = c->width;
                fs->buf_h = c->height;
                if (fs->logical_w != lw || fs->logical_h != lh) {
                    fs->logical_w = lw;
                    fs->logical_h = lh;
                    emit_commit = !fs->is_popup;
                }
                handle = fs->handle;
                atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
            }
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (recv_fd >= 0) close(recv_fd);
        if (emit_commit && handle != HAL_HANDLE_NULL) {
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_SURFACE_COMMIT;
            ev.time_ns = kms_monotonic_ns();
            ev.target = handle;
            ev.u.surface_commit.buf_w = lw;
            ev.u.surface_commit.buf_h = lh;
            ev.u.surface_commit.damage_x = c->damage_x;
            ev.u.surface_commit.damage_y = c->damage_y;
            ev.u.surface_commit.damage_w = c->damage_w;
            ev.u.surface_commit.damage_h = c->damage_h;
            kms_push_event(ctx, &ev);
        }
        break;
    }

    case KMS_B2K_SURFACE_UNMAP: {
        if (recv_fd >= 0) close(recv_fd);
        hal_handle_t handle = HAL_HANDLE_NULL;
        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        if (fs) {
            handle = fs->handle;
            fs->pending_destroy = true;
            fs->has_buffer = false;
            fs->placed = false;
            release_surface_cpu_resources_locked(fs);
            if (ctx->focused_foreign_peer_idx == peer_idx &&
                ctx->focused_foreign_bridge_id == hdr->bridge_id) {
                ctx->focused_foreign_peer_idx = -1;
                ctx->focused_foreign_bridge_id = 0;
            }
            if (ctx->hovered_foreign_peer_idx == peer_idx &&
                ctx->hovered_foreign_bridge_id == hdr->bridge_id) {
                ctx->hovered_foreign_peer_idx = -1;
                ctx->hovered_foreign_bridge_id = 0;
            }
            if (ctx->pressed_foreign_peer_idx == peer_idx &&
                ctx->pressed_foreign_bridge_id == hdr->bridge_id) {
                ctx->pressed_foreign_peer_idx = -1;
                ctx->pressed_foreign_bridge_id = 0;
                ctx->pressed_buttons_mask = 0;
            }
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (handle != HAL_HANDLE_NULL) {
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_SURFACE_UNMAP;
            ev.time_ns = kms_monotonic_ns();
            ev.target = handle;
            kms_push_event(ctx, &ev);
            atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
        }
        break;
    }

    case KMS_B2K_SURFACE_REQUEST: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_surface_request_t)) break;
        const kms_b2k_surface_request_t *r = (const kms_b2k_surface_request_t *)payload;

        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        hal_handle_t handle = fs ? fs->handle : HAL_HANDLE_NULL;
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (handle != HAL_HANDLE_NULL) {
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_SURFACE_REQUEST;
            ev.time_ns = kms_monotonic_ns();
            ev.target = handle;
            ev.u.surface_request.request_kind = r->request_kind;
            ev.u.surface_request.edges = r->edges;
            kms_push_event(ctx, &ev);
        }
        break;
    }

    case KMS_B2K_CLIPBOARD_TEXT: {
        if (recv_fd >= 0) close(recv_fd);
        uint32_t len = hdr->payload_len;
        if (len > 65535u) len = 65535u;
        bool pushed_ext = false;
        pthread_mutex_lock(&ctx->clip_lock);
        free(ctx->clip_data);
        ctx->clip_data = NULL;
        ctx->clip_data_len = 0;
        ctx->clip_mime[0] = '\0';
        if (len > 0) memcpy(ctx->clip_text, payload, len);
        ctx->clip_text[len] = '\0';
        ctx->clip_text_len = len;
        if (ctx->clip_ext_enabled && len > 0 && memchr(ctx->clip_text, 0, len) == NULL) {
            char *copy = strdup(ctx->clip_text);
            if (copy) {
                if (ctx->clip_ext_count >= KMS_MAX_CLIP_EXT_HISTORY) {
                    free(ctx->clip_ext_history[0]);
                    ctx->clip_ext_count--;
                    memmove(ctx->clip_ext_history, ctx->clip_ext_history + 1,
                            ctx->clip_ext_count * sizeof(ctx->clip_ext_history[0]));
                    ctx->clip_ext_history[ctx->clip_ext_count] = NULL;
                }
                ctx->clip_ext_history[ctx->clip_ext_count++] = copy;
                pushed_ext = true;
            }
        }
        pthread_mutex_unlock(&ctx->clip_lock);
        if (pushed_ext) hal_wake(ctx);
        break;
    }

    case KMS_B2K_POPUP_MAP: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_popup_map_t) || hdr->bridge_id == 0) break;
        const kms_b2k_popup_map_t *pm = (const kms_b2k_popup_map_t *)payload;

        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        if (!fs) {
            for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
                if (!ctx->foreign_surfaces[i].in_use && !ctx->foreign_surfaces[i].pending_destroy) {
                    fs = &ctx->foreign_surfaces[i];
                    memset(fs, 0, sizeof(*fs));
                    fs->in_use = true;
                    fs->is_popup = true;
                    fs->peer_idx = peer_idx;
                    fs->gen = ++ctx->foreign_gen;
                    fs->handle = kms_make_handle(fs->gen, i);
                    fs->bridge_id = hdr->bridge_id;
                    for (int p = 0; p < 4; p++) fs->pending_dmabuf_fds[p] = -1;
                    fs->shm_fd = -1;
                    break;
                }
            }
        }
        if (fs) {
            fs->is_popup = true;
            fs->parent_bridge_id = pm->parent_bridge_id;
            fs->popup_rel_x = pm->rel_x;
            fs->popup_rel_y = pm->rel_y;
            if (pm->width > 0)  { fs->buf_w = pm->width;  fs->logical_w = pm->width; }
            if (pm->height > 0) { fs->buf_h = pm->height; fs->logical_h = pm->height; }
            atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
        }
        pthread_mutex_unlock(&ctx->foreign_lock);
        break;
    }

    case KMS_B2K_POPUP_UNMAP: {
        if (recv_fd >= 0) close(recv_fd);
        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        if (fs && fs->is_popup) {
            fs->pending_destroy = true;
            fs->has_buffer = false;
            fs->placed = false;
            release_surface_cpu_resources_locked(fs);
            if (ctx->hovered_foreign_peer_idx == peer_idx &&
                ctx->hovered_foreign_bridge_id == hdr->bridge_id) {
                ctx->hovered_foreign_peer_idx = -1;
                ctx->hovered_foreign_bridge_id = 0;
            }
            if (ctx->pressed_foreign_peer_idx == peer_idx &&
                ctx->pressed_foreign_bridge_id == hdr->bridge_id) {
                ctx->pressed_foreign_peer_idx = -1;
                ctx->pressed_foreign_bridge_id = 0;
                ctx->pressed_buttons_mask = 0;
            }
            atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
        }
        pthread_mutex_unlock(&ctx->foreign_lock);
        break;
    }

    case KMS_B2K_CURSOR_SHAPE: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_cursor_shape_t)) break;
        const kms_b2k_cursor_shape_t *cs = (const kms_b2k_cursor_shape_t *)payload;
        pthread_mutex_lock(&ctx->foreign_lock);
        bool hovered = (ctx->hovered_foreign_peer_idx == peer_idx &&
                        ctx->hovered_foreign_bridge_id != 0u);
        pthread_mutex_unlock(&ctx->foreign_lock);
        if (hovered) {
            atomic_store_explicit(&ctx->pending_cursor_shape, cs->shape, memory_order_release);
            atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
            kms_wake_render_thread(ctx);
        }
        break;
    }

    case KMS_B2K_CLIPBOARD_DATA: {
        if (hdr->payload_len < sizeof(kms_bridge_clip_data_t)) {
            if (recv_fd >= 0) close(recv_fd);
            break;
        }
        const kms_bridge_clip_data_t *cd = (const kms_bridge_clip_data_t *)payload;
        const uint32_t max_clip = 32u * 1024u * 1024u;
        if (cd->data_len > max_clip) {
            if (recv_fd >= 0) close(recv_fd);
            break;
        }
        uint8_t *copy = NULL;
        bool ok = false;
        if (cd->data_len == 0u) {
            ok = true;
        } else if (recv_fd >= 0) {
            void *m = mmap(NULL, cd->data_len, PROT_READ, MAP_SHARED, recv_fd, 0);
            if (m != MAP_FAILED) {
                copy = (uint8_t *)malloc(cd->data_len);
                if (copy) {
                    memcpy(copy, m, cd->data_len);
                    ok = true;
                }
                munmap(m, cd->data_len);
            }
        }
        if (recv_fd >= 0) close(recv_fd);
        if (ok) {
            pthread_mutex_lock(&ctx->clip_lock);
            free(ctx->clip_data);
            ctx->clip_data = copy;
            ctx->clip_data_len = cd->data_len;
            snprintf(ctx->clip_mime, sizeof(ctx->clip_mime), "%.*s",
                     (int)sizeof(cd->mime_type), cd->mime_type);
            ctx->clip_text[0] = '\0';
            ctx->clip_text_len = 0;
            pthread_mutex_unlock(&ctx->clip_lock);
        } else {
            free(copy);
        }
        break;
    }

    case KMS_B2K_POINTER_LOCK: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_pointer_lock_t)) break;
        const kms_b2k_pointer_lock_t *pl = (const kms_b2k_pointer_lock_t *)payload;
        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_peer_bridge_id_locked(ctx, peer_idx, hdr->bridge_id);
        if (fs) fs->pointer_locked = (pl->locked_p != 0u);
        pthread_mutex_unlock(&ctx->foreign_lock);
        break;
    }

    default:
        if (recv_fd >= 0) close(recv_fd);
        break;
    }
}

void kms_bridge_dispatch_peer(hal_ctx_t *ctx, int peer_idx) {
    if (!ctx || peer_idx < 0 || (uint32_t)peer_idx >= KMS_MAX_BRIDGE_PEERS) return;
    static uint8_t rx_buf[65536];
    for (;;) {
        pthread_mutex_lock(&ctx->foreign_lock);
        int fd = peer_fd_locked(ctx, peer_idx);
        pthread_mutex_unlock(&ctx->foreign_lock);
        if (fd < 0) return;

        kms_bridge_hdr_t hdr;
        int recv_fds[KMS_BRIDGE_MAX_FDS];
        int recv_nfds = 0;
        int rc = kms_bridge_recv_msg_fds(fd, &hdr, rx_buf, sizeof(rx_buf),
                                         recv_fds, KMS_BRIDGE_MAX_FDS, &recv_nfds);
        if (rc == 1) {
            handle_bridge_msg(ctx, peer_idx, &hdr, rx_buf, recv_fds, recv_nfds);
            continue;
        }
        if (rc == 0) {
            kms_bridge_disconnect_peer(ctx, peer_idx);
            return;
        }
        if (errno == EAGAIN || errno == EWOULDBLOCK) {
            return;
        }
        kms_bridge_disconnect_peer(ctx, peer_idx);
        return;
    }
}

/* --------------------------------------------------------------------------
 * KMS -> Bridge Control & Input Forwarding
 * -------------------------------------------------------------------------- */
void hal_surface_configure(hal_ctx_t *ctx, hal_handle_t surface_id,
                           uint32_t width, uint32_t height, uint32_t state_flags) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    struct kms_foreign_surface *fs = find_by_handle_locked(ctx, surface_id);
    int cfd = fs ? peer_fd_locked(ctx, fs->peer_idx) : -1;
    uint32_t bid = fs ? fs->bridge_id : 0u;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_k2b_configure_t cfg = { width, height, state_flags };
    kms_bridge_send_msg(cfd, KMS_K2B_SURFACE_CONFIGURE, bid, &cfg, sizeof(cfg), -1);
}

void hal_surface_focus(hal_ctx_t *ctx, hal_handle_t seat_id, hal_handle_t surface_id) {
    (void)seat_id;
    if (!ctx) return;
    int old_cfd = -1;
    int new_cfd = -1;
    uint32_t new_bid = 0u;

    pthread_mutex_lock(&ctx->foreign_lock);
    int old_peer = ctx->focused_foreign_peer_idx;
    int new_peer = -1;
    if (surface_id != HAL_HANDLE_NULL) {
        struct kms_foreign_surface *fs = find_by_handle_locked(ctx, surface_id);
        if (fs) {
            new_peer = fs->peer_idx;
            new_bid = fs->bridge_id;
        }
    }
    if (old_peer >= 0 && old_peer != new_peer) {
        old_cfd = peer_fd_locked(ctx, old_peer);
    }
    if (new_peer >= 0) {
        new_cfd = peer_fd_locked(ctx, new_peer);
    }
    ctx->focused_foreign_peer_idx = new_peer;
    ctx->focused_foreign_bridge_id = new_bid;
    pthread_mutex_unlock(&ctx->foreign_lock);

    if (old_cfd >= 0) {
        kms_bridge_send_msg(old_cfd, KMS_K2B_SURFACE_FOCUS, 0, NULL, 0, -1);
    }
    if (new_cfd >= 0) {
        kms_bridge_send_msg(new_cfd, KMS_K2B_SURFACE_FOCUS, new_bid, NULL, 0, -1);
    }
}

void hal_surface_close(hal_ctx_t *ctx, hal_handle_t surface_id) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    struct kms_foreign_surface *fs = find_by_handle_locked(ctx, surface_id);
    int cfd = fs ? peer_fd_locked(ctx, fs->peer_idx) : -1;
    uint32_t bid = fs ? fs->bridge_id : 0u;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_bridge_send_msg(cfd, KMS_K2B_SURFACE_CLOSE, bid, NULL, 0, -1);
}

int hal_tap_navigation_key(hal_ctx_t *ctx, hal_handle_t surface_id, uint32_t keysym) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->foreign_lock);
    struct kms_foreign_surface *fs = find_by_handle_locked(ctx, surface_id);
    int cfd = fs ? peer_fd_locked(ctx, fs->peer_idx) : -1;
    uint32_t bid = fs ? fs->bridge_id : 0u;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return -1;

    kms_k2b_nav_tap_t tap = { keysym };
    return kms_bridge_send_msg(cfd, KMS_K2B_SURFACE_NAV_TAP, bid, &tap, sizeof(tap), -1);
}

void kms_bridge_forward_key(hal_ctx_t *ctx, uint32_t keycode, uint32_t keysym,
                            uint32_t modifiers, uint32_t state) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);

    bool is_super = (modifiers & KMS_MOD_LOGO) != 0;
    bool switch_chord = (keycode == KEY_TAB) && ((modifiers & KMS_MOD_ALT) != 0);
    bool is_print = (keysym == XKB_KEY_Print);
    if (is_super || switch_chord || is_print || (grab & HAL_GRAB_KEYBOARD)) return;

    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = peer_fd_locked(ctx, ctx->focused_foreign_peer_idx);
    uint32_t bid = ctx->focused_foreign_bridge_id;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_k2b_input_key_t k = { keycode, keysym, modifiers, state };
    kms_bridge_send_msg(cfd, KMS_K2B_INPUT_KEY, bid, &k, sizeof(k), -1);
}

static uint32_t pointer_button_bit(uint32_t button) {
    uint32_t idx = (button >= BTN_LEFT && button < BTN_LEFT + 32u)
                       ? (button - BTN_LEFT)
                       : (button & 31u);
    return 1u << idx;
}

void kms_bridge_forward_pointer_motion(hal_ctx_t *ctx, float abs_x, float abs_y) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);

    int leave_cfd = -1;
    int hit_cfd = -1;
    uint32_t hit_bid = 0u;
    float sx = 0.0f, sy = 0.0f;
    bool changed = false;

    pthread_mutex_lock(&ctx->foreign_lock);
    if (!ctx->foreign_surfaces) {
        pthread_mutex_unlock(&ctx->foreign_lock);
        return;
    }

    int hit_peer = -1;
    if (!(grab & HAL_GRAB_POINTER)) {
        /* While a mouse button is held down on a foreign surface (e.g. text selection
         * or scrollbar drag), keep delivering motion in that surface's coordinates
         * even if the cursor drifts outside its bounding box. */
        if (ctx->pressed_buttons_mask != 0u &&
            ctx->pressed_foreign_peer_idx >= 0 &&
            ctx->pressed_foreign_bridge_id != 0u) {
            struct kms_foreign_surface *pfs = find_by_peer_bridge_id_locked(
                ctx, ctx->pressed_foreign_peer_idx, ctx->pressed_foreign_bridge_id);
            if (pfs && pfs->placed && !(pfs->is_popup && (grab & HAL_HIDE_POPUPS))) {
                hit_peer = pfs->peer_idx;
                hit_bid = pfs->bridge_id;
                sx = abs_x - pfs->place_x;
                sy = abs_y - pfs->place_y;
            }
        }
        if (hit_bid == 0u) {
            int32_t best_z = -1;
            for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
                struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
                if (!fs->in_use || fs->pending_destroy || !fs->placed) continue;
                if (fs->is_popup && (grab & HAL_HIDE_POPUPS)) continue;
                if (abs_x >= fs->place_x && abs_x < fs->place_x + fs->place_w &&
                    abs_y >= fs->place_y && abs_y < fs->place_y + fs->place_h) {
                    if ((int32_t)fs->place_z > best_z) {
                        best_z = (int32_t)fs->place_z;
                        hit_peer = fs->peer_idx;
                        hit_bid = fs->bridge_id;
                        sx = abs_x - fs->place_x;
                        sy = abs_y - fs->place_y;
                    }
                }
            }
        }
    }

    int old_peer = ctx->hovered_foreign_peer_idx;
    uint32_t old_bid = ctx->hovered_foreign_bridge_id;
    changed = (hit_peer != old_peer || hit_bid != old_bid);
    if (old_peer >= 0 && (old_peer != hit_peer || hit_bid == 0u)) {
        leave_cfd = peer_fd_locked(ctx, old_peer);
    }
    if (hit_peer >= 0 && hit_bid != 0u) {
        hit_cfd = peer_fd_locked(ctx, hit_peer);
    }
    ctx->hovered_foreign_peer_idx = hit_peer;
    ctx->hovered_foreign_bridge_id = hit_bid;
    pthread_mutex_unlock(&ctx->foreign_lock);

    if (changed && hit_bid == 0u) {
        atomic_store_explicit(&ctx->pending_cursor_shape, HAL_CURSOR_DEFAULT, memory_order_release);
        atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
    }

    if (leave_cfd >= 0 && leave_cfd != hit_cfd) {
        kms_k2b_pointer_motion_t leave_pm = { 0.0f, 0.0f };
        kms_bridge_send_msg(leave_cfd, KMS_K2B_INPUT_POINTER_MOTION, 0, &leave_pm, sizeof(leave_pm), -1);
    }
    if (hit_cfd >= 0) {
        kms_k2b_pointer_motion_t pm = { sx, sy };
        kms_bridge_send_msg(hit_cfd, KMS_K2B_INPUT_POINTER_MOTION, hit_bid, &pm, sizeof(pm), -1);
    }
}

void kms_bridge_sync_hover(hal_ctx_t *ctx) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    float px = ctx->pointer_x;
    float py = ctx->pointer_y;
    pthread_mutex_unlock(&ctx->input_lock);
    float wx = px, wy = py;
    kms_warp_pointer_for_display(ctx, px, py, &wx, &wy);
    kms_bridge_forward_pointer_motion(ctx, wx, wy);
}

void kms_bridge_forward_pointer_rel(hal_ctx_t *ctx, float dx, float dy,
                                    float unaccel_dx, float unaccel_dy) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);
    if (grab & HAL_GRAB_POINTER) return;

    pthread_mutex_lock(&ctx->foreign_lock);
    int peer = (ctx->hovered_foreign_peer_idx >= 0)
                   ? ctx->hovered_foreign_peer_idx
                   : ctx->focused_foreign_peer_idx;
    uint32_t bid = (ctx->hovered_foreign_bridge_id != 0u)
                       ? ctx->hovered_foreign_bridge_id
                       : ctx->focused_foreign_bridge_id;
    int cfd = peer_fd_locked(ctx, peer);
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_k2b_pointer_rel_t pr = { dx, dy, unaccel_dx, unaccel_dy };
    kms_bridge_send_msg(cfd, KMS_K2B_INPUT_POINTER_REL, bid, &pr, sizeof(pr), -1);
}

void kms_bridge_forward_pointer_button(hal_ctx_t *ctx, uint32_t button, uint32_t state,
                                       uint32_t modifiers) {
    if (!ctx) return;
    uint32_t bit = pointer_button_bit(button);

    if (state == 0u) {
        /* Always pair a button release back to the foreign surface that received the
         * press, even if the cursor drifted outside or a grab started mid-click. */
        int cfd = -1;
        uint32_t bid = 0u;
        bool was_pressed = false;
        bool all_released = false;
        pthread_mutex_lock(&ctx->foreign_lock);
        if ((ctx->pressed_buttons_mask & bit) != 0u &&
            ctx->pressed_foreign_peer_idx >= 0 &&
            ctx->pressed_foreign_bridge_id != 0u) {
            was_pressed = true;
            cfd = peer_fd_locked(ctx, ctx->pressed_foreign_peer_idx);
            bid = ctx->pressed_foreign_bridge_id;
            ctx->pressed_buttons_mask &= ~bit;
            if (ctx->pressed_buttons_mask == 0u) {
                ctx->pressed_foreign_peer_idx = -1;
                ctx->pressed_foreign_bridge_id = 0u;
                all_released = true;
            }
        } else {
            cfd = peer_fd_locked(ctx, ctx->hovered_foreign_peer_idx);
            bid = ctx->hovered_foreign_bridge_id;
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (!was_pressed) {
            pthread_mutex_lock(&ctx->input_lock);
            uint32_t grab = ctx->input_grab;
            pthread_mutex_unlock(&ctx->input_lock);
            if (grab & HAL_GRAB_POINTER) return;
            if (button == BTN_RIGHT && (modifiers & KMS_MOD_LOGO)) return;
        }
        if (cfd >= 0 && bid != 0u) {
            kms_k2b_pointer_button_t pb = { button, 0u, modifiers };
            kms_bridge_send_msg(cfd, KMS_K2B_INPUT_POINTER_BUTTON, bid, &pb, sizeof(pb), -1);
        }
        if (all_released) {
            kms_bridge_sync_hover(ctx);
        }
        return;
    }

    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);
    if (grab & HAL_GRAB_POINTER) return;
    if (button == BTN_RIGHT && (modifiers & KMS_MOD_LOGO)) return;

    /* Match hal_wlroots (hal_input.c): always refresh pointer hit-test & wl_pointer.enter
     * at the live cursor coordinates right before forwarding a press! */
    kms_bridge_sync_hover(ctx);

    pthread_mutex_lock(&ctx->foreign_lock);
    int peer = ctx->hovered_foreign_peer_idx;
    uint32_t bid = ctx->hovered_foreign_bridge_id;
    int cfd = peer_fd_locked(ctx, peer);
    if (cfd >= 0 && bid != 0u) {
        if (ctx->pressed_buttons_mask == 0u) {
            ctx->pressed_foreign_peer_idx = peer;
            ctx->pressed_foreign_bridge_id = bid;
        }
        ctx->pressed_buttons_mask |= bit;
    }
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_k2b_pointer_button_t pb = { button, state, modifiers };
    kms_bridge_send_msg(cfd, KMS_K2B_INPUT_POINTER_BUTTON, bid, &pb, sizeof(pb), -1);
}

void kms_bridge_forward_pointer_axis(hal_ctx_t *ctx, uint32_t source, int32_t discrete,
                                     float dx, float dy) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);
    if (grab & HAL_GRAB_POINTER) return;

    /* Refresh pointer hit-test before scrolling so scrolling works immediately after
     * switching windows via keybinds or closing a popup without wiggling the mouse. */
    kms_bridge_sync_hover(ctx);

    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = peer_fd_locked(ctx, ctx->hovered_foreign_peer_idx);
    uint32_t bid = ctx->hovered_foreign_bridge_id;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_k2b_pointer_axis_t pa = { source, discrete, dx, dy };
    kms_bridge_send_msg(cfd, KMS_K2B_INPUT_POINTER_AXIS, bid, &pa, sizeof(pa), -1);
}

void kms_bridge_forward_clipboard_text(hal_ctx_t *ctx, const char *utf8, uint32_t len) {
    if (!ctx || (!utf8 && len > 0)) return;
    if (len > KMS_BRIDGE_MAX_CLIP) len = KMS_BRIDGE_MAX_CLIP;
    int fds[KMS_MAX_BRIDGE_PEERS];
    uint32_t n = collect_active_peer_fds(ctx, fds);
    for (uint32_t i = 0; i < n; i++) {
        kms_bridge_send_msg(fds[i], KMS_K2B_CLIPBOARD_TEXT, 0, utf8, len, -1);
    }
}

void kms_bridge_forward_clipboard_data(hal_ctx_t *ctx, const char *mime,
                                       const uint8_t *data, uint32_t len) {
    if (!ctx || !mime || mime[0] == '\0' || (!data && len > 0)) return;
    int fds[KMS_MAX_BRIDGE_PEERS];
    uint32_t n = collect_active_peer_fds(ctx, fds);
    if (n == 0) return;

    int fd = -1;
    if (len > 0u) {
        fd = memfd_create("gx-clip-k2b", MFD_CLOEXEC);
        if (fd < 0) return;
        if (ftruncate(fd, (off_t)len) != 0) {
            close(fd);
            return;
        }
        size_t off = 0;
        while (off < len) {
            ssize_t w = write(fd, data + off, len - off);
            if (w <= 0) {
                if (w < 0 && errno == EINTR) continue;
                close(fd);
                return;
            }
            off += (size_t)w;
        }
    }

    kms_bridge_clip_data_t cd;
    memset(&cd, 0, sizeof(cd));
    snprintf(cd.mime_type, sizeof(cd.mime_type), "%s", mime);
    cd.data_len = len;
    for (uint32_t i = 0; i < n; i++) {
        kms_bridge_send_msg(fds[i], KMS_K2B_CLIPBOARD_DATA, 0, &cd, sizeof(cd), fd);
    }
    if (fd >= 0) close(fd);
}

void kms_bridge_forward_xkb(hal_ctx_t *ctx) {
    if (!ctx) return;
    int fds[KMS_MAX_BRIDGE_PEERS];
    uint32_t n = collect_active_peer_fds(ctx, fds);
    for (uint32_t i = 0; i < n; i++) {
        send_xkb_to_fd(ctx, fds[i]);
    }
}

void kms_bridge_forward_xwayland_scale(hal_ctx_t *ctx, int native_p) {
    if (!ctx) return;
    int fds[KMS_MAX_BRIDGE_PEERS];
    uint32_t n = collect_active_peer_fds(ctx, fds);
    kms_k2b_xwayland_scale_t xs = { native_p ? 1u : 0u };
    for (uint32_t i = 0; i < n; i++) {
        kms_bridge_send_msg(fds[i], KMS_K2B_XWAYLAND_SCALE, 0, &xs, sizeof(xs), -1);
    }
}

const char *hal_kms_get_bridge_socket(hal_ctx_t *ctx) {
    return ctx ? ctx->bridge_sock_path : "";
}
