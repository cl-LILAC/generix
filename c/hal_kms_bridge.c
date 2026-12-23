/*
 * c/hal_kms_bridge.c — Out-of-process foreign-surface bridge server for
 * build/libhal_kms.so (Phase C).
 *
 * ZERO Wayland / ZERO wlroots dependencies: pure POSIX AF_UNIX SOCK_SEQPACKET
 * + SCM_RIGHTS (DMA-BUF / memfd) IPC server. If the out-of-process bridge
 * (generix-wl-bridge or a future VM bridge) crashes or exits, libhal_kms.so
 * cleanly unmaps all bridged surfaces and keeps the Generix desktop alive.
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

static struct kms_foreign_surface *find_by_bridge_id_locked(hal_ctx_t *ctx, uint32_t bridge_id) {
    if (!ctx->foreign_surfaces || bridge_id == 0) return NULL;
    for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
        struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
        if (fs->in_use && !fs->pending_destroy && fs->bridge_id == bridge_id) {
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

static void release_surface_cpu_resources_locked(struct kms_foreign_surface *fs) {
    if (fs->pending_dmabuf_fd >= 0) {
        close(fs->pending_dmabuf_fd);
        fs->pending_dmabuf_fd = -1;
    }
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

bool kms_bridge_init(hal_ctx_t *ctx) {
    if (!ctx) return false;
    ctx->bridge_listen_fd = -1;
    ctx->bridge_client_fd = -1;
    ctx->foreign_surfaces = (struct kms_foreign_surface *)calloc(
        KMS_MAX_FOREIGN_SURFACES, sizeof(struct kms_foreign_surface));
    if (!ctx->foreign_surfaces) return false;
    for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
        ctx->foreign_surfaces[i].pending_dmabuf_fd = -1;
        ctx->foreign_surfaces[i].shm_fd = -1;
    }

    const char *env_path = getenv("GENERIX_KMS_BRIDGE_SOCK");
    if (env_path && env_path[0] != '\0') {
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

    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) != 0 || listen(fd, 4) != 0) {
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
    kms_bridge_disconnect_client(ctx);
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

void kms_bridge_send_output_info(hal_ctx_t *ctx) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0) return;

    kms_k2b_output_info_t info;
    memset(&info, 0, sizeof(info));
    info.width = 1280u;
    info.height = 720u;
    info.refresh_mhz = 60000u;
    info.scale = 1.0f;

    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use && ctx->outputs[i].enabled) {
            info.width = ctx->outputs[i].width;
            info.height = ctx->outputs[i].height;
            info.refresh_mhz = ctx->outputs[i].refresh_mhz;
            info.scale = ctx->outputs[i].scale > 0.1f ? ctx->outputs[i].scale : 1.0f;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);

    kms_bridge_send_msg(cfd, KMS_K2B_OUTPUT_INFO, 0, &info, sizeof(info), -1);
}

void kms_bridge_disconnect_client(hal_ctx_t *ctx) {
    if (!ctx) return;
    hal_handle_t unmap_handles[KMS_MAX_FOREIGN_SURFACES];
    uint32_t unmap_count = 0;

    pthread_mutex_lock(&ctx->foreign_lock);
    if (ctx->bridge_client_fd >= 0) {
        close(ctx->bridge_client_fd);
        ctx->bridge_client_fd = -1;
    }
    ctx->bridge_wayland_display[0] = '\0';
    ctx->bridge_xwayland_display[0] = '\0';
    ctx->focused_foreign_bridge_id = 0;
    ctx->hovered_foreign_bridge_id = 0;

    if (ctx->foreign_surfaces) {
        for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
            struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
            if (fs->in_use && !fs->pending_destroy) {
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

void kms_bridge_accept(hal_ctx_t *ctx) {
    if (!ctx || ctx->bridge_listen_fd < 0) return;
    int cfd = accept(ctx->bridge_listen_fd, NULL, NULL);
    if (cfd < 0) return;
    set_nonblock_cloexec(cfd);

    if (ctx->bridge_client_fd >= 0) {
        kms_bridge_disconnect_client(ctx);
    }

    pthread_mutex_lock(&ctx->foreign_lock);
    ctx->bridge_client_fd = cfd;
    pthread_mutex_unlock(&ctx->foreign_lock);

    kms_bridge_send_output_info(ctx);
    kms_bridge_forward_xkb(ctx);
    pthread_mutex_lock(&ctx->input_lock);
    int xw_native = ctx->xw_scale_native;
    pthread_mutex_unlock(&ctx->input_lock);
    kms_bridge_forward_xwayland_scale(ctx, xw_native);
}

static void handle_bridge_msg(hal_ctx_t *ctx, const kms_bridge_hdr_t *hdr,
                              const uint8_t *payload, int recv_fd) {
    switch (hdr->kind) {
    case KMS_B2K_HELLO: {
        if (hdr->payload_len >= sizeof(kms_b2k_hello_t)) {
            const kms_b2k_hello_t *h = (const kms_b2k_hello_t *)payload;
            pthread_mutex_lock(&ctx->foreign_lock);
            snprintf(ctx->bridge_wayland_display, sizeof(ctx->bridge_wayland_display),
                     "%.*s", (int)sizeof(h->wayland_display), h->wayland_display);
            snprintf(ctx->bridge_xwayland_display, sizeof(ctx->bridge_xwayland_display),
                     "%.*s", (int)sizeof(h->xwayland_display), h->xwayland_display);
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
        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_bridge_id_locked(ctx, hdr->bridge_id);
        if (!fs) {
            for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
                if (!ctx->foreign_surfaces[i].in_use && !ctx->foreign_surfaces[i].pending_destroy) {
                    fs = &ctx->foreign_surfaces[i];
                    memset(fs, 0, sizeof(*fs));
                    fs->in_use = true;
                    fs->gen = ++ctx->foreign_gen;
                    fs->handle = kms_make_handle(fs->gen, i);
                    fs->bridge_id = hdr->bridge_id;
                    fs->pending_dmabuf_fd = -1;
                    fs->shm_fd = -1;
                    break;
                }
            }
        }
        if (fs) {
            handle = fs->handle;
            fs->buf_w = m->init_w;
            fs->buf_h = m->init_h;
            if (m->parent_bridge_id) {
                struct kms_foreign_surface *p = find_by_bridge_id_locked(ctx, m->parent_bridge_id);
                if (p) parent_h = p->handle;
            }
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (handle != HAL_HANDLE_NULL) {
            char app_id[129], title[257];
            snprintf(app_id, sizeof(app_id), "%.*s", (int)sizeof(m->app_id), m->app_id);
            snprintf(title,  sizeof(title),  "%.*s", (int)sizeof(m->title),  m->title);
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

        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_bridge_id_locked(ctx, hdr->bridge_id);
        hal_handle_t handle = fs ? fs->handle : HAL_HANDLE_NULL;
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (handle != HAL_HANDLE_NULL) {
            char app_id[129], title[257];
            snprintf(app_id, sizeof(app_id), "%.*s", (int)sizeof(m->app_id), m->app_id);
            snprintf(title,  sizeof(title),  "%.*s", (int)sizeof(m->title),  m->title);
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
        if (hdr->payload_len < sizeof(kms_b2k_commit_dmabuf_t) || recv_fd < 0) {
            if (recv_fd >= 0) close(recv_fd);
            break;
        }
        const kms_b2k_commit_dmabuf_t *c = (const kms_b2k_commit_dmabuf_t *)payload;
        bool emit_commit = false;
        hal_handle_t handle = HAL_HANDLE_NULL;

        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_bridge_id_locked(ctx, hdr->bridge_id);
        if (fs && c->width > 0 && c->height > 0) {
            if (fs->pending_dmabuf_fd >= 0) close(fs->pending_dmabuf_fd);
            fs->pending_dmabuf_fd = recv_fd;
            recv_fd = -1;
            fs->pending_dmabuf_w = c->width;
            fs->pending_dmabuf_h = c->height;
            fs->pending_dmabuf_fmt = c->drm_format;
            fs->pending_dmabuf_stride = c->stride;
            fs->pending_dmabuf_offset = c->offset;
            fs->pending_dmabuf_mod = c->modifier;
            fs->buffer_is_dmabuf = true;
            fs->buffer_opaque = false;
            fs->has_buffer = true;
            fs->dirty = true;
            if (fs->buf_w != c->width || fs->buf_h != c->height) {
                fs->buf_w = c->width;
                fs->buf_h = c->height;
                emit_commit = !fs->is_popup;
            }
            handle = fs->handle;
            atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        if (recv_fd >= 0) close(recv_fd);
        if (emit_commit && handle != HAL_HANDLE_NULL) {
            hal_event_t ev;
            memset(&ev, 0, sizeof(ev));
            ev.kind = HAL_EV_SURFACE_COMMIT;
            ev.time_ns = kms_monotonic_ns();
            ev.target = handle;
            ev.u.surface_commit.buf_w = c->width;
            ev.u.surface_commit.buf_h = c->height;
            ev.u.surface_commit.damage_x = c->damage_x;
            ev.u.surface_commit.damage_y = c->damage_y;
            ev.u.surface_commit.damage_w = c->damage_w;
            ev.u.surface_commit.damage_h = c->damage_h;
            kms_push_event(ctx, &ev);
        }
        break;
    }

    case KMS_B2K_SURFACE_COMMIT_SHM: {
        if (hdr->payload_len < sizeof(kms_b2k_commit_shm_t)) {
            if (recv_fd >= 0) close(recv_fd);
            break;
        }
        const kms_b2k_commit_shm_t *c = (const kms_b2k_commit_shm_t *)payload;
        bool emit_commit = false;
        hal_handle_t handle = HAL_HANDLE_NULL;

        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_bridge_id_locked(ctx, hdr->bridge_id);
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
                if (fs->buf_w != c->width || fs->buf_h != c->height) {
                    fs->buf_w = c->width;
                    fs->buf_h = c->height;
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
            ev.u.surface_commit.buf_w = c->width;
            ev.u.surface_commit.buf_h = c->height;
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
        struct kms_foreign_surface *fs = find_by_bridge_id_locked(ctx, hdr->bridge_id);
        if (fs) {
            handle = fs->handle;
            fs->pending_destroy = true;
            fs->has_buffer = false;
            fs->placed = false;
            release_surface_cpu_resources_locked(fs);
            if (ctx->focused_foreign_bridge_id == hdr->bridge_id) {
                ctx->focused_foreign_bridge_id = 0;
            }
            if (ctx->hovered_foreign_bridge_id == hdr->bridge_id) {
                ctx->hovered_foreign_bridge_id = 0;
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
        struct kms_foreign_surface *fs = find_by_bridge_id_locked(ctx, hdr->bridge_id);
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
        pthread_mutex_lock(&ctx->clip_lock);
        free(ctx->clip_data);
        ctx->clip_data = NULL;
        ctx->clip_data_len = 0;
        ctx->clip_mime[0] = '\0';
        if (len > 0) memcpy(ctx->clip_text, payload, len);
        ctx->clip_text[len] = '\0';
        ctx->clip_text_len = len;
        pthread_mutex_unlock(&ctx->clip_lock);
        break;
    }

    case KMS_B2K_POPUP_MAP: {
        if (recv_fd >= 0) close(recv_fd);
        if (hdr->payload_len < sizeof(kms_b2k_popup_map_t) || hdr->bridge_id == 0) break;
        const kms_b2k_popup_map_t *pm = (const kms_b2k_popup_map_t *)payload;

        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_bridge_id_locked(ctx, hdr->bridge_id);
        if (!fs) {
            for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
                if (!ctx->foreign_surfaces[i].in_use && !ctx->foreign_surfaces[i].pending_destroy) {
                    fs = &ctx->foreign_surfaces[i];
                    memset(fs, 0, sizeof(*fs));
                    fs->in_use = true;
                    fs->is_popup = true;
                    fs->gen = ++ctx->foreign_gen;
                    fs->handle = kms_make_handle(fs->gen, i);
                    fs->bridge_id = hdr->bridge_id;
                    fs->pending_dmabuf_fd = -1;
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
            if (pm->width > 0) fs->buf_w = pm->width;
            if (pm->height > 0) fs->buf_h = pm->height;
            atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
        }
        pthread_mutex_unlock(&ctx->foreign_lock);
        break;
    }

    case KMS_B2K_POPUP_UNMAP: {
        if (recv_fd >= 0) close(recv_fd);
        pthread_mutex_lock(&ctx->foreign_lock);
        struct kms_foreign_surface *fs = find_by_bridge_id_locked(ctx, hdr->bridge_id);
        if (fs && fs->is_popup) {
            fs->pending_destroy = true;
            fs->has_buffer = false;
            fs->placed = false;
            release_surface_cpu_resources_locked(fs);
            if (ctx->hovered_foreign_bridge_id == hdr->bridge_id) {
                ctx->hovered_foreign_bridge_id = 0;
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
        bool hovered = (ctx->hovered_foreign_bridge_id != 0u);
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

    default:
        if (recv_fd >= 0) close(recv_fd);
        break;
    }
}

void kms_bridge_dispatch_client(hal_ctx_t *ctx) {
    if (!ctx || ctx->bridge_client_fd < 0) return;
    static uint8_t rx_buf[65536];
    for (;;) {
        kms_bridge_hdr_t hdr;
        int recv_fd = -1;
        int rc = kms_bridge_recv_msg(ctx->bridge_client_fd, &hdr, rx_buf, sizeof(rx_buf), &recv_fd);
        if (rc == 1) {
            handle_bridge_msg(ctx, &hdr, rx_buf, recv_fd);
            continue;
        }
        if (rc == 0) {
            /* Bridge exited or was killed: fault-isolated teardown! */
            kms_bridge_disconnect_client(ctx);
            return;
        }
        if (errno == EAGAIN || errno == EWOULDBLOCK) {
            return;
        }
        kms_bridge_disconnect_client(ctx);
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
    int cfd = ctx->bridge_client_fd;
    struct kms_foreign_surface *fs = find_by_handle_locked(ctx, surface_id);
    uint32_t bid = fs ? fs->bridge_id : 0u;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_k2b_configure_t cfg = { width, height, state_flags };
    kms_bridge_send_msg(cfd, KMS_K2B_SURFACE_CONFIGURE, bid, &cfg, sizeof(cfg), -1);
}

void hal_surface_focus(hal_ctx_t *ctx, hal_handle_t seat_id, hal_handle_t surface_id) {
    (void)seat_id;
    if (!ctx) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    uint32_t bid = 0u;
    if (surface_id != HAL_HANDLE_NULL) {
        struct kms_foreign_surface *fs = find_by_handle_locked(ctx, surface_id);
        if (fs) bid = fs->bridge_id;
    }
    ctx->focused_foreign_bridge_id = bid;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0) return;

    kms_bridge_send_msg(cfd, KMS_K2B_SURFACE_FOCUS, bid, NULL, 0, -1);
}

void hal_surface_close(hal_ctx_t *ctx, hal_handle_t surface_id) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    struct kms_foreign_surface *fs = find_by_handle_locked(ctx, surface_id);
    uint32_t bid = fs ? fs->bridge_id : 0u;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_bridge_send_msg(cfd, KMS_K2B_SURFACE_CLOSE, bid, NULL, 0, -1);
}

int hal_tap_navigation_key(hal_ctx_t *ctx, hal_handle_t surface_id, uint32_t keysym) {
    if (!ctx) return -1;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    struct kms_foreign_surface *fs = find_by_handle_locked(ctx, surface_id);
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
    int cfd = ctx->bridge_client_fd;
    uint32_t bid = ctx->focused_foreign_bridge_id;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_k2b_input_key_t k = { keycode, keysym, modifiers, state };
    kms_bridge_send_msg(cfd, KMS_K2B_INPUT_KEY, bid, &k, sizeof(k), -1);
}

void kms_bridge_forward_pointer_motion(hal_ctx_t *ctx, float abs_x, float abs_y) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);

    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    if (cfd < 0 || !ctx->foreign_surfaces) {
        pthread_mutex_unlock(&ctx->foreign_lock);
        return;
    }

    uint32_t hit_bid = 0u;
    float sx = 0.0f, sy = 0.0f;
    if (!(grab & HAL_GRAB_POINTER)) {
        int32_t best_z = -1;
        for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
            struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
            if (!fs->in_use || fs->pending_destroy || !fs->placed) continue;
            if (fs->is_popup && (grab & HAL_HIDE_POPUPS)) continue;
            if (abs_x >= fs->place_x && abs_x < fs->place_x + fs->place_w &&
                abs_y >= fs->place_y && abs_y < fs->place_y + fs->place_h) {
                if ((int32_t)fs->place_z > best_z) {
                    best_z = (int32_t)fs->place_z;
                    hit_bid = fs->bridge_id;
                    sx = abs_x - fs->place_x;
                    sy = abs_y - fs->place_y;
                }
            }
        }
    }
    bool changed = (hit_bid != ctx->hovered_foreign_bridge_id);
    ctx->hovered_foreign_bridge_id = hit_bid;
    pthread_mutex_unlock(&ctx->foreign_lock);

    if (changed && hit_bid == 0u) {
        atomic_store_explicit(&ctx->pending_cursor_shape, HAL_CURSOR_DEFAULT, memory_order_release);
        atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
    }

    if (hit_bid != 0u || changed) {
        kms_k2b_pointer_motion_t pm = { sx, sy };
        kms_bridge_send_msg(cfd, KMS_K2B_INPUT_POINTER_MOTION, hit_bid, &pm, sizeof(pm), -1);
    }
}

void kms_bridge_forward_pointer_button(hal_ctx_t *ctx, uint32_t button, uint32_t state,
                                       uint32_t modifiers) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);
    if (grab & HAL_GRAB_POINTER) return;
    if (button == BTN_RIGHT && (modifiers & KMS_MOD_LOGO)) return;

    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    uint32_t bid = ctx->hovered_foreign_bridge_id;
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

    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    uint32_t bid = ctx->hovered_foreign_bridge_id;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0 || bid == 0u) return;

    kms_k2b_pointer_axis_t pa = { source, discrete, dx, dy };
    kms_bridge_send_msg(cfd, KMS_K2B_INPUT_POINTER_AXIS, bid, &pa, sizeof(pa), -1);
}

void kms_bridge_forward_clipboard_text(hal_ctx_t *ctx, const char *utf8, uint32_t len) {
    if (!ctx || (!utf8 && len > 0)) return;
    if (len > KMS_BRIDGE_MAX_CLIP) len = KMS_BRIDGE_MAX_CLIP;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0) return;

    kms_bridge_send_msg(cfd, KMS_K2B_CLIPBOARD_TEXT, 0, utf8, len, -1);
}

void kms_bridge_forward_clipboard_data(hal_ctx_t *ctx, const char *mime,
                                       const uint8_t *data, uint32_t len) {
    if (!ctx || !mime || mime[0] == '\0' || (!data && len > 0)) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0) return;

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
    kms_bridge_send_msg(cfd, KMS_K2B_CLIPBOARD_DATA, 0, &cd, sizeof(cd), fd);
    if (fd >= 0) close(fd);
}

void kms_bridge_forward_xkb(hal_ctx_t *ctx) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    pthread_mutex_unlock(&ctx->foreign_lock);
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

void kms_bridge_forward_xwayland_scale(hal_ctx_t *ctx, int native_p) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    int cfd = ctx->bridge_client_fd;
    pthread_mutex_unlock(&ctx->foreign_lock);
    if (cfd < 0) return;

    kms_k2b_xwayland_scale_t xs = { native_p ? 1 : 0 };
    kms_bridge_send_msg(cfd, KMS_K2B_XWAYLAND_SCALE, 0, &xs, sizeof(xs), -1);
}

const char *hal_kms_get_bridge_socket(hal_ctx_t *ctx) {
    return ctx ? ctx->bridge_sock_path : "";
}
