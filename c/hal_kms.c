/*
 * c/hal_kms.c — Core DRM/KMS + GBM + libseat + udev lifecycle and C11 HAL ABI v1
 * entrypoints for build/libhal_kms.so.
 *
 * ZERO Wayland / ZERO wlroots dependencies.
 *   - Bare-metal mode (cfg->headless_p == 0): libseat + libdrm + libgbm + EGL/GLES
 *     scanout + page flip + VRR + hardware DRM cursor + udev hotplug + libinput.
 *   - Headless mode (cfg->headless_p != 0): surfaceless EGL offscreen FBO scanout
 *     exercising the exact same GLES compositor and Tier 0 GPU-UI shader pipeline.
 */

#include "hal_kms_priv.h"

#include <errno.h>
#include <fcntl.h>
#include <fenv.h>
#include <math.h>
#include <poll.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <unistd.h>

/* --------------------------------------------------------------------------
 * libseat fd -> dev_id tracking table
 * -------------------------------------------------------------------------- */
#define KMS_MAX_SEAT_DEVS 128u
struct kms_seat_dev_entry {
    int fd;
    int dev_id;
};
static pthread_mutex_t g_seat_dev_lock = PTHREAD_MUTEX_INITIALIZER;
static struct kms_seat_dev_entry g_seat_devs[KMS_MAX_SEAT_DEVS];

static void seat_dev_table_reset(void) {
    pthread_mutex_lock(&g_seat_dev_lock);
    for (uint32_t i = 0; i < KMS_MAX_SEAT_DEVS; i++) {
        g_seat_devs[i].fd = -1;
        g_seat_devs[i].dev_id = -1;
    }
    pthread_mutex_unlock(&g_seat_dev_lock);
}

int kms_seat_open_dev(hal_ctx_t *ctx, const char *path) {
    if (!ctx || !ctx->seat || !path) {
        errno = EINVAL;
        return -1;
    }
    int fd = -1;
    int dev_id = libseat_open_device(ctx->seat, path, &fd);
    if (dev_id < 0 || fd < 0) {
        return -1;
    }
    pthread_mutex_lock(&g_seat_dev_lock);
    for (uint32_t i = 0; i < KMS_MAX_SEAT_DEVS; i++) {
        if (g_seat_devs[i].fd < 0) {
            g_seat_devs[i].fd = fd;
            g_seat_devs[i].dev_id = dev_id;
            break;
        }
    }
    pthread_mutex_unlock(&g_seat_dev_lock);
    return fd;
}

void kms_seat_close_dev(hal_ctx_t *ctx, int fd) {
    if (fd < 0) return;
    int dev_id = -1;
    pthread_mutex_lock(&g_seat_dev_lock);
    for (uint32_t i = 0; i < KMS_MAX_SEAT_DEVS; i++) {
        if (g_seat_devs[i].fd == fd) {
            dev_id = g_seat_devs[i].dev_id;
            g_seat_devs[i].fd = -1;
            g_seat_devs[i].dev_id = -1;
            break;
        }
    }
    pthread_mutex_unlock(&g_seat_dev_lock);
    if (ctx && ctx->seat && dev_id >= 0) {
        libseat_close_device(ctx->seat, dev_id);
    }
    close(fd);
}

/* --------------------------------------------------------------------------
 * Event ring + wake helpers
 * -------------------------------------------------------------------------- */
static void notify_fd(int fd) {
    if (fd < 0) return;
    uint64_t one = 1;
    ssize_t r;
    do { r = write(fd, &one, sizeof(one)); } while (r < 0 && errno == EINTR);
    (void)r;
}

static void drain_fd(int fd) {
    if (fd < 0) return;
    uint64_t val = 0;
    ssize_t r;
    do { r = read(fd, &val, sizeof(val)); } while (r < 0 && errno == EINTR);
    (void)r;
}

void kms_wake_render_thread(hal_ctx_t *ctx) {
    if (ctx) notify_fd(ctx->cmd_fd);
}

void kms_ring_push_string(hal_ctx_t *ctx, const char *s, uint32_t *out_off, uint32_t *out_len) {
    if (!ctx || !out_off || !out_len) return;
    if (!s || s[0] == '\0') {
        *out_off = 0;
        *out_len = 0;
        return;
    }
    hal_event_ring_t *ring = &ctx->ring;
    size_t max_len = HAL_STRING_ARENA_SIZE - 1u;
    size_t len = strnlen(s, max_len);
    if (len == max_len && (((unsigned char)s[len]) & 0xC0u) == 0x80u) {
        while (len > 0 && (((unsigned char)s[len - 1u]) & 0xC0u) == 0x80u) len--;
        if (len > 0) len--;
    }
    uint32_t pos = atomic_load_explicit(&ring->str_write_pos, memory_order_relaxed);
    uint32_t need = (uint32_t)len + 1u;
    if (pos >= HAL_STRING_ARENA_SIZE || need > HAL_STRING_ARENA_SIZE - pos) {
        pos = 0;
    }
    memcpy(&ring->strings[pos], s, len);
    ring->strings[pos + len] = '\0';
    uint32_t next_pos = pos + need;
    if (next_pos >= HAL_STRING_ARENA_SIZE) next_pos = 0;
    atomic_store_explicit(&ring->str_write_pos, next_pos, memory_order_release);
    *out_off = pos;
    *out_len = (uint32_t)len;
}

void kms_push_event(hal_ctx_t *ctx, const hal_event_t *ev) {
    if (!ctx || !ev) return;
    hal_event_ring_t *ring = &ctx->ring;
    uint32_t w = atomic_load_explicit(&ring->write_idx, memory_order_relaxed);
    uint32_t r = atomic_load_explicit(&ring->read_idx, memory_order_acquire);
    if ((w - r) >= HAL_EVENT_RING_CAPACITY) {
        atomic_fetch_add_explicit(&ring->dropped_events, 1, memory_order_relaxed);
        return;
    }
    ring->events[w & HAL_EVENT_RING_MASK] = *ev;
    atomic_store_explicit(&ring->write_idx, w + 1u, memory_order_release);
    notify_fd(ctx->wake_fd);
}

static void emit_output_event(hal_ctx_t *ctx, hal_event_kind_t kind, struct kms_output *out) {
    uint32_t lw = 0, lh = 0;
    kms_output_logical_size(out, &lw, &lh);
    hal_event_t ev;
    memset(&ev, 0, sizeof(ev));
    ev.kind = kind;
    ev.time_ns = kms_monotonic_ns();
    ev.target = out->handle;
    ev.u.output.x = out->x;
    ev.u.output.y = out->y;
    ev.u.output.width = lw;
    ev.u.output.height = lh;
    ev.u.output.refresh_mhz = out->refresh_mhz;
    float sc = out->scale > 0.1f ? out->scale : 1.0f;
    ev.u.output.scale_fp = (uint32_t)lroundf(sc * 65536.0f);
    out->announced = (kind != HAL_EV_OUTPUT_REMOVED);
    kms_push_event(ctx, &ev);
}

void kms_get_desktop_bounds(hal_ctx_t *ctx, float *min_x, float *min_y,
                            float *max_x, float *max_y) {
    bool found = false;
    float x0 = 0.0f, y0 = 0.0f, x1 = 1280.0f, y1 = 720.0f;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use || !o->enabled) continue;
        uint32_t lw = 0, lh = 0;
        kms_output_logical_size(o, &lw, &lh);
        float ox0 = (float)o->x;
        float oy0 = (float)o->y;
        float ox1 = ox0 + (float)lw;
        float oy1 = oy0 + (float)lh;
        if (!found) {
            x0 = ox0; y0 = oy0; x1 = ox1; y1 = oy1;
            found = true;
        } else {
            if (ox0 < x0) x0 = ox0;
            if (oy0 < y0) y0 = oy0;
            if (ox1 > x1) x1 = ox1;
            if (oy1 > y1) y1 = oy1;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    if (min_x) *min_x = x0;
    if (min_y) *min_y = y0;
    if (max_x) *max_x = x1;
    if (max_y) *max_y = y1;
}

/* --------------------------------------------------------------------------
 * Synchronous Lisp -> render thread GL request mailbox
 * -------------------------------------------------------------------------- */
bool kms_gl_submit_req(hal_ctx_t *ctx, struct kms_gl_req *req) {
    if (!ctx || !req) return false;
    req->done = false;
    pthread_mutex_lock(&ctx->gl_lock);
    if (!ctx->gl_online) {
        pthread_mutex_unlock(&ctx->gl_lock);
        return false;
    }
    while (ctx->gl_req != NULL && ctx->gl_online) {
        pthread_cond_wait(&ctx->gl_cond, &ctx->gl_lock);
    }
    if (!ctx->gl_online) {
        pthread_mutex_unlock(&ctx->gl_lock);
        return false;
    }
    ctx->gl_req = req;
    kms_wake_render_thread(ctx);
    while (!req->done && ctx->gl_online) {
        pthread_cond_wait(&ctx->gl_cond, &ctx->gl_lock);
    }
    if (ctx->gl_req == req) ctx->gl_req = NULL;
    pthread_cond_broadcast(&ctx->gl_cond);
    pthread_mutex_unlock(&ctx->gl_lock);
    return req->done;
}

static void service_gl_req(hal_ctx_t *ctx) {
    pthread_mutex_lock(&ctx->gl_lock);
    struct kms_gl_req *req = ctx->gl_req;
    if (!req || req->done) {
        pthread_mutex_unlock(&ctx->gl_lock);
        return;
    }
    pthread_mutex_unlock(&ctx->gl_lock);

    kms_gl_exec_req(ctx, req);

    pthread_mutex_lock(&ctx->gl_lock);
    req->done = true;
    ctx->gl_req = NULL;
    pthread_cond_broadcast(&ctx->gl_cond);
    pthread_mutex_unlock(&ctx->gl_lock);
}

/* --------------------------------------------------------------------------
 * DRM/KMS bare-metal helpers (scanout, page flip, VRR, HW cursor, hotplug)
 * -------------------------------------------------------------------------- */
static const char *connector_type_str(uint32_t type) {
    switch (type) {
    case DRM_MODE_CONNECTOR_VGA:         return "VGA";
    case DRM_MODE_CONNECTOR_DVII:        return "DVI-I";
    case DRM_MODE_CONNECTOR_DVID:        return "DVI-D";
    case DRM_MODE_CONNECTOR_DVIA:        return "DVI-A";
    case DRM_MODE_CONNECTOR_HDMIA:       return "HDMI-A";
    case DRM_MODE_CONNECTOR_HDMIB:       return "HDMI-B";
    case DRM_MODE_CONNECTOR_DisplayPort: return "DP";
    case DRM_MODE_CONNECTOR_eDP:         return "eDP";
    case DRM_MODE_CONNECTOR_DSI:         return "DSI";
    case DRM_MODE_CONNECTOR_VIRTUAL:     return "Virtual";
    default:                             return "DRM";
    }
}

static uint32_t mode_refresh_mhz(const drmModeModeInfo *m) {
    if (!m || m->htotal == 0 || m->vtotal == 0) return 60000u;
    uint64_t num = (uint64_t)m->clock * 1000000ULL;
    uint64_t den = (uint64_t)m->htotal * (uint64_t)m->vtotal;
    if (m->flags & DRM_MODE_FLAG_INTERLACE) num *= 2ULL;
    if (m->flags & DRM_MODE_FLAG_DBLSCAN)   den *= 2ULL;
    return den ? (uint32_t)(num / den) : 60000u;
}

static void kms_fb_destroy_cb(struct gbm_bo *bo, void *data) {
    (void)bo;
    struct kms_fb *fb = (struct kms_fb *)data;
    if (fb) {
        if (fb->fb_id) drmModeRmFB(fb->drm_fd, fb->fb_id);
        free(fb);
    }
}

static struct kms_fb *kms_fb_from_bo(int drm_fd, struct gbm_bo *bo) {
    struct kms_fb *fb = (struct kms_fb *)gbm_bo_get_user_data(bo);
    if (fb) return fb;
    fb = (struct kms_fb *)calloc(1, sizeof(*fb));
    if (!fb) return NULL;
    fb->drm_fd = drm_fd;
    uint32_t w = gbm_bo_get_width(bo);
    uint32_t h = gbm_bo_get_height(bo);
    uint32_t stride = gbm_bo_get_stride(bo);
    uint32_t handle = gbm_bo_get_handle(bo).u32;
    if (drmModeAddFB(drm_fd, w, h, 24, 32, stride, handle, &fb->fb_id) != 0) {
        free(fb);
        return NULL;
    }
    gbm_bo_set_user_data(bo, fb, kms_fb_destroy_cb);
    return fb;
}

static void copy_edid_text(char *dst, size_t cap, const uint8_t *src, size_t n) {
    if (!dst || cap == 0) return;
    size_t len = 0;
    for (size_t i = 0; i < n && len + 1u < cap; i++) {
        uint8_t c = src[i];
        if (c == 0x0A || c == 0x00) break;
        if (c >= 0x20 && c <= 0x7E) dst[len++] = (char)c;
    }
    while (len > 0 && dst[len - 1u] == ' ') len--;
    dst[len] = '\0';
}

static void parse_edid_blob(const uint8_t *edid, size_t len, struct kms_output *out) {
    if (!edid || len < 128u || !out) return;
    static const uint8_t k_hdr[8] = { 0x00, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x00 };
    if (memcmp(edid, k_hdr, 8u) != 0) return;

    /* 3-letter PNP manufacturer ID in bytes 8..9 */
    uint16_t mfg = ((uint16_t)edid[8] << 8) | (uint16_t)edid[9];
    char pnp[4];
    pnp[0] = (char)(((mfg >> 10) & 0x1Fu) + 'A' - 1u);
    pnp[1] = (char)(((mfg >>  5) & 0x1Fu) + 'A' - 1u);
    pnp[2] = (char)(((mfg >>  0) & 0x1Fu) + 'A' - 1u);
    pnp[3] = '\0';
    if (pnp[0] >= 'A' && pnp[0] <= 'Z' &&
        pnp[1] >= 'A' && pnp[1] <= 'Z' &&
        pnp[2] >= 'A' && pnp[2] <= 'Z') {
        snprintf(out->make, sizeof(out->make), "%s", pnp);
    }

    char parsed_model[64] = "";
    char parsed_serial[64] = "";
    for (size_t off = 54u; off <= 108u; off += 18u) {
        const uint8_t *d = edid + off;
        if (d[0] == 0 && d[1] == 0 && d[2] == 0) {
            if (d[3] == 0xFC && parsed_model[0] == '\0') {
                copy_edid_text(parsed_model, sizeof(parsed_model), d + 5, 13u);
            } else if (d[3] == 0xFF && parsed_serial[0] == '\0') {
                copy_edid_text(parsed_serial, sizeof(parsed_serial), d + 5, 13u);
            }
        }
    }
    if (parsed_model[0] != '\0') {
        snprintf(out->model, sizeof(out->model), "%s", parsed_model);
    }
    if (parsed_serial[0] != '\0') {
        snprintf(out->serial, sizeof(out->serial), "%s", parsed_serial);
    } else {
        uint32_t num_ser = (uint32_t)edid[12] | ((uint32_t)edid[13] << 8) |
                           ((uint32_t)edid[14] << 16) | ((uint32_t)edid[15] << 24);
        if (num_ser != 0u) {
            snprintf(out->serial, sizeof(out->serial), "%08X", num_ser);
        }
    }
}

static void probe_connector_edid(int drm_fd, uint32_t conn_id, struct kms_output *out) {
    out->dpms_prop_id = 0;
    drmModeObjectPropertiesPtr props =
        drmModeObjectGetProperties(drm_fd, conn_id, DRM_MODE_OBJECT_CONNECTOR);
    if (!props) return;
    for (uint32_t i = 0; i < props->count_props; i++) {
        drmModePropertyPtr p = drmModeGetProperty(drm_fd, props->props[i]);
        if (!p) continue;
        if (strcmp(p->name, "EDID") == 0 && props->prop_values[i] != 0) {
            drmModePropertyBlobPtr blob =
                drmModeGetPropertyBlob(drm_fd, (uint32_t)props->prop_values[i]);
            if (blob) {
                if (blob->data && blob->length >= 128u) {
                    parse_edid_blob((const uint8_t *)blob->data, (size_t)blob->length, out);
                }
                drmModeFreePropertyBlob(blob);
            }
        } else if (strcmp(p->name, "DPMS") == 0) {
            out->dpms_prop_id = p->prop_id;
        }
        drmModeFreeProperty(p);
    }
    drmModeFreeObjectProperties(props);
}

static void probe_crtc_vrr(int drm_fd, struct kms_output *out) {
    out->vrr_supported = false;
    out->vrr_prop_id = 0;
    drmModeObjectPropertiesPtr props =
        drmModeObjectGetProperties(drm_fd, out->crtc_id, DRM_MODE_OBJECT_CRTC);
    if (!props) return;
    for (uint32_t i = 0; i < props->count_props; i++) {
        drmModePropertyPtr p = drmModeGetProperty(drm_fd, props->props[i]);
        if (!p) continue;
        if (strcmp(p->name, "VRR_ENABLED") == 0) {
            out->vrr_prop_id = p->prop_id;
            out->vrr_supported = true;
            drmModeFreeProperty(p);
            break;
        }
        drmModeFreeProperty(p);
    }
    drmModeFreeObjectProperties(props);
}

static void destroy_output_resources(hal_ctx_t *ctx, struct kms_output *out) {
    if (ctx->cfg.headless_p) {
        kms_gl_destroy_headless_output(ctx, out);
        return;
    }
    if (out->saved_crtc && ctx->drm_fd >= 0 && atomic_load(&ctx->seat_active)) {
        drmModeSetCrtc(ctx->drm_fd, out->saved_crtc->crtc_id,
                       out->saved_crtc->buffer_id,
                       out->saved_crtc->x, out->saved_crtc->y,
                       &out->conn_id, 1, &out->saved_crtc->mode);
        drmModeSetCursor(ctx->drm_fd, out->crtc_id, 0, 0, 0);
    }
    if (out->saved_crtc) {
        drmModeFreeCrtc(out->saved_crtc);
        out->saved_crtc = NULL;
    }
    if (out->cursor_bo) {
        gbm_bo_destroy(out->cursor_bo);
        out->cursor_bo = NULL;
    }
    if (out->egl_surf != EGL_NO_SURFACE) {
        if (ctx->egl_dpy != EGL_NO_DISPLAY && ctx->egl_ctx != EGL_NO_CONTEXT) {
            eglMakeCurrent(ctx->egl_dpy, out->egl_surf, out->egl_surf, ctx->egl_ctx);
            kms_gl_destroy_output_postprocess(ctx, out);
        }
        eglMakeCurrent(ctx->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, EGL_NO_CONTEXT);
        eglDestroySurface(ctx->egl_dpy, out->egl_surf);
        out->egl_surf = EGL_NO_SURFACE;
    } else if (ctx->egl_dpy != EGL_NO_DISPLAY && ctx->egl_ctx != EGL_NO_CONTEXT) {
        eglMakeCurrent(ctx->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, ctx->egl_ctx);
        kms_gl_destroy_output_postprocess(ctx, out);
    }
    if (out->gbm_surf) {
        if (out->cur_bo)  { gbm_surface_release_buffer(out->gbm_surf, out->cur_bo);  out->cur_bo = NULL; }
        if (out->next_bo) { gbm_surface_release_buffer(out->gbm_surf, out->next_bo); out->next_bo = NULL; }
        gbm_surface_destroy(out->gbm_surf);
        out->gbm_surf = NULL;
    }
}

static bool create_drm_output_surface(hal_ctx_t *ctx, struct kms_output *out) {
    uint32_t fmt = ctx->gbm_format ? ctx->gbm_format : GBM_FORMAT_XRGB8888;
    out->gbm_surf = gbm_surface_create(ctx->gbm_dev, out->width, out->height,
                                       fmt,
                                       GBM_BO_USE_SCANOUT | GBM_BO_USE_RENDERING);
    if (!out->gbm_surf) {
        fprintf(stderr, "[hal_kms] gbm_surface_create(%ux%u, fmt=0x%x) failed\n",
                out->width, out->height, fmt);
        return false;
    }
    out->egl_surf = kms_gl_create_window_surface(ctx, out->gbm_surf);
    if (out->egl_surf == EGL_NO_SURFACE) {
        fprintf(stderr, "[hal_kms] eglCreateWindowSurface failed: 0x%x (fmt=0x%x)\n",
                eglGetError(), fmt);
        gbm_surface_destroy(out->gbm_surf);
        out->gbm_surf = NULL;
        return false;
    }
    out->cursor_bo = gbm_bo_create(ctx->gbm_dev, 64, 64, GBM_FORMAT_ARGB8888,
                                   GBM_BO_USE_CURSOR | GBM_BO_USE_WRITE);
    if (out->cursor_bo) {
        out->cursor_shape = HAL_CURSOR_DEFAULT;
        out->cursor_scale = out->scale > 0.1f ? out->scale : 1.0f;
        kms_cursor_render_bo(out->cursor_bo, out->cursor_shape, out->cursor_scale);
    }
    out->modeset_done = false;
    out->flip_pending = false;
    return true;
}

static bool recreate_drm_output_surface(hal_ctx_t *ctx, struct kms_output *out) {
    if (out->egl_surf != EGL_NO_SURFACE) {
        if (ctx->egl_dpy != EGL_NO_DISPLAY && ctx->egl_ctx != EGL_NO_CONTEXT) {
            eglMakeCurrent(ctx->egl_dpy, out->egl_surf, out->egl_surf, ctx->egl_ctx);
            kms_gl_destroy_output_postprocess(ctx, out);
        }
        eglMakeCurrent(ctx->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, EGL_NO_CONTEXT);
        eglDestroySurface(ctx->egl_dpy, out->egl_surf);
        out->egl_surf = EGL_NO_SURFACE;
    } else if (ctx->egl_dpy != EGL_NO_DISPLAY && ctx->egl_ctx != EGL_NO_CONTEXT) {
        eglMakeCurrent(ctx->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, ctx->egl_ctx);
        kms_gl_destroy_output_postprocess(ctx, out);
    }
    if (out->gbm_surf) {
        if (out->cur_bo)  { gbm_surface_release_buffer(out->gbm_surf, out->cur_bo);  out->cur_bo = NULL; }
        if (out->next_bo) { gbm_surface_release_buffer(out->gbm_surf, out->next_bo); out->next_bo = NULL; }
        gbm_surface_destroy(out->gbm_surf);
        out->gbm_surf = NULL;
    }
    uint32_t fmt = ctx->gbm_format ? ctx->gbm_format : GBM_FORMAT_XRGB8888;
    out->gbm_surf = gbm_surface_create(ctx->gbm_dev, out->width, out->height,
                                       fmt,
                                       GBM_BO_USE_SCANOUT | GBM_BO_USE_RENDERING);
    if (!out->gbm_surf) return false;
    out->egl_surf = kms_gl_create_window_surface(ctx, out->gbm_surf);
    if (out->egl_surf == EGL_NO_SURFACE) {
        gbm_surface_destroy(out->gbm_surf);
        out->gbm_surf = NULL;
        return false;
    }
    out->modeset_done = false;
    out->flip_pending = false;
    return true;
}

static bool kms_open_drm(hal_ctx_t *ctx) {
    char path[64];
    for (int i = 0; i < 8; i++) {
        snprintf(path, sizeof(path), "/dev/dri/card%d", i);
        int fd = kms_seat_open_dev(ctx, path);
        if (fd < 0) continue;
        drmModeResPtr res = drmModeGetResources(fd);
        if (res && res->count_connectors > 0 && res->count_crtcs > 0) {
            drmModeFreeResources(res);
            ctx->drm_fd = fd;
            ctx->gbm_dev = gbm_create_device(fd);
            if (ctx->gbm_dev) {
                fprintf(stderr, "[hal_kms] Opened KMS device %s\n", path);
                return true;
            }
            kms_seat_close_dev(ctx, fd);
            ctx->drm_fd = -1;
            continue;
        }
        if (res) drmModeFreeResources(res);
        kms_seat_close_dev(ctx, fd);
    }
    fprintf(stderr, "[hal_kms] No usable DRM/KMS /dev/dri/card* found\n");
    return false;
}

static void kms_scan_outputs(hal_ctx_t *ctx) {
    drmModeResPtr res = drmModeGetResources(ctx->drm_fd);
    if (!res) return;

    uint32_t used_crtc_mask = 0u;
    int32_t next_x = 0;

    pthread_mutex_lock(&ctx->out_lock);
    for (int ci = 0; ci < res->count_connectors; ci++) {
        drmModeConnectorPtr conn = drmModeGetConnector(ctx->drm_fd, res->connectors[ci]);
        if (!conn) continue;
        if (conn->connection != DRM_MODE_CONNECTED || conn->count_modes == 0) {
            drmModeFreeConnector(conn);
            continue;
        }

        /* Find free CRTC compatible with this connector's encoders. */
        uint32_t chosen_crtc = 0u;
        if (conn->encoder_id) {
            drmModeEncoderPtr enc = drmModeGetEncoder(ctx->drm_fd, conn->encoder_id);
            if (enc) {
                if (enc->crtc_id) {
                    for (int k = 0; k < res->count_crtcs; k++) {
                        if (res->crtcs[k] == enc->crtc_id && !(used_crtc_mask & (1u << k))) {
                            chosen_crtc = enc->crtc_id;
                            used_crtc_mask |= (1u << k);
                            break;
                        }
                    }
                }
                drmModeFreeEncoder(enc);
            }
        }
        if (!chosen_crtc) {
            for (int ei = 0; ei < conn->count_encoders && !chosen_crtc; ei++) {
                drmModeEncoderPtr enc = drmModeGetEncoder(ctx->drm_fd, conn->encoders[ei]);
                if (!enc) continue;
                for (int k = 0; k < res->count_crtcs; k++) {
                    if ((enc->possible_crtcs & (1u << k)) && !(used_crtc_mask & (1u << k))) {
                        chosen_crtc = res->crtcs[k];
                        used_crtc_mask |= (1u << k);
                        break;
                    }
                }
                drmModeFreeEncoder(enc);
            }
        }
        if (!chosen_crtc) {
            drmModeFreeConnector(conn);
            continue;
        }

        /* Allocate output slot */
        uint32_t slot_idx = UINT32_MAX;
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            if (!ctx->outputs[i].in_use) { slot_idx = i; break; }
        }
        if (slot_idx == UINT32_MAX) {
            drmModeFreeConnector(conn);
            break;
        }

        /* Pick preferred mode (or highest-resolution mode if none flagged) */
        int best_mi = 0;
        for (int mi = 0; mi < conn->count_modes; mi++) {
            if (conn->modes[mi].type & DRM_MODE_TYPE_PREFERRED) {
                best_mi = mi;
                break;
            }
        }
        drmModeModeInfo chosen_mode = conn->modes[best_mi];

        struct kms_output *out = &ctx->outputs[slot_idx];
        memset(out, 0, sizeof(*out));
        out->in_use = true;
        out->enabled = true;
        out->dpms_on = true;
        out->use_sw_cursor = ctx->sw_cursor_forced;
        out->gen = ++ctx->output_gen;
        out->handle = kms_make_handle(out->gen, slot_idx);
        out->conn_id = conn->connector_id;
        out->crtc_id = chosen_crtc;
        out->mode = chosen_mode;
        out->saved_crtc = drmModeGetCrtc(ctx->drm_fd, chosen_crtc);
        out->x = next_x;
        out->y = 0;
        out->width = chosen_mode.hdisplay;
        out->height = chosen_mode.vdisplay;
        out->refresh_mhz = mode_refresh_mhz(&chosen_mode);
        out->scale = 1.0f;
        out->transform = 0u;
        out->egl_surf = EGL_NO_SURFACE;
        snprintf(out->name, sizeof(out->name), "%s-%u",
                 connector_type_str(conn->connector_type), conn->connector_type_id);
        snprintf(out->make, sizeof(out->make), "DRM");
        memcpy(out->model, out->name, sizeof(out->model));
        out->serial[0] = '\0';
        probe_connector_edid(ctx->drm_fd, conn->connector_id, out);

        uint32_t mc = (uint32_t)conn->count_modes;
        if (mc > KMS_MAX_MODES_CACHE) mc = KMS_MAX_MODES_CACHE;
        out->mode_count = mc;
        for (uint32_t mi = 0; mi < mc; mi++) {
            out->drm_modes[mi] = conn->modes[mi];
            out->modes[mi].width = conn->modes[mi].hdisplay;
            out->modes[mi].height = conn->modes[mi].vdisplay;
            out->modes[mi].refresh_mhz = (int32_t)mode_refresh_mhz(&conn->modes[mi]);
            out->modes[mi].preferred = (conn->modes[mi].type & DRM_MODE_TYPE_PREFERRED) ? 1 : 0;
        }

        probe_crtc_vrr(ctx->drm_fd, out);
        if (!create_drm_output_surface(ctx, out)) {
            out->in_use = false;
            drmModeFreeConnector(conn);
            continue;
        }
        uint32_t lw = 0, lh = 0;
        kms_output_logical_size(out, &lw, &lh);
        next_x += (int32_t)lw;
        emit_output_event(ctx, HAL_EV_OUTPUT_ADDED, out);
        drmModeFreeConnector(conn);
    }
    pthread_mutex_unlock(&ctx->out_lock);
    drmModeFreeResources(res);
}

static void kms_rescan_outputs(hal_ctx_t *ctx) {
    if (!ctx || ctx->cfg.headless_p || ctx->drm_fd < 0 || !atomic_load(&ctx->seat_active)) return;
    drmModeResPtr res = drmModeGetResources(ctx->drm_fd);
    if (!res) return;

    bool changed = false;
    pthread_mutex_lock(&ctx->out_lock);

    /* 1. Detect unplugged connectors and tear them down cleanly. */
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use) continue;
        bool still_connected = false;
        for (int ci = 0; ci < res->count_connectors; ci++) {
            if (res->connectors[ci] == o->conn_id) {
                drmModeConnectorPtr conn = drmModeGetConnector(ctx->drm_fd, res->connectors[ci]);
                if (conn) {
                    still_connected = (conn->connection == DRM_MODE_CONNECTED && conn->count_modes > 0);
                    drmModeFreeConnector(conn);
                }
                break;
            }
        }
        if (!still_connected) {
            if (o->announced) emit_output_event(ctx, HAL_EV_OUTPUT_REMOVED, o);
            destroy_output_resources(ctx, o);
            o->in_use = false;
            changed = true;
        }
    }

    /* Compute active CRTC bitmask and rightmost logical X edge. */
    uint32_t used_crtc_mask = 0u;
    int32_t next_x = 0;
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use) continue;
        for (int k = 0; k < res->count_crtcs; k++) {
            if (res->crtcs[k] == o->crtc_id) used_crtc_mask |= (1u << k);
        }
        if (o->enabled) {
            uint32_t lw = 0, lh = 0;
            kms_output_logical_size(o, &lw, &lh);
            int32_t right = o->x + (int32_t)lw;
            if (right > next_x) next_x = right;
        }
    }

    /* 2. Detect newly hotplugged connectors. */
    for (int ci = 0; ci < res->count_connectors; ci++) {
        uint32_t cid = res->connectors[ci];
        bool already = false;
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use && ctx->outputs[i].conn_id == cid) {
                already = true;
                break;
            }
        }
        if (already) continue;

        drmModeConnectorPtr conn = drmModeGetConnector(ctx->drm_fd, cid);
        if (!conn) continue;
        if (conn->connection != DRM_MODE_CONNECTED || conn->count_modes == 0) {
            drmModeFreeConnector(conn);
            continue;
        }

        uint32_t chosen_crtc = 0u;
        for (int ei = 0; ei < conn->count_encoders && !chosen_crtc; ei++) {
            drmModeEncoderPtr enc = drmModeGetEncoder(ctx->drm_fd, conn->encoders[ei]);
            if (!enc) continue;
            for (int k = 0; k < res->count_crtcs; k++) {
                if ((enc->possible_crtcs & (1u << k)) && !(used_crtc_mask & (1u << k))) {
                    chosen_crtc = res->crtcs[k];
                    used_crtc_mask |= (1u << k);
                    break;
                }
            }
            drmModeFreeEncoder(enc);
        }
        if (!chosen_crtc) {
            drmModeFreeConnector(conn);
            continue;
        }

        uint32_t slot_idx = UINT32_MAX;
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            if (!ctx->outputs[i].in_use) { slot_idx = i; break; }
        }
        if (slot_idx == UINT32_MAX) {
            drmModeFreeConnector(conn);
            break;
        }

        int best_mi = 0;
        for (int mi = 0; mi < conn->count_modes; mi++) {
            if (conn->modes[mi].type & DRM_MODE_TYPE_PREFERRED) { best_mi = mi; break; }
        }
        drmModeModeInfo chosen_mode = conn->modes[best_mi];

        struct kms_output *out = &ctx->outputs[slot_idx];
        memset(out, 0, sizeof(*out));
        out->in_use = true;
        out->enabled = true;
        out->dpms_on = true;
        out->use_sw_cursor = ctx->sw_cursor_forced;
        out->gen = ++ctx->output_gen;
        out->handle = kms_make_handle(out->gen, slot_idx);
        out->conn_id = conn->connector_id;
        out->crtc_id = chosen_crtc;
        out->mode = chosen_mode;
        out->saved_crtc = drmModeGetCrtc(ctx->drm_fd, chosen_crtc);
        out->x = next_x;
        out->y = 0;
        out->width = chosen_mode.hdisplay;
        out->height = chosen_mode.vdisplay;
        out->refresh_mhz = mode_refresh_mhz(&chosen_mode);
        out->scale = 1.0f;
        out->transform = 0u;
        out->egl_surf = EGL_NO_SURFACE;
        snprintf(out->name, sizeof(out->name), "%s-%u",
                 connector_type_str(conn->connector_type), conn->connector_type_id);
        snprintf(out->make, sizeof(out->make), "DRM");
        memcpy(out->model, out->name, sizeof(out->model));
        out->serial[0] = '\0';
        probe_connector_edid(ctx->drm_fd, conn->connector_id, out);

        uint32_t mc = (uint32_t)conn->count_modes;
        if (mc > KMS_MAX_MODES_CACHE) mc = KMS_MAX_MODES_CACHE;
        out->mode_count = mc;
        for (uint32_t mi = 0; mi < mc; mi++) {
            out->drm_modes[mi] = conn->modes[mi];
            out->modes[mi].width = conn->modes[mi].hdisplay;
            out->modes[mi].height = conn->modes[mi].vdisplay;
            out->modes[mi].refresh_mhz = (int32_t)mode_refresh_mhz(&conn->modes[mi]);
            out->modes[mi].preferred = (conn->modes[mi].type & DRM_MODE_TYPE_PREFERRED) ? 1 : 0;
        }
        probe_crtc_vrr(ctx->drm_fd, out);
        if (!create_drm_output_surface(ctx, out)) {
            out->in_use = false;
            drmModeFreeConnector(conn);
            continue;
        }
        uint32_t lw = 0, lh = 0;
        kms_output_logical_size(out, &lw, &lh);
        next_x += (int32_t)lw;
        emit_output_event(ctx, HAL_EV_OUTPUT_ADDED, out);
        changed = true;
        drmModeFreeConnector(conn);
    }

    pthread_mutex_unlock(&ctx->out_lock);
    drmModeFreeResources(res);

    if (changed) {
        pthread_mutex_lock(&ctx->out_lock);
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use) ctx->outputs[i].last_presented_commit = 0;
        }
        pthread_mutex_unlock(&ctx->out_lock);
        kms_gl_activate_first_output(ctx);
        kms_bridge_send_output_info(ctx);
        ctx->last_applied_commit = 0;
        atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
    }
}

static void on_drm_page_flip(int fd, unsigned int frame, unsigned int sec,
                             unsigned int usec, void *data) {
    (void)fd;
    (void)frame;
    (void)sec;
    (void)usec;
    struct kms_output *out = (struct kms_output *)data;
    if (!out) return;
    if (out->cur_bo && out->gbm_surf) {
        gbm_surface_release_buffer(out->gbm_surf, out->cur_bo);
    }
    out->cur_bo = out->next_bo;
    out->next_bo = NULL;
    out->flip_pending = false;
}

static void kms_update_hw_cursor(hal_ctx_t *ctx) {
    if (ctx->cfg.headless_p) {
        if (ctx->sw_cursor_forced) {
            atomic_store_explicit(&ctx->sw_cursor_active, true, memory_order_release);
        }
        return;
    }
    if (ctx->drm_fd < 0 || !atomic_load(&ctx->seat_active)) return;
    if (!atomic_exchange_explicit(&ctx->cursor_dirty, false, memory_order_acq_rel)) return;

    uint32_t want_shape = atomic_load_explicit(&ctx->pending_cursor_shape, memory_order_acquire);
    pthread_mutex_lock(&ctx->input_lock);
    float px = ctx->pointer_x;
    float py = ctx->pointer_y;
    pthread_mutex_unlock(&ctx->input_lock);

    bool any_sw = ctx->sw_cursor_forced;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use || !o->enabled || !o->dpms_on || !o->modeset_done) continue;

        /* Engage GLES software cursor automatically when HW cursor BO is absent,
         * DRM driver rejected drmModeSetCursor (e.g. ARM imx-drm / simpledrm),
         * output is rotated (DRM cursor planes do not auto-rotate), or forced. */
        bool need_sw = ctx->sw_cursor_forced || !o->cursor_bo ||
                       o->hw_cursor_failed || ((o->transform & 3u) != 0u);
        if (need_sw) {
            if (o->cursor_visible) {
                drmModeSetCursor(ctx->drm_fd, o->crtc_id, 0, 0, 0);
                o->cursor_visible = false;
            }
            o->use_sw_cursor = true;
            any_sw = true;
            continue;
        }
        o->use_sw_cursor = false;

        float sc = o->scale > 0.1f ? o->scale : 1.0f;
        if (o->cursor_shape != want_shape || fabsf(o->cursor_scale - sc) > 0.05f) {
            o->cursor_shape = want_shape;
            o->cursor_scale = sc;
            kms_cursor_render_bo(o->cursor_bo, want_shape, sc);
            if (want_shape == HAL_CURSOR_HIDDEN) {
                drmModeSetCursor(ctx->drm_fd, o->crtc_id, 0, 0, 0);
                o->cursor_visible = false;
            } else {
                if (drmModeSetCursor(ctx->drm_fd, o->crtc_id,
                                     gbm_bo_get_handle(o->cursor_bo).u32, 64, 64) != 0) {
                    o->hw_cursor_failed = true;
                    o->use_sw_cursor = true;
                    o->cursor_visible = false;
                    any_sw = true;
                    atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
                    continue;
                }
                o->cursor_visible = true;
            }
        }
        uint32_t lw = 0, lh = 0;
        kms_output_logical_size(o, &lw, &lh);
        float lx = px - (float)o->x;
        float ly = py - (float)o->y;
        bool inside = (lx >= -64.0f && lx < (float)lw && ly >= -64.0f && ly < (float)lh);
        int bmp_s = (sc >= 2.5f) ? 3 : ((sc >= 1.4f) ? 2 : 1);
        int hs_x = 0, hs_y = 0;
        if (want_shape == HAL_CURSOR_TEXT) { hs_x = 8 * bmp_s; hs_y = 10 * bmp_s; }
        else if (want_shape == HAL_CURSOR_PROBE || want_shape == HAL_CURSOR_RESIZE) {
            hs_x = 10 * bmp_s; hs_y = 10 * bmp_s;
        }
        int cx = (int)lroundf(lx * sc) - hs_x;
        int cy = (int)lroundf(ly * sc) - hs_y;
        if (want_shape != HAL_CURSOR_HIDDEN && inside) {
            if (!o->cursor_visible) {
                if (drmModeSetCursor(ctx->drm_fd, o->crtc_id,
                                     gbm_bo_get_handle(o->cursor_bo).u32, 64, 64) != 0) {
                    o->hw_cursor_failed = true;
                    o->use_sw_cursor = true;
                    any_sw = true;
                    atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
                    continue;
                }
                o->cursor_visible = true;
            }
            drmModeMoveCursor(ctx->drm_fd, o->crtc_id, cx, cy);
        } else if (o->cursor_visible) {
            drmModeSetCursor(ctx->drm_fd, o->crtc_id, 0, 0, 0);
            o->cursor_visible = false;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    atomic_store_explicit(&ctx->sw_cursor_active, any_sw, memory_order_release);
}

/* Atomically update foreign surface & popup hit-test placements directly from fb
 * WITHOUT ever clearing placed=false before a deferred page flip (prevents bare-metal
 * flip_pending vblank windows from dropping clicks, right-clicks, and scroll events!). */
static void kms_update_foreign_placements(hal_ctx_t *ctx, const hal_frame_buffer_t *fb) {
    if (!ctx || !ctx->foreign_surfaces || !fb) return;

    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab_flags = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);

    bool seen[KMS_MAX_FOREIGN_SURFACES];
    memset(seen, 0, sizeof(seen));
    struct {
        int      peer_idx;
        uint32_t bridge_id;
        int32_t  x;
        int32_t  y;
        uint32_t z;
    } pos_updates[64];
    uint32_t npos = 0;
    uint32_t count = fb->op_count <= HAL_MAX_DRAW_OPS ? fb->op_count : HAL_MAX_DRAW_OPS;

    pthread_mutex_lock(&ctx->foreign_lock);
    for (uint32_t i = 0; i < count; i++) {
        const hal_draw_op_t *op = &fb->ops[i];
        if (op->kind != HAL_OP_FOREIGN_SURFACE) continue;
        uint32_t fidx = kms_handle_index(op->handle);
        if (fidx >= KMS_MAX_FOREIGN_SURFACES) continue;
        struct kms_foreign_surface *fs = &ctx->foreign_surfaces[fidx];
        if (!fs->in_use || fs->pending_destroy || fs->gen != kms_handle_gen(op->handle)) continue;

        float logical_w = op->w;
        float logical_h = op->h;
        if (fs->logical_w > 0 && fs->logical_h > 0) {
            logical_w = (float)fs->logical_w;
            logical_h = (float)fs->logical_h;
        } else if (fs->buf_w > 0 && fs->buf_h > 0) {
            logical_w = (float)fs->buf_w;
            logical_h = (float)fs->buf_h;
        }
        fs->placed = true;
        fs->place_x = op->x;
        fs->place_y = op->y;
        fs->place_w = logical_w;
        fs->place_h = logical_h;
        fs->place_z = i;
        seen[fidx] = true;

        if (!fs->is_popup && fs->peer_idx >= 0 && fs->bridge_id != 0u) {
            int32_t ix = (int32_t)lroundf(op->x);
            int32_t iy = (int32_t)lroundf(op->y);
            if (!fs->pos_sent || fs->last_sent_x != ix || fs->last_sent_y != iy) {
                fs->pos_sent = true;
                fs->last_sent_x = ix;
                fs->last_sent_y = iy;
                if (npos < 64u) {
                    pos_updates[npos].peer_idx = fs->peer_idx;
                    pos_updates[npos].bridge_id = fs->bridge_id;
                    pos_updates[npos].x = ix;
                    pos_updates[npos].y = iy;
                    pos_updates[npos].z = i;
                    npos++;
                }
            }
        }
    }

    if (!(grab_flags & HAL_HIDE_POPUPS)) {
        for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
            struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
            if (!fs->in_use || fs->pending_destroy || !fs->is_popup || !fs->has_buffer) continue;
            float abs_x = (float)fs->popup_rel_x;
            float abs_y = (float)fs->popup_rel_y;
            bool visible = (fs->parent_bridge_id == 0u);
            if (fs->parent_bridge_id != 0u) {
                for (uint32_t j = 0; j < KMS_MAX_FOREIGN_SURFACES; j++) {
                    struct kms_foreign_surface *p = &ctx->foreign_surfaces[j];
                    if (seen[j] && p->in_use && !p->pending_destroy &&
                        p->peer_idx == fs->peer_idx &&
                        p->bridge_id == fs->parent_bridge_id && p->placed) {
                        abs_x = p->place_x + (float)fs->popup_rel_x;
                        abs_y = p->place_y + (float)fs->popup_rel_y;
                        visible = true;
                        break;
                    }
                }
            }
            if (!visible) continue;
            float draw_w = (float)(fs->logical_w > 0 ? fs->logical_w
                                                     : (fs->buf_w > 0 ? fs->buf_w : 1u));
            float draw_h = (float)(fs->logical_h > 0 ? fs->logical_h
                                                     : (fs->buf_h > 0 ? fs->buf_h : 1u));
            fs->placed = true;
            fs->place_x = abs_x;
            fs->place_y = abs_y;
            fs->place_w = draw_w;
            fs->place_h = draw_h;
            fs->place_z = 1000000u + i;
            seen[i] = true;
        }
    }

    for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
        if (!seen[i] && ctx->foreign_surfaces[i].placed) {
            ctx->foreign_surfaces[i].placed = false;
        }
    }
    pthread_mutex_unlock(&ctx->foreign_lock);

    for (uint32_t u = 0; u < npos; u++) {
        kms_bridge_send_surface_position(ctx, pos_updates[u].peer_idx,
                                         pos_updates[u].bridge_id,
                                         pos_updates[u].x, pos_updates[u].y,
                                         pos_updates[u].z);
    }
}

static bool kms_present_all_outputs(hal_ctx_t *ctx, const hal_frame_buffer_t *fb,
                                    uint64_t target_commit, bool force_all) {
    bool any_deferred = false;
    kms_gl_sync_textures(ctx);

    /* Generix emits the complete multi-monitor desktop in global coordinates into
     * one shared hal_frame_buffer_t (tagged with the primary output handle), so
     * every enabled output renders its own viewport from fb (matching hal_wlroots). */
    if (ctx->foreign_surfaces && fb && (force_all || target_commit > ctx->last_applied_commit)) {
        kms_update_foreign_placements(ctx, fb);
    }

    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use || !o->enabled || !o->dpms_on) continue;

        if (ctx->cfg.headless_p) {
            if (!force_all && o->last_presented_commit == target_commit) continue;
            kms_gl_render_output(ctx, o, fb);
            o->last_presented_commit = target_commit;
            continue;
        }

        if (!atomic_load(&ctx->seat_active)) continue;
        if (!force_all && o->modeset_done && o->last_presented_commit == target_commit) continue;
        if (o->flip_pending) {
            any_deferred = true;
            continue;
        }
        if (o->egl_surf == EGL_NO_SURFACE || !o->gbm_surf) continue;

        if (!eglMakeCurrent(ctx->egl_dpy, o->egl_surf, o->egl_surf, ctx->egl_ctx)) {
            continue;
        }
        kms_gl_render_output(ctx, o, fb);
        eglSwapBuffers(ctx->egl_dpy, o->egl_surf);

        struct gbm_bo *bo = gbm_surface_lock_front_buffer(o->gbm_surf);
        if (!bo) continue;
        struct kms_fb *kfb = kms_fb_from_bo(ctx->drm_fd, bo);
        if (!kfb) {
            gbm_surface_release_buffer(o->gbm_surf, bo);
            continue;
        }

        if (!o->modeset_done) {
            if (drmModeSetCrtc(ctx->drm_fd, o->crtc_id, kfb->fb_id, 0, 0,
                               &o->conn_id, 1, &o->mode) == 0) {
                o->modeset_done = true;
                o->last_presented_commit = target_commit;
                if (o->vrr_supported && o->vrr_prop_id) {
                    drmModeObjectSetProperty(ctx->drm_fd, o->crtc_id,
                                             DRM_MODE_OBJECT_CRTC, o->vrr_prop_id, 1);
                }
                if (o->cur_bo) gbm_surface_release_buffer(o->gbm_surf, o->cur_bo);
                o->cur_bo = bo;
                atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
            } else {
                fprintf(stderr, "[hal_kms] drmModeSetCrtc(%s, crtc=%u, %ux%u) failed: %s\n",
                        o->name, o->crtc_id, o->width, o->height, strerror(errno));
                gbm_surface_release_buffer(o->gbm_surf, bo);
            }
        } else {
            int rc = drmModePageFlip(ctx->drm_fd, o->crtc_id, kfb->fb_id,
                                     DRM_MODE_PAGE_FLIP_EVENT, o);
            if (rc == 0) {
                o->next_bo = bo;
                o->flip_pending = true;
                o->last_presented_commit = target_commit;
            } else {
                /* Fallback direct CRTC scanout if page flip fails (e.g. after VT resume) */
                if (drmModeSetCrtc(ctx->drm_fd, o->crtc_id, kfb->fb_id, 0, 0,
                                   &o->conn_id, 1, &o->mode) == 0) {
                    o->last_presented_commit = target_commit;
                    if (o->cur_bo) gbm_surface_release_buffer(o->gbm_surf, o->cur_bo);
                    o->cur_bo = bo;
                } else {
                    gbm_surface_release_buffer(o->gbm_surf, bo);
                }
            }
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    kms_update_hw_cursor(ctx);
    return !any_deferred;
}

/* --------------------------------------------------------------------------
 * libseat callbacks
 * -------------------------------------------------------------------------- */
static void on_seat_enable(struct libseat *seat, void *data) {
    (void)seat;
    hal_ctx_t *ctx = (hal_ctx_t *)data;
    atomic_store_explicit(&ctx->seat_active, true, memory_order_release);
    kms_input_on_seat_active(ctx, true);
    /* Force modeset + repaint on VT return */
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use) {
            ctx->outputs[i].modeset_done = false;
            ctx->outputs[i].flip_pending = false;
            ctx->outputs[i].last_presented_commit = 0;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    ctx->last_applied_commit = 0;
    atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
    kms_wake_render_thread(ctx);
}

static void on_seat_disable(struct libseat *seat, void *data) {
    hal_ctx_t *ctx = (hal_ctx_t *)data;
    atomic_store_explicit(&ctx->seat_active, false, memory_order_release);
    kms_input_on_seat_active(ctx, false);
    libseat_disable_seat(seat);
}

static const struct libseat_seat_listener k_seat_listener = {
    .enable_seat  = on_seat_enable,
    .disable_seat = on_seat_disable,
};

/* --------------------------------------------------------------------------
 * Headless virtual output setup
 * -------------------------------------------------------------------------- */
static bool kms_setup_headless_output(hal_ctx_t *ctx) {
    uint32_t w = ctx->cfg.init_width  ? ctx->cfg.init_width  : 1280u;
    uint32_t h = ctx->cfg.init_height ? ctx->cfg.init_height : 720u;
    uint32_t hz = ctx->cfg.refresh_hz ? ctx->cfg.refresh_hz  : 60u;
    uint32_t n_out = 1u;
    const char *env_n = getenv("GENERIX_KMS_HEADLESS_OUTPUTS");
    if (env_n && env_n[0] != '\0') {
        int parsed = atoi(env_n);
        if (parsed >= 2 && parsed <= (int)KMS_MAX_OUTPUTS) n_out = (uint32_t)parsed;
    }

    bool ok = true;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < n_out; i++) {
        struct kms_output *out = &ctx->outputs[i];
        memset(out, 0, sizeof(*out));
        out->in_use = true;
        out->enabled = true;
        out->dpms_on = true;
        out->use_sw_cursor = ctx->sw_cursor_forced;
        out->gen = ++ctx->output_gen;
        out->handle = kms_make_handle(out->gen, i);
        out->x = (int32_t)(i * w);
        out->y = 0;
        out->width = w;
        out->height = h;
        out->refresh_mhz = hz * 1000u;
        out->scale = 1.0f;
        out->transform = 0u;
        out->egl_surf = EGL_NO_SURFACE;
        snprintf(out->name, sizeof(out->name), "KMS-HEADLESS-%u", i + 1u);
        snprintf(out->make, sizeof(out->make), "Generix");
        snprintf(out->model, sizeof(out->model), "Surfaceless EGL FBO");
        snprintf(out->serial, sizeof(out->serial), "headless-%u", i);

        out->modes[0] = (hal_output_mode_t){ (int32_t)w, (int32_t)h, (int32_t)(hz * 1000u), 1 };
        out->modes[1] = (hal_output_mode_t){ 1920, 1080, 60000, 0 };
        out->modes[2] = (hal_output_mode_t){ 2560, 1600, 120000, 0 };
        out->mode_count = 3u;

        if (kms_gl_create_headless_output(ctx, out, w, h)) {
            emit_output_event(ctx, HAL_EV_OUTPUT_ADDED, out);
        } else {
            out->in_use = false;
            if (i == 0) ok = false;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    return ok;
}

/* --------------------------------------------------------------------------
 * Dedicated KMS / GLES Render & Input Thread
 * -------------------------------------------------------------------------- */
static void *kms_render_thread_main(void *arg) {
    hal_ctx_t *ctx = (hal_ctx_t *)arg;

    /* SBCL runs Lisp with FP exception traps unmasked (FE_DIVBYZERO / FE_INVALID /
     * FE_OVERFLOW), and pthread_create copies the creating thread's FP environment.
     * Mesa and the drivers under it expect standard IEEE-754 C semantics with every
     * trap masked; a software rasterizer otherwise dies of SIGFPE on its first GPU-UI
     * frame. Reset before EGL/GLES start so the worker threads they spawn inherit the
     * masked state. hal_wlroots.c and hal_mock.c do the same on their threads. */
    fesetenv(FE_DFL_ENV);

    if (!ctx->cfg.headless_p) {
        ctx->seat = libseat_open_seat(&k_seat_listener, ctx);
        if (!ctx->seat) {
            fprintf(stderr, "[hal_kms] libseat_open_seat failed (check seatd/logind)\n");
            atomic_store_explicit(&ctx->render_failed, true, memory_order_release);
            return NULL;
        }
        ctx->seat_fd = libseat_get_fd(ctx->seat);
        /* Wait briefly for enable_seat before opening DRM devices. */
        for (int tries = 0; tries < 50 && !atomic_load(&ctx->seat_active); tries++) {
            libseat_dispatch(ctx->seat, 50);
        }
        if (!atomic_load(&ctx->seat_active)) {
            fprintf(stderr, "[hal_kms] seat did not become active\n");
            libseat_close_seat(ctx->seat);
            ctx->seat = NULL;
            atomic_store_explicit(&ctx->render_failed, true, memory_order_release);
            return NULL;
        }
        if (!kms_open_drm(ctx)) {
            libseat_close_seat(ctx->seat);
            ctx->seat = NULL;
            atomic_store_explicit(&ctx->render_failed, true, memory_order_release);
            return NULL;
        }
    }

    if (!kms_gl_init(ctx)) {
        atomic_store_explicit(&ctx->render_failed, true, memory_order_release);
        goto cleanup;
    }

    if (ctx->cfg.headless_p) {
        if (!kms_setup_headless_output(ctx)) {
            atomic_store_explicit(&ctx->render_failed, true, memory_order_release);
            goto cleanup;
        }
    } else {
        kms_scan_outputs(ctx);
        kms_gl_activate_first_output(ctx);
        ctx->udev = udev_new();
        if (ctx->udev) {
            ctx->udev_mon = udev_monitor_new_from_netlink(ctx->udev, "udev");
            if (ctx->udev_mon) {
                udev_monitor_filter_add_match_subsystem_devtype(ctx->udev_mon, "drm", NULL);
                udev_monitor_enable_receiving(ctx->udev_mon);
                ctx->udev_fd = udev_monitor_get_fd(ctx->udev_mon);
            }
        }
    }

    if (!kms_input_init(ctx)) {
        fprintf(stderr, "[hal_kms] Warning: input initialization degraded\n");
    }
    kms_bridge_init(ctx);

    pthread_mutex_lock(&ctx->gl_lock);
    ctx->gl_online = true;
    pthread_mutex_unlock(&ctx->gl_lock);
    atomic_store_explicit(&ctx->render_ready, true, memory_order_release);

    drmEventContext drm_ev = {
        .version = DRM_EVENT_CONTEXT_VERSION,
        .page_flip_handler = on_drm_page_flip,
    };

    bool frame_pending = false;
    while (atomic_load_explicit(&ctx->running, memory_order_acquire)) {
        struct pollfd pfds[6 + KMS_MAX_BRIDGE_PEERS];
        nfds_t nfds = 0;
        int idx_cmd = -1, idx_seat = -1, idx_drm = -1, idx_li = -1, idx_udev = -1;
        int idx_blisten = -1;
        int idx_bpeers[KMS_MAX_BRIDGE_PEERS];
        for (uint32_t p = 0; p < KMS_MAX_BRIDGE_PEERS; p++) idx_bpeers[p] = -1;

        idx_cmd = (int)nfds;
        pfds[nfds++] = (struct pollfd){ .fd = ctx->cmd_fd, .events = POLLIN };
        if (ctx->seat_fd >= 0) {
            idx_seat = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = ctx->seat_fd, .events = POLLIN };
        }
        if (ctx->drm_fd >= 0) {
            idx_drm = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = ctx->drm_fd, .events = POLLIN };
        }
        if (ctx->li_fd >= 0) {
            idx_li = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = ctx->li_fd, .events = POLLIN };
        }
        if (ctx->udev_fd >= 0) {
            idx_udev = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = ctx->udev_fd, .events = POLLIN };
        }
        if (ctx->bridge_listen_fd >= 0) {
            idx_blisten = (int)nfds;
            pfds[nfds++] = (struct pollfd){ .fd = ctx->bridge_listen_fd, .events = POLLIN };
        }
        pthread_mutex_lock(&ctx->foreign_lock);
        for (uint32_t p = 0; p < KMS_MAX_BRIDGE_PEERS; p++) {
            if (ctx->bridge_peers[p].active && ctx->bridge_peers[p].fd >= 0) {
                idx_bpeers[p] = (int)nfds;
                pfds[nfds++] = (struct pollfd){ .fd = ctx->bridge_peers[p].fd, .events = POLLIN };
            }
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        /* Poll timeout shortens to 16ms ONLY during the bounded ~360ms Ultra persistence decay tail */
        bool decay_active = false;
        uint64_t now_loop_ns = kms_monotonic_ns();
        pthread_mutex_lock(&ctx->out_lock);
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            struct kms_output *o = &ctx->outputs[i];
            if (o->in_use && o->enabled && o->dpms_on && o->decay_tail_until_ns > 0) {
                if (now_loop_ns < o->decay_tail_until_ns) {
                    decay_active = true;
                } else {
                    o->decay_tail_until_ns = 0;
                }
            }
        }
        pthread_mutex_unlock(&ctx->out_lock);

        int rc = poll(pfds, nfds, decay_active ? 16 : 100);
        if (rc < 0 && errno == EINTR) continue;

        if (idx_cmd >= 0 && (pfds[idx_cmd].revents & POLLIN)) {
            drain_fd(ctx->cmd_fd);
        }
        if (idx_seat >= 0 && (pfds[idx_seat].revents & POLLIN) && ctx->seat) {
            libseat_dispatch(ctx->seat, 0);
        }
        if (idx_drm >= 0 && (pfds[idx_drm].revents & POLLIN) && ctx->drm_fd >= 0) {
            drmHandleEvent(ctx->drm_fd, &drm_ev);
        }
        if (idx_li >= 0 && (pfds[idx_li].revents & POLLIN)) {
            kms_input_dispatch(ctx);
        }
        if (idx_udev >= 0 && (pfds[idx_udev].revents & POLLIN) && ctx->udev_mon) {
            struct udev_device *dev = udev_monitor_receive_device(ctx->udev_mon);
            bool hotplug = false;
            if (dev) {
                const char *hp = udev_device_get_property_value(dev, "HOTPLUG");
                const char *act = udev_device_get_action(dev);
                if ((hp && strcmp(hp, "1") == 0) || (act && strcmp(act, "change") == 0)) {
                    hotplug = true;
                }
                udev_device_unref(dev);
            }
            if (hotplug) {
                kms_rescan_outputs(ctx);
            }
        }
        if (idx_blisten >= 0 && (pfds[idx_blisten].revents & POLLIN)) {
            kms_bridge_accept(ctx);
        }
        for (uint32_t p = 0; p < KMS_MAX_BRIDGE_PEERS; p++) {
            if (idx_bpeers[p] >= 0 && (pfds[idx_bpeers[p]].revents & (POLLIN | POLLHUP | POLLERR))) {
                kms_bridge_dispatch_peer(ctx, (int)p);
            }
        }

        /* Service synchronous Lisp -> GLES request immediately */
        service_gl_req(ctx);

        /* Render & present ONLY when Lisp committed a frame, a bridged client pushed a new buffer,
         * display filter changed, or an active Ultra temporal decay tail is settling (~360ms). */
        uint64_t commits = atomic_load_explicit(&ctx->swap.commit_count, memory_order_acquire);
        bool foreign_dirty = atomic_exchange_explicit(&ctx->foreign_repaint_pending, false, memory_order_acq_rel);
        bool disp_dirty = atomic_exchange_explicit(&ctx->disp_dirty, false, memory_order_acq_rel);
        bool need_decay = false;
        uint64_t now_pres_ns = kms_monotonic_ns();
        if (decay_active && commits > 0) {
            pthread_mutex_lock(&ctx->out_lock);
            for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
                struct kms_output *o = &ctx->outputs[i];
                if (o->in_use && o->enabled && o->dpms_on &&
                    o->decay_tail_until_ns > now_pres_ns &&
                    (now_pres_ns - o->last_decay_present_ns) >= 15000000ULL) {
                    need_decay = true;
                    o->last_presented_commit = 0;
                    o->last_decay_present_ns = now_pres_ns;
                }
            }
            pthread_mutex_unlock(&ctx->out_lock);
        }

        bool new_activity = (commits > ctx->last_applied_commit || foreign_dirty || disp_dirty);
        if (new_activity && commits > 0) {
            pthread_mutex_lock(&ctx->out_lock);
            for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
                struct kms_output *o = &ctx->outputs[i];
                if (!o->in_use || !o->enabled || !o->dpms_on) continue;
                const hal_display_filter_cfg_t *cfg = kms_output_filter(ctx, o);
                if ((foreign_dirty || o->last_presented_commit != commits) &&
                    cfg->family && cfg->quality >= 2u && cfg->persistence > 0.01f) {
                    o->decay_tail_until_ns = now_pres_ns + 360000000ULL;
                    o->last_decay_present_ns = now_pres_ns;
                }
            }
            pthread_mutex_unlock(&ctx->out_lock);
        }

        /* A filter edit or decay tick invalidates only that head's last
         * commit. A deferred page flip must retry the same invalidation. */
        if ((new_activity || need_decay || frame_pending) && commits > 0) {
            uint32_t idx = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire) & 1u;
            const hal_frame_buffer_t *fb = &ctx->swap.buffers[idx];
            if (kms_present_all_outputs(ctx, fb, commits, foreign_dirty)) {
                ctx->last_applied_commit = commits;
                frame_pending = false;
                if (!need_decay || new_activity) {
                    atomic_fetch_add_explicit(&ctx->swap.scanout_count, 1, memory_order_release);
                }
            } else {
                frame_pending = true;
            }
        } else {
            kms_update_hw_cursor(ctx);
        }
    }

cleanup:
    pthread_mutex_lock(&ctx->gl_lock);
    ctx->gl_online = false;
    pthread_cond_broadcast(&ctx->gl_cond);
    pthread_mutex_unlock(&ctx->gl_lock);

    kms_bridge_shutdown(ctx);
    kms_input_shutdown(ctx);

    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use) {
            destroy_output_resources(ctx, &ctx->outputs[i]);
            ctx->outputs[i].in_use = false;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);

    kms_gl_shutdown(ctx);

    if (ctx->udev_mon) { udev_monitor_unref(ctx->udev_mon); ctx->udev_mon = NULL; ctx->udev_fd = -1; }
    if (ctx->udev)     { udev_unref(ctx->udev);             ctx->udev = NULL; }
    if (ctx->gbm_dev)  { gbm_device_destroy(ctx->gbm_dev);  ctx->gbm_dev = NULL; }
    if (ctx->drm_fd >= 0) {
        kms_seat_close_dev(ctx, ctx->drm_fd);
        ctx->drm_fd = -1;
    }
    if (ctx->seat) {
        libseat_close_seat(ctx->seat);
        ctx->seat = NULL;
        ctx->seat_fd = -1;
    }
    return NULL;
}

/* --------------------------------------------------------------------------
 * Public C11 HAL ABI v1 Entrypoints
 * -------------------------------------------------------------------------- */
uint32_t hal_abi_check(uint32_t *out_event_size,
                       uint32_t *out_op_size,
                       uint32_t *out_ring_off_write,
                       uint32_t *out_ring_off_read,
                       uint32_t *out_ring_off_events,
                       uint32_t *out_ring_off_strings,
                       uint32_t *out_swap_off_active,
                       uint32_t *out_swap_off_buf0,
                       uint32_t *out_swap_buf_stride,
                       uint32_t *out_fbuf_off_ops) {
    if (out_event_size)       *out_event_size       = (uint32_t)sizeof(hal_event_t);
    if (out_op_size)          *out_op_size          = (uint32_t)sizeof(hal_draw_op_t);
    if (out_ring_off_write)   *out_ring_off_write   = (uint32_t)offsetof(hal_event_ring_t, write_idx);
    if (out_ring_off_read)    *out_ring_off_read    = (uint32_t)offsetof(hal_event_ring_t, read_idx);
    if (out_ring_off_events)  *out_ring_off_events  = (uint32_t)offsetof(hal_event_ring_t, events);
    if (out_ring_off_strings) *out_ring_off_strings = (uint32_t)offsetof(hal_event_ring_t, strings);
    if (out_swap_off_active)  *out_swap_off_active  = (uint32_t)offsetof(hal_frame_swap_t, active_idx);
    if (out_swap_off_buf0)    *out_swap_off_buf0    = (uint32_t)offsetof(hal_frame_swap_t, buffers);
    if (out_swap_buf_stride)  *out_swap_buf_stride  = (uint32_t)sizeof(hal_frame_buffer_t);
    if (out_fbuf_off_ops)     *out_fbuf_off_ops     = (uint32_t)offsetof(hal_frame_buffer_t, ops);
    return HAL_ABI_VERSION;
}

hal_ctx_t *hal_create(const hal_config_t *cfg) {
    hal_ctx_t *ctx = NULL;
    if (posix_memalign((void **)&ctx, 64, sizeof(hal_ctx_t)) != 0 || !ctx) {
        return NULL;
    }
    memset(ctx, 0, sizeof(hal_ctx_t));
    if (cfg) ctx->cfg = *cfg;

    ctx->wake_fd = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    ctx->cmd_fd  = eventfd(0, EFD_NONBLOCK | EFD_CLOEXEC);
    if (ctx->wake_fd < 0 || ctx->cmd_fd < 0) {
        if (ctx->wake_fd >= 0) close(ctx->wake_fd);
        if (ctx->cmd_fd >= 0)  close(ctx->cmd_fd);
        free(ctx);
        return NULL;
    }

    ctx->seat_fd = -1;
    ctx->drm_fd  = -1;
    ctx->li_fd   = -1;
    ctx->udev_fd = -1;
    ctx->bridge_listen_fd = -1;
    ctx->focused_foreign_peer_idx = -1;
    ctx->hovered_foreign_peer_idx = -1;
    ctx->pressed_foreign_peer_idx = -1;
    ctx->pressed_foreign_bridge_id = 0;
    ctx->pressed_buttons_mask = 0;
    for (uint32_t p = 0; p < KMS_MAX_BRIDGE_PEERS; p++) {
        ctx->bridge_peers[p].active = false;
        ctx->bridge_peers[p].fd = -1;
    }
    ctx->egl_dpy = EGL_NO_DISPLAY;
    ctx->egl_ctx = EGL_NO_CONTEXT;

    ctx->ring.magic = HAL_MAGIC;
    ctx->ring.abi_version = HAL_ABI_VERSION;
    ctx->ring.capacity = HAL_EVENT_RING_CAPACITY;
    ctx->ring.string_arena_size = HAL_STRING_ARENA_SIZE;
    atomic_init(&ctx->ring.write_idx, 0);
    atomic_init(&ctx->ring.read_idx, 0);
    atomic_init(&ctx->ring.dropped_events, 0);
    atomic_init(&ctx->ring.str_write_pos, 0);

    ctx->swap.magic = HAL_MAGIC;
    ctx->swap.abi_version = HAL_ABI_VERSION;
    atomic_init(&ctx->swap.active_idx, 0);
    atomic_init(&ctx->swap.commit_count, 0);
    atomic_init(&ctx->swap.scanout_count, 0);

    atomic_init(&ctx->running, false);
    atomic_init(&ctx->seat_active, false);
    atomic_init(&ctx->render_ready, false);
    atomic_init(&ctx->render_failed, false);
    atomic_init(&ctx->shader_supported, false);
    atomic_init(&ctx->gles_version, 0);
    atomic_init(&ctx->pending_cursor_shape, HAL_CURSOR_DEFAULT);
    atomic_init(&ctx->cursor_dirty, false);
    const char *sw_env = getenv("GENERIX_KMS_SW_CURSOR");
    ctx->sw_cursor_forced = (sw_env && strcmp(sw_env, "1") == 0);
    atomic_init(&ctx->sw_cursor_active, ctx->sw_cursor_forced);
    atomic_init(&ctx->foreign_repaint_pending, false);

    ctx->tp_tap = 1;
    ctx->tp_natural_scroll = 0;
    ctx->tp_dwt = 1;
    ctx->ptr_accel_speed = 0.0;
    ctx->ptr_accel_flat = 0;
    ctx->ptr_left_handed = 0;
    ctx->repeat_rate_hz = 35;
    ctx->repeat_delay_ms = 250;
    ctx->ui_env[0] = 0.0f;
    ctx->ui_env[1] = 0.0f;
    ctx->ui_env[2] = 0.0f;
    ctx->ui_env[3] = 1.0f;
    ctx->ui_ptr[0] = 0.0f;
    ctx->ui_ptr[1] = 0.0f;
    ctx->ui_ptr[2] = 1.0f;
    ctx->ui_ptr[3] = 0.0f;
    memset(&ctx->disp_cfg, 0, sizeof(ctx->disp_cfg));
    atomic_init(&ctx->disp_gen, 0u);
    atomic_init(&ctx->disp_dirty, false);

    snprintf(ctx->display_name, sizeof(ctx->display_name), "%s",
             ctx->cfg.headless_p ? "kms-headless" : "kms-drm");

    pthread_mutex_init(&ctx->input_lock, NULL);
    pthread_mutex_init(&ctx->gl_lock, NULL);
    pthread_cond_init(&ctx->gl_cond, NULL);
    pthread_mutex_init(&ctx->out_lock, NULL);
    pthread_mutex_init(&ctx->tex_lock, NULL);
    pthread_mutex_init(&ctx->clip_lock, NULL);
    pthread_mutex_init(&ctx->foreign_lock, NULL);
    seat_dev_table_reset();
    return ctx;
}

int hal_start(hal_ctx_t *ctx) {
    if (!ctx) return -1;
    if (ctx->thread_started) return 0;
    atomic_store_explicit(&ctx->running, true, memory_order_release);
    atomic_store_explicit(&ctx->render_ready, false, memory_order_release);
    atomic_store_explicit(&ctx->render_failed, false, memory_order_release);
    if (pthread_create(&ctx->render_thread, NULL, kms_render_thread_main, ctx) != 0) {
        atomic_store_explicit(&ctx->running, false, memory_order_release);
        return -1;
    }
    ctx->thread_started = true;

    /* Wait until EGL/GLES + outputs are initialized (or failed). */
    for (int i = 0; i < 600; i++) {
        if (atomic_load_explicit(&ctx->render_ready, memory_order_acquire)) return 0;
        if (atomic_load_explicit(&ctx->render_failed, memory_order_acquire)) {
            hal_stop(ctx);
            return -1;
        }
        struct timespec ts = { 0, 5 * 1000 * 1000 }; /* 5 ms */
        nanosleep(&ts, NULL);
    }
    hal_stop(ctx);
    return -1;
}

void hal_stop(hal_ctx_t *ctx) {
    if (!ctx) return;
    atomic_store_explicit(&ctx->running, false, memory_order_release);
    kms_wake_render_thread(ctx);
    if (ctx->thread_started) {
        pthread_join(ctx->render_thread, NULL);
        ctx->thread_started = false;
    }
}

void hal_destroy(hal_ctx_t *ctx) {
    if (!ctx) return;
    hal_stop(ctx);
    for (uint32_t i = 0; i < KMS_MAX_TEXTURES; i++) {
        free(ctx->textures[i].cpu_pixels);
        ctx->textures[i].cpu_pixels = NULL;
    }
    free(ctx->clip_data);
    ctx->clip_data = NULL;
    for (uint32_t i = 0; i < ctx->clip_ext_count && i < KMS_MAX_CLIP_EXT_HISTORY; i++) {
        free(ctx->clip_ext_history[i]);
        ctx->clip_ext_history[i] = NULL;
    }
    ctx->clip_ext_count = 0;
    if (ctx->wake_fd >= 0) close(ctx->wake_fd);
    if (ctx->cmd_fd >= 0)  close(ctx->cmd_fd);
    pthread_mutex_destroy(&ctx->input_lock);
    pthread_mutex_destroy(&ctx->gl_lock);
    pthread_cond_destroy(&ctx->gl_cond);
    pthread_mutex_destroy(&ctx->out_lock);
    pthread_mutex_destroy(&ctx->tex_lock);
    pthread_mutex_destroy(&ctx->clip_lock);
    pthread_mutex_destroy(&ctx->foreign_lock);
    free(ctx);
}

void hal_wake(hal_ctx_t *ctx) {
    if (ctx) notify_fd(ctx->wake_fd);
}

int hal_wait_events(hal_ctx_t *ctx, int timeout_ms) {
    return hal_wait_events_io(ctx, timeout_ms, NULL, 0);
}

int hal_wait_events_io(hal_ctx_t *ctx, int timeout_ms,
                       const int32_t *pairs, uint32_t count) {
    if (!ctx) return -1;
    uint32_t w = atomic_load_explicit(&ctx->ring.write_idx, memory_order_acquire);
    uint32_t r = atomic_load_explicit(&ctx->ring.read_idx, memory_order_relaxed);
    if (w != r) return 1;
    int wake_ready = 0;
    int rc = hal_poll_io(ctx->wake_fd, timeout_ms, pairs, count, &wake_ready);
    if (wake_ready) drain_fd(ctx->wake_fd);
    return rc;
}

hal_event_ring_t *hal_get_event_ring(hal_ctx_t *ctx) {
    return ctx ? &ctx->ring : NULL;
}

hal_frame_swap_t *hal_get_frame_swap(hal_ctx_t *ctx) {
    return ctx ? &ctx->swap : NULL;
}

hal_frame_buffer_t *hal_begin_frame(hal_ctx_t *ctx, hal_handle_t output_id) {
    if (!ctx) return NULL;
    uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire) & 1u;
    uint32_t back = 1u - active;
    hal_frame_buffer_t *fb = &ctx->swap.buffers[back];
    fb->frame_seq = ++ctx->frame_seq;
    fb->output_id = output_id;
    fb->op_count = 0;
    fb->glyph_count = 0;
    return fb;
}

void hal_commit_frame(hal_ctx_t *ctx, hal_frame_buffer_t *buf) {
    if (!ctx || !buf) return;
    uint32_t idx = (buf == &ctx->swap.buffers[1]) ? 1u : 0u;
    atomic_store_explicit(&ctx->swap.active_idx, idx, memory_order_release);
    atomic_fetch_add_explicit(&ctx->swap.commit_count, 1, memory_order_release);
    kms_wake_render_thread(ctx);
}

uint64_t hal_get_commit_count(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    return atomic_load_explicit(&ctx->swap.commit_count, memory_order_acquire);
}

const char *hal_get_display_name(hal_ctx_t *ctx) {
    if (!ctx) return "";
    if (ctx->bridge_wayland_display[0] != '\0') return ctx->bridge_wayland_display;
    return ctx->display_name;
}

const char *hal_get_xwayland_display(hal_ctx_t *ctx) {
    if (!ctx) return "";
    return ctx->bridge_xwayland_display;
}

/* --------------------------------------------------------------------------
 * Output Probing & Dynamic Config
 * -------------------------------------------------------------------------- */
int hal_probe_output(hal_ctx_t *ctx, uint32_t slot, hal_output_info_t *info,
                     hal_output_mode_t *modes, uint32_t capacity) {
    if (!ctx || slot >= KMS_MAX_OUTPUTS) return -1;
    pthread_mutex_lock(&ctx->out_lock);
    struct kms_output *o = &ctx->outputs[slot];
    if (!o->in_use) {
        pthread_mutex_unlock(&ctx->out_lock);
        return -1;
    }
    if (info) {
        memset(info, 0, sizeof(*info));
        info->config.id = o->handle;
        info->config.x = o->x;
        info->config.y = o->y;
        info->config.width = (int32_t)o->width;
        info->config.height = (int32_t)o->height;
        info->config.refresh_mhz = (int32_t)o->refresh_mhz;
        info->config.scale = o->scale;
        info->config.transform = o->transform;
        info->config.enabled = o->enabled ? 1u : 0u;
        snprintf(info->name,   sizeof(info->name),   "%s", o->name);
        snprintf(info->make,   sizeof(info->make),   "%s", o->make);
        snprintf(info->model,  sizeof(info->model),  "%s", o->model);
        snprintf(info->serial, sizeof(info->serial), "%s", o->serial);
    }
    uint32_t mc = o->mode_count;
    if (modes && capacity > 0) {
        uint32_t n = mc < capacity ? mc : capacity;
        memcpy(modes, o->modes, n * sizeof(hal_output_mode_t));
    }
    pthread_mutex_unlock(&ctx->out_lock);
    return (int)mc;
}

int kms_apply_output_config_on_render_thread(hal_ctx_t *ctx,
                                             const hal_output_config_t *heads,
                                             uint32_t count) {
    if (!ctx || (!heads && count > 0)) return -1;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t hi = 0; hi < count; hi++) {
        const hal_output_config_t *hc = &heads[hi];
        uint32_t idx = kms_handle_index(hc->id);
        if (idx >= KMS_MAX_OUTPUTS) continue;
        struct kms_output *o = &ctx->outputs[idx];
        if (!o->in_use || o->gen != kms_handle_gen(hc->id)) continue;

        bool was_enabled = o->enabled;
        bool want_enabled = (hc->enabled != 0u);
        o->x = hc->x;
        o->y = hc->y;
        if (hc->scale >= 0.5f && hc->scale <= 4.0f) o->scale = hc->scale;
        o->transform = hc->transform & 3u;

        uint32_t want_w = (hc->width > 0) ? (uint32_t)hc->width : o->width;
        uint32_t want_h = (hc->height > 0) ? (uint32_t)hc->height : o->height;
        uint32_t want_r = (hc->refresh_mhz > 0) ? (uint32_t)hc->refresh_mhz : o->refresh_mhz;

        bool size_changed = (want_w != o->width || want_h != o->height);
        bool rate_changed = (hc->refresh_mhz > 0 &&
                             abs((int)want_r - (int)o->refresh_mhz) > 1000);

        if (ctx->cfg.headless_p) {
            o->enabled = want_enabled;
            if (size_changed && want_w <= 16384u && want_h <= 16384u) {
                kms_gl_destroy_headless_output(ctx, o);
                o->width = want_w;
                o->height = want_h;
                o->refresh_mhz = want_r;
                if (!kms_gl_create_headless_output(ctx, o, o->width, o->height)) {
                    o->enabled = false;
                }
            } else if (hc->refresh_mhz > 0) {
                o->refresh_mhz = want_r;
            }
        } else {
            if (was_enabled && !want_enabled) {
                o->enabled = false;
                o->modeset_done = false;
                if (ctx->drm_fd >= 0 && atomic_load(&ctx->seat_active)) {
                    drmModeSetCursor(ctx->drm_fd, o->crtc_id, 0, 0, 0);
                    o->cursor_visible = false;
                    drmModeSetCrtc(ctx->drm_fd, o->crtc_id, 0, 0, 0, NULL, 0, NULL);
                }
            } else if (want_enabled) {
                o->enabled = true;
                if (size_changed || rate_changed) {
                    int best = -1;
                    int best_diff = 0x7FFFFFFF;
                    for (uint32_t mi = 0; mi < o->mode_count; mi++) {
                        if (o->drm_modes[mi].hdisplay == want_w &&
                            o->drm_modes[mi].vdisplay == want_h) {
                            int r = (int)mode_refresh_mhz(&o->drm_modes[mi]);
                            int diff = abs(r - (int)want_r);
                            if (diff < best_diff) { best_diff = diff; best = (int)mi; }
                        }
                    }
                    if (best >= 0) {
                        o->mode = o->drm_modes[best];
                        o->width = o->mode.hdisplay;
                        o->height = o->mode.vdisplay;
                        o->refresh_mhz = mode_refresh_mhz(&o->mode);
                        if (size_changed || !o->gbm_surf || o->egl_surf == EGL_NO_SURFACE) {
                            recreate_drm_output_surface(ctx, o);
                        } else {
                            o->modeset_done = false;
                        }
                    }
                } else if (!was_enabled) {
                    if (!o->gbm_surf || o->egl_surf == EGL_NO_SURFACE) {
                        recreate_drm_output_surface(ctx, o);
                    }
                    o->modeset_done = false;
                }
            }
        }

        if (!o->enabled && o->announced) {
            emit_output_event(ctx, HAL_EV_OUTPUT_REMOVED, o);
        } else if (o->enabled && !o->announced) {
            emit_output_event(ctx, HAL_EV_OUTPUT_ADDED, o);
        } else if (o->enabled) {
            emit_output_event(ctx, HAL_EV_OUTPUT_CHANGED, o);
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);

    if (!ctx->cfg.headless_p) {
        kms_gl_activate_first_output(ctx);
    }
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use) ctx->outputs[i].last_presented_commit = 0;
    }
    pthread_mutex_unlock(&ctx->out_lock);
    kms_bridge_send_output_info(ctx);
    ctx->last_applied_commit = 0;
    atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
    return 0;
}

int hal_apply_output_config(hal_ctx_t *ctx, const hal_output_config_t *heads, uint32_t count) {
    if (!ctx || (!heads && count > 0)) return -1;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_APPLY_OUTPUT_CONFIG,
        .output_heads = heads,
        .output_head_count = count,
        .out_rc = -1,
    };
    if (!kms_gl_submit_req(ctx, &req)) return -1;
    return req.out_rc;
}

int kms_set_output_power_on_render_thread(hal_ctx_t *ctx, hal_handle_t output_id, int on) {
    if (!ctx) return -1;
    bool want_on = (on != 0);
    int matched = 0;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use || !o->enabled) continue;
        if (output_id != HAL_HANDLE_NULL && o->handle != output_id) continue;
        matched++;
        if (o->dpms_on == want_on) continue;
        o->dpms_on = want_on;
        if (!ctx->cfg.headless_p && ctx->drm_fd >= 0 && atomic_load(&ctx->seat_active)) {
            if (!want_on && o->cursor_visible) {
                drmModeSetCursor(ctx->drm_fd, o->crtc_id, 0, 0, 0);
                o->cursor_visible = false;
            }
            if (o->dpms_prop_id) {
                drmModeConnectorSetProperty(ctx->drm_fd, o->conn_id, o->dpms_prop_id,
                                            want_on ? DRM_MODE_DPMS_ON : DRM_MODE_DPMS_OFF);
            } else if (!want_on) {
                drmModeSetCrtc(ctx->drm_fd, o->crtc_id, 0, 0, 0, NULL, 0, NULL);
                o->modeset_done = false;
            } else {
                o->modeset_done = false;
            }
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    if (want_on && matched > 0) {
        pthread_mutex_lock(&ctx->out_lock);
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use) ctx->outputs[i].last_presented_commit = 0;
        }
        pthread_mutex_unlock(&ctx->out_lock);
        ctx->last_applied_commit = 0;
        atomic_store_explicit(&ctx->cursor_dirty, true, memory_order_release);
        atomic_store_explicit(&ctx->foreign_repaint_pending, true, memory_order_release);
    }
    return matched > 0 ? 0 : -1;
}

void kms_wake_outputs_if_blanked(hal_ctx_t *ctx) {
    if (!ctx) return;
    bool any_blanked = false;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use && ctx->outputs[i].enabled && !ctx->outputs[i].dpms_on) {
            any_blanked = true;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    if (any_blanked) {
        kms_set_output_power_on_render_thread(ctx, HAL_HANDLE_NULL, 1);
    }
}

int hal_set_output_power(hal_ctx_t *ctx, hal_handle_t output_id, int on) {
    if (!ctx) return -1;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_SET_OUTPUT_POWER,
        .output_id = output_id,
        .power_on = on ? 1 : 0,
        .out_rc = -1,
    };
    if (!kms_gl_submit_req(ctx, &req)) return -1;
    return req.out_rc;
}

int hal_get_output_power(hal_ctx_t *ctx, hal_handle_t output_id) {
    if (!ctx) return -1;
    int result = -1;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use || !o->enabled) continue;
        if (output_id != HAL_HANDLE_NULL && o->handle != output_id) continue;
        result = o->dpms_on ? 1 : 0;
        break;
    }
    pthread_mutex_unlock(&ctx->out_lock);
    return result;
}

/* Foreign surface entrypoints (hal_surface_configure/focus/close/tap_navigation_key)
 * are implemented in c/hal_kms_bridge.c (forwarding to the out-of-process bridge). */

/* --------------------------------------------------------------------------
 * Textures (CPU BGRA/RGBA upload + GPU targets)
 * -------------------------------------------------------------------------- */
hal_handle_t hal_texture_create(hal_ctx_t *ctx, uint32_t width, uint32_t height, uint32_t format) {
    if (!ctx || width == 0 || height == 0 || width > 16384 || height > 16384) {
        return HAL_HANDLE_NULL;
    }
    size_t bytes = (size_t)width * (size_t)height * 4u;
    uint8_t *buf = (uint8_t *)calloc(1, bytes);
    if (!buf) return HAL_HANDLE_NULL;

    pthread_mutex_lock(&ctx->tex_lock);
    uint32_t idx = UINT32_MAX;
    for (uint32_t i = 0; i < KMS_MAX_TEXTURES; i++) {
        if (!ctx->textures[i].in_use && !ctx->textures[i].pending_destroy) {
            idx = i;
            break;
        }
    }
    if (idx == UINT32_MAX) {
        pthread_mutex_unlock(&ctx->tex_lock);
        free(buf);
        return HAL_HANDLE_NULL;
    }
    struct kms_texture_slot *t = &ctx->textures[idx];
    memset(t, 0, sizeof(*t));
    t->in_use = true;
    t->is_gpu_target = false;
    t->is_bgra_premul = (format == HAL_TEX_FMT_BGRA8888_PREMUL);
    t->gen = ++ctx->tex_gen;
    t->handle = kms_make_handle(t->gen, idx);
    t->width = width;
    t->height = height;
    t->format = format;
    t->cpu_pixels = buf;
    t->dirty = true;
    t->dirty_x0 = 0;
    t->dirty_y0 = 0;
    t->dirty_x1 = width;
    t->dirty_y1 = height;
    t->dmabuf_fd = -1;
    hal_handle_t h = t->handle;
    pthread_mutex_unlock(&ctx->tex_lock);
    return h;
}

void hal_texture_upload_region(hal_ctx_t *ctx, hal_handle_t texture_id,
                               uint32_t x, uint32_t y, uint32_t w, uint32_t h,
                               const void *pixels, uint32_t stride) {
    if (!ctx || !pixels || w == 0 || h == 0) return;
    uint32_t idx = kms_handle_index(texture_id);
    if (idx >= KMS_MAX_TEXTURES) return;

    pthread_mutex_lock(&ctx->tex_lock);
    struct kms_texture_slot *t = &ctx->textures[idx];
    if (!t->in_use || t->gen != kms_handle_gen(texture_id) || !t->cpu_pixels) {
        pthread_mutex_unlock(&ctx->tex_lock);
        return;
    }
    if (x >= t->width || y >= t->height) {
        pthread_mutex_unlock(&ctx->tex_lock);
        return;
    }
    if (x + w > t->width)  w = t->width - x;
    if (y + h > t->height) h = t->height - y;
    if (stride == 0) stride = w * 4u;

    const uint8_t *src = (const uint8_t *)pixels;
    uint32_t dst_stride = t->width * 4u;
    for (uint32_t row = 0; row < h; row++) {
        uint8_t *dst_row = t->cpu_pixels + (size_t)(y + row) * dst_stride + (size_t)x * 4u;
        const uint8_t *src_row = src + (size_t)row * stride;
        if (t->is_bgra_premul) {
            memcpy(dst_row, src_row, (size_t)w * 4u);
        } else {
            /* Straight RGBA -> premultiplied RGBA */
            for (uint32_t col = 0; col < w; col++) {
                uint32_t r = src_row[col * 4u + 0u];
                uint32_t g = src_row[col * 4u + 1u];
                uint32_t b = src_row[col * 4u + 2u];
                uint32_t a = src_row[col * 4u + 3u];
                dst_row[col * 4u + 0u] = (uint8_t)((r * a + 127u) / 255u);
                dst_row[col * 4u + 1u] = (uint8_t)((g * a + 127u) / 255u);
                dst_row[col * 4u + 2u] = (uint8_t)((b * a + 127u) / 255u);
                dst_row[col * 4u + 3u] = (uint8_t)a;
            }
        }
    }
    if (!t->dirty) {
        t->dirty = true;
        t->dirty_x0 = x;
        t->dirty_y0 = y;
        t->dirty_x1 = x + w;
        t->dirty_y1 = y + h;
    } else {
        if (x < t->dirty_x0) t->dirty_x0 = x;
        if (y < t->dirty_y0) t->dirty_y0 = y;
        if (x + w > t->dirty_x1) t->dirty_x1 = x + w;
        if (y + h > t->dirty_y1) t->dirty_y1 = y + h;
    }
    pthread_mutex_unlock(&ctx->tex_lock);
}

void hal_texture_destroy(hal_ctx_t *ctx, hal_handle_t texture_id) {
    if (!ctx || texture_id == HAL_HANDLE_NULL) return;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_DESTROY_TEX,
        .target_tex_id = texture_id,
    };
    if (!kms_gl_submit_req(ctx, &req)) {
        uint32_t idx = kms_handle_index(texture_id);
        if (idx < KMS_MAX_TEXTURES) {
            pthread_mutex_lock(&ctx->tex_lock);
            struct kms_texture_slot *t = &ctx->textures[idx];
            if (t->in_use && t->gen == kms_handle_gen(texture_id)) {
                free(t->cpu_pixels);
                t->cpu_pixels = NULL;
                t->in_use = false;
            }
            pthread_mutex_unlock(&ctx->tex_lock);
        }
    }
}

/* --------------------------------------------------------------------------
 * Framebuffer Readback (glReadPixels on headless FBO or active scanout)
 * -------------------------------------------------------------------------- */
int hal_capture_rgba(hal_ctx_t *ctx, hal_handle_t output_id,
                     uint8_t *out_rgba, uint32_t max_bytes,
                     uint32_t *out_width, uint32_t *out_height) {
    if (!ctx || !out_rgba || max_bytes == 0) return -1;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_CAPTURE_RGBA,
        .output_id = output_id,
        .capture_out = out_rgba,
        .capture_cap = max_bytes,
    };
    if (!kms_gl_submit_req(ctx, &req) || req.out_rc != 0) return -1;
    if (out_width)  *out_width  = req.out_w;
    if (out_height) *out_height = req.out_h;
    return 0;
}

/* --------------------------------------------------------------------------
 * Tier 0 GPU Shader & Shared-Context GPU-UI Pipeline Entrypoints
 * -------------------------------------------------------------------------- */
int hal_shader_supported(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    return atomic_load_explicit(&ctx->shader_supported, memory_order_acquire) ? 1 : 0;
}

int hal_shader_gles_version(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    return atomic_load_explicit(&ctx->gles_version, memory_order_acquire);
}

hal_handle_t hal_shader_create(hal_ctx_t *ctx, const char *frag_glsl,
                               char *err_buf, uint32_t err_cap) {
    if (!ctx || !frag_glsl) return HAL_HANDLE_NULL;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_SHADER_CREATE,
        .frag_glsl = frag_glsl,
        .err_buf = err_buf,
        .err_cap = err_cap,
    };
    if (!kms_gl_submit_req(ctx, &req)) return HAL_HANDLE_NULL;
    return req.out_handle;
}

void hal_shader_destroy(hal_ctx_t *ctx, hal_handle_t shader_id) {
    if (!ctx || shader_id == HAL_HANDLE_NULL) return;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_SHADER_DESTROY,
        .shader_id = shader_id,
    };
    kms_gl_submit_req(ctx, &req);
}

hal_handle_t hal_shader_target_create(hal_ctx_t *ctx, uint32_t width, uint32_t height) {
    if (!ctx || width == 0 || height == 0) return HAL_HANDLE_NULL;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_TARGET_CREATE,
        .width = width,
        .height = height,
    };
    if (!kms_gl_submit_req(ctx, &req)) return HAL_HANDLE_NULL;
    return req.out_handle;
}

int hal_shader_render(hal_ctx_t *ctx, hal_handle_t shader_id,
                      hal_handle_t target_tex_id,
                      float time_sec, float scale,
                      const hal_shader_uniform_t *uniforms, uint32_t uniform_count) {
    if (!ctx) return -1;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_SHADER_RENDER,
        .shader_id = shader_id,
        .target_tex_id = target_tex_id,
        .time_sec = time_sec,
        .scale = scale,
        .uniforms = uniforms,
        .uniform_count = uniform_count,
    };
    if (!kms_gl_submit_req(ctx, &req)) return -1;
    return req.out_rc;
}

hal_handle_t hal_shader_import_dmabuf(hal_ctx_t *ctx, hal_handle_t existing_tex_id,
                                      int dmabuf_fd, uint32_t width, uint32_t height,
                                      uint32_t drm_format, uint32_t stride,
                                      uint32_t offset, uint64_t modifier) {
    if (!ctx) return HAL_HANDLE_NULL;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_IMPORT_DMABUF,
        .target_tex_id = existing_tex_id,
        .dmabuf_fd = dmabuf_fd,
        .width = width,
        .height = height,
        .drm_format = drm_format,
        .stride = stride,
        .offset = offset,
        .modifier = modifier,
    };
    if (!kms_gl_submit_req(ctx, &req)) return HAL_HANDLE_NULL;
    return req.out_handle;
}

hal_handle_t hal_shader_create_pipeline(hal_ctx_t *ctx,
                                        const char *vert_glsl,
                                        const char *frag_glsl,
                                        char *err_buf, uint32_t err_cap) {
    if (!ctx || !vert_glsl || !frag_glsl) return HAL_HANDLE_NULL;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_CREATE_PIPELINE,
        .vert_glsl = vert_glsl,
        .frag_glsl = frag_glsl,
        .err_buf = err_buf,
        .err_cap = err_cap,
    };
    if (!kms_gl_submit_req(ctx, &req)) return HAL_HANDLE_NULL;
    return req.out_handle;
}

uint32_t hal_shader_upload_atlas(hal_ctx_t *ctx, uint32_t existing_tex,
                                 uint32_t width, uint32_t height,
                                 const uint8_t *rgba_pixels) {
    if (!ctx || !rgba_pixels || width == 0 || height == 0) return 0u;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_UPLOAD_ATLAS,
        .atlas_tex = existing_tex,
        .width = width,
        .height = height,
        .atlas_pixels = rgba_pixels,
    };
    if (!kms_gl_submit_req(ctx, &req)) return 0u;
    return req.out_u32;
}

int hal_shader_draw_ui_batch(hal_ctx_t *ctx, hal_handle_t pipe_id,
                             hal_handle_t target_tex_id,
                             uint32_t atlas_tex,
                             const float *instances,
                             uint32_t instance_count,
                             uint32_t flags,
                             float cr, float cg, float cb, float ca) {
    if (!ctx) return -1;
    struct kms_gl_req req = {
        .op = KMS_GL_OP_DRAW_UI_BATCH,
        .shader_id = pipe_id,
        .target_tex_id = target_tex_id,
        .atlas_tex = atlas_tex,
        .ui_instances = instances,
        .ui_count = instance_count,
        .ui_flags = flags,
        .clear_rgba = { cr, cg, cb, ca },
    };
    if (!kms_gl_submit_req(ctx, &req)) return -1;
    return req.out_rc;
}

void hal_shader_set_ui_env(hal_ctx_t *ctx, float x, float y, float z, float w) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->gl_lock);
    ctx->ui_env[0] = x;
    ctx->ui_env[1] = y;
    ctx->ui_env[2] = z;
    ctx->ui_env[3] = w;
    pthread_mutex_unlock(&ctx->gl_lock);
}

void hal_shader_set_ui_ptr(hal_ctx_t *ctx, float style, float radius_px,
                           float intensity, float flags) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->gl_lock);
    ctx->ui_ptr[0] = style;
    ctx->ui_ptr[1] = radius_px;
    ctx->ui_ptr[2] = intensity;
    ctx->ui_ptr[3] = flags;
    pthread_mutex_unlock(&ctx->gl_lock);
}

/* out_lock protects selection, frame history and handle reuse together. */
static void invalidate_filter(struct kms_output *o) {
    o->decay_tail_until_ns = 0;
    o->pp_temp_valid = false;
    o->last_presented_commit = 0;
}

static void notify_filter_change(hal_ctx_t *ctx) {
    atomic_fetch_add_explicit(&ctx->disp_gen, 1u, memory_order_acq_rel);
    atomic_store_explicit(&ctx->disp_dirty, true, memory_order_release);
    kms_wake_render_thread(ctx);
}

int hal_set_display_filter(hal_ctx_t *ctx, const hal_display_filter_cfg_t *cfg) {
    if (!ctx) return -1;
    const hal_display_filter_cfg_t off = {0};
    if (!cfg) cfg = &off;
    bool redraw = false;
    pthread_mutex_lock(&ctx->out_lock);
    if (memcmp(&ctx->disp_cfg, cfg, sizeof(*cfg)) != 0) {
        ctx->disp_cfg = *cfg;
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            struct kms_output *o = &ctx->outputs[i];
            if (o->in_use && !o->filter_overridden) {
                invalidate_filter(o);
                redraw = true;
            }
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    if (redraw) notify_filter_change(ctx);
    return 0;
}

int hal_set_output_display_filter(hal_ctx_t *ctx, hal_handle_t output,
                                  const hal_display_filter_cfg_t *cfg) {
    uint32_t index = kms_handle_index(output);
    if (!ctx || index >= KMS_MAX_OUTPUTS) return -1;
    pthread_mutex_lock(&ctx->out_lock);
    struct kms_output *o = &ctx->outputs[index];
    if (!o->in_use || o->handle != output) {
        pthread_mutex_unlock(&ctx->out_lock);
        return -1;
    }
    bool changed = memcmp(kms_output_filter(ctx, o), cfg ? cfg : &ctx->disp_cfg,
                          sizeof(o->filter)) != 0;
    o->filter_overridden = cfg != NULL;
    if (cfg) o->filter = *cfg;
    if (changed) invalidate_filter(o);
    pthread_mutex_unlock(&ctx->out_lock);
    if (changed) notify_filter_change(ctx);
    return 0;
}

void kms_warp_pointer_for_display(hal_ctx_t *ctx, float in_x, float in_y,
                                  float *out_x, float *out_y) {
    *out_x = in_x;
    *out_y = in_y;
    if (!ctx) return;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        struct kms_output *o = &ctx->outputs[i];
        if (!o->in_use || !o->enabled) continue;
        uint32_t lw_u = 0, lh_u = 0;
        kms_output_logical_size(o, &lw_u, &lh_u);
        float ox = (float)o->x;
        float oy = (float)o->y;
        float lw = (float)(lw_u ? lw_u : o->width);
        float lh = (float)(lh_u ? lh_u : o->height);
        if (in_x >= ox && in_x < ox + lw && in_y >= oy && in_y < oy + lh) {
            const hal_display_filter_cfg_t *cfg = kms_output_filter(ctx, o);
            if (!cfg->family || !cfg->quality || cfg->curvature <= 0.0001f) break;
            float k = cfg->curvature * 2.2f;
            float u = (in_x - ox) / lw;
            if (cfg->ab_split > 0.002f && u < cfg->ab_split) break;
            float v = (in_y - oy) / lh;
            float cx = u * 2.0f - 1.0f;
            float cy = v * 2.0f - 1.0f;
            float r2 = cx * cx + cy * cy;
            cx *= (1.0f + k * r2);
            cy *= (1.0f + k * r2);
            float wu = cx * 0.5f + 0.5f;
            float wv = cy * 0.5f + 0.5f;
            if (wu < 0.0f) wu = 0.0f;
            if (wu > 1.0f) wu = 1.0f;
            if (wv < 0.0f) wv = 0.0f;
            if (wv > 1.0f) wv = 1.0f;
            *out_x = ox + wu * lw;
            *out_y = oy + wv * lh;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
}
