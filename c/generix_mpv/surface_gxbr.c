/*
 * c/generix_mpv/surface_gxbr.c — Direct zero-Wayland libmpv -> GXBR v2 surface adapter.
 *
 * Negotiates two presentation paths cleanly without Wayland/wlroots:
 *   1. :dmabuf — Surfaceless DRM/GBM/EGL GLES3/2 context + 2-slot GBM BO ring
 *      exported via EGL_LINUX_DMA_BUF_EXT -> FBO -> libmpv OpenGL render context
 *      -> KMS_B2K_SURFACE_COMMIT_DMABUF (zero CPU pixel copies).
 *   2. :shm    — libmpv SW render context ("bgr0") -> persistent memfd
 *      -> KMS_B2K_SURFACE_COMMIT_SHM (universal fallback for llvmpipe, ARM64,
 *      and headless tests).
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "generix_mpv.h"

#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <unistd.h>

#ifdef GMPV_HAVE_GL_DMABUF
#include <drm_fourcc.h>
#include <mpv/render_gl.h>
#ifndef DRM_FORMAT_MOD_INVALID
#define DRM_FORMAT_MOD_INVALID ((1ULL << 56) - 1ULL)
#endif
#ifndef EGL_PLATFORM_GBM_KHR
#define EGL_PLATFORM_GBM_KHR 0x31D7
#endif
#endif

static uint32_t clamp_dim(uint32_t v, uint32_t lo, uint32_t hi) {
    if (v < lo) return lo;
    if (v > hi) return hi;
    return v;
}

/* --------------------------------------------------------------------------
 * SHM memfd backing store (:shm and :headless modes)
 * -------------------------------------------------------------------------- */
static void shm_release(gmpv_daemon_t *d) {
    if (d->shm_map && d->shm_size > 0) {
        munmap(d->shm_map, d->shm_size);
    }
    if (d->shm_fd >= 0) {
        close(d->shm_fd);
    }
    d->shm_map = NULL;
    d->shm_fd = -1;
    d->shm_size = 0;
    d->shm_w = 0;
    d->shm_h = 0;
    d->shm_fd_sent = false;
}

static bool shm_ensure(gmpv_daemon_t *d, uint32_t w, uint32_t h) {
    uint32_t stride = w * 4u;
    size_t need = (size_t)stride * (size_t)h;
    if (need == 0) return false;
    if (d->shm_fd >= 0 && d->shm_map && d->shm_size >= need &&
        d->shm_w == w && d->shm_h == h) {
        return true;
    }
    shm_release(d);
    int fd = memfd_create("generix-mpv-shm", MFD_CLOEXEC);
    if (fd < 0) return false;
    if (ftruncate(fd, (off_t)need) < 0) {
        close(fd);
        return false;
    }
    void *ptr = mmap(NULL, need, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
    if (ptr == MAP_FAILED) {
        close(fd);
        return false;
    }
    memset(ptr, 0, need);
    d->shm_fd = fd;
    d->shm_map = (uint8_t *)ptr;
    d->shm_size = need;
    d->shm_w = w;
    d->shm_h = h;
    d->shm_fd_sent = false;
    return true;
}

static uint32_t sample_bgr0_rgb(const uint8_t *buf, uint32_t w, uint32_t h, uint32_t x, uint32_t y) {
    if (!buf || w == 0 || h == 0) return 0;
    if (x >= w) x = w - 1u;
    if (y >= h) y = h - 1u;
    const uint8_t *px = buf + ((size_t)y * (size_t)w + (size_t)x) * 4u;
    /* bgr0 memory layout: px[0]=B, px[1]=G, px[2]=R */
    return ((uint32_t)px[2] << 16) | ((uint32_t)px[1] << 8) | (uint32_t)px[0];
}

/* --------------------------------------------------------------------------
 * DRM/GBM/EGL zero-copy DMA-BUF 2-slot FBO ring (:dmabuf mode)
 * -------------------------------------------------------------------------- */
#ifdef GMPV_HAVE_GL_DMABUF
static void dmabuf_slot_destroy(gmpv_daemon_t *d, gmpv_dmabuf_slot_t *s) {
    if (!s) return;
    if (s->fbo) {
        glDeleteFramebuffers(1, &s->fbo);
        s->fbo = 0;
    }
    if (s->tex) {
        glDeleteTextures(1, &s->tex);
        s->tex = 0;
    }
    if (s->egl_image != EGL_NO_IMAGE_KHR && d->egl_dpy != EGL_NO_DISPLAY && d->fn_eglDestroyImageKHR) {
        d->fn_eglDestroyImageKHR(d->egl_dpy, s->egl_image);
        s->egl_image = EGL_NO_IMAGE_KHR;
    }
    for (int i = 0; i < KMS_BRIDGE_MAX_FDS; i++) {
        if (s->fds[i] >= 0) {
            close(s->fds[i]);
            s->fds[i] = -1;
        }
    }
    if (s->bo) {
        gbm_bo_destroy(s->bo);
        s->bo = NULL;
    }
    s->n_planes = 0;
    s->width = 0;
    s->height = 0;
}

static bool dmabuf_slot_alloc(gmpv_daemon_t *d, gmpv_dmabuf_slot_t *s, uint32_t w, uint32_t h) {
    if (s->bo && s->fbo && s->width == w && s->height == h) return true;
    dmabuf_slot_destroy(d, s);
    for (int i = 0; i < KMS_BRIDGE_MAX_FDS; i++) s->fds[i] = -1;
    s->egl_image = EGL_NO_IMAGE_KHR;

    struct gbm_bo *bo = gbm_bo_create(d->gbm, w, h, GBM_FORMAT_XRGB8888, GBM_BO_USE_RENDERING);
    if (!bo) {
        bo = gbm_bo_create(d->gbm, w, h, GBM_FORMAT_ARGB8888, GBM_BO_USE_RENDERING);
    }
    if (!bo) return false;

    uint32_t fmt = gbm_bo_get_format(bo);
    uint64_t mod = gbm_bo_get_modifier(bo);
    int n_planes = gbm_bo_get_plane_count(bo);
    if (n_planes < 1) n_planes = 1;
    if (n_planes > KMS_BRIDGE_MAX_FDS) n_planes = KMS_BRIDGE_MAX_FDS;

    for (int p = 0; p < n_planes; p++) {
        int pfd = gbm_bo_get_fd_for_plane(bo, p);
        if (pfd < 0 && p == 0) pfd = gbm_bo_get_fd(bo);
        if (pfd < 0) {
            gbm_bo_destroy(bo);
            for (int k = 0; k < p; k++) { close(s->fds[k]); s->fds[k] = -1; }
            return false;
        }
        s->fds[p] = pfd;
        s->strides[p] = gbm_bo_get_stride_for_plane(bo, p);
        if (s->strides[p] == 0 && p == 0) s->strides[p] = gbm_bo_get_stride(bo);
        s->offsets[p] = gbm_bo_get_offset(bo, p);
    }
    s->bo = bo;
    s->drm_format = fmt;
    s->modifier = mod;
    s->n_planes = (uint32_t)n_planes;

    static const EGLint k_fd_attr[4] = {
        EGL_DMA_BUF_PLANE0_FD_EXT, EGL_DMA_BUF_PLANE1_FD_EXT,
        EGL_DMA_BUF_PLANE2_FD_EXT, EGL_DMA_BUF_PLANE3_FD_EXT
    };
    static const EGLint k_off_attr[4] = {
        EGL_DMA_BUF_PLANE0_OFFSET_EXT, EGL_DMA_BUF_PLANE1_OFFSET_EXT,
        EGL_DMA_BUF_PLANE2_OFFSET_EXT, EGL_DMA_BUF_PLANE3_OFFSET_EXT
    };
    static const EGLint k_pitch_attr[4] = {
        EGL_DMA_BUF_PLANE0_PITCH_EXT, EGL_DMA_BUF_PLANE1_PITCH_EXT,
        EGL_DMA_BUF_PLANE2_PITCH_EXT, EGL_DMA_BUF_PLANE3_PITCH_EXT
    };
    static const EGLint k_mod_lo[4] = {
        EGL_DMA_BUF_PLANE0_MODIFIER_LO_EXT, EGL_DMA_BUF_PLANE1_MODIFIER_LO_EXT,
        EGL_DMA_BUF_PLANE2_MODIFIER_LO_EXT, EGL_DMA_BUF_PLANE3_MODIFIER_LO_EXT
    };
    static const EGLint k_mod_hi[4] = {
        EGL_DMA_BUF_PLANE0_MODIFIER_HI_EXT, EGL_DMA_BUF_PLANE1_MODIFIER_HI_EXT,
        EGL_DMA_BUF_PLANE2_MODIFIER_HI_EXT, EGL_DMA_BUF_PLANE3_MODIFIER_HI_EXT
    };

    bool has_mod = (mod != DRM_FORMAT_MOD_INVALID);
    EGLint attrs[64];
    int k = 0;
    attrs[k++] = EGL_WIDTH;                attrs[k++] = (EGLint)w;
    attrs[k++] = EGL_HEIGHT;               attrs[k++] = (EGLint)h;
    attrs[k++] = EGL_LINUX_DRM_FOURCC_EXT; attrs[k++] = (EGLint)fmt;
    for (uint32_t p = 0; p < s->n_planes; p++) {
        attrs[k++] = k_fd_attr[p];    attrs[k++] = s->fds[p];
        attrs[k++] = k_off_attr[p];   attrs[k++] = (EGLint)s->offsets[p];
        attrs[k++] = k_pitch_attr[p]; attrs[k++] = (EGLint)s->strides[p];
        if (has_mod) {
            attrs[k++] = k_mod_lo[p]; attrs[k++] = (EGLint)(mod & 0xFFFFFFFFu);
            attrs[k++] = k_mod_hi[p]; attrs[k++] = (EGLint)(mod >> 32);
        }
    }
    attrs[k++] = EGL_NONE;

    EGLImageKHR img = d->fn_eglCreateImageKHR(
        d->egl_dpy, EGL_NO_CONTEXT, EGL_LINUX_DMA_BUF_EXT, NULL, attrs);
    if (img == EGL_NO_IMAGE_KHR && s->n_planes == 1u) {
        EGLint fb_attrs[] = {
            EGL_WIDTH, (EGLint)w,
            EGL_HEIGHT, (EGLint)h,
            EGL_LINUX_DRM_FOURCC_EXT, (EGLint)fmt,
            EGL_DMA_BUF_PLANE0_FD_EXT, s->fds[0],
            EGL_DMA_BUF_PLANE0_OFFSET_EXT, (EGLint)s->offsets[0],
            EGL_DMA_BUF_PLANE0_PITCH_EXT, (EGLint)s->strides[0],
            EGL_NONE
        };
        img = d->fn_eglCreateImageKHR(
            d->egl_dpy, EGL_NO_CONTEXT, EGL_LINUX_DMA_BUF_EXT, NULL, fb_attrs);
    }
    if (img == EGL_NO_IMAGE_KHR) {
        dmabuf_slot_destroy(d, s);
        return false;
    }
    s->egl_image = img;

    glGenTextures(1, &s->tex);
    glBindTexture(GL_TEXTURE_2D, s->tex);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
    d->fn_glEGLImageTargetTexture2DOES(GL_TEXTURE_2D, (GLeglImageOES)img);
    glBindTexture(GL_TEXTURE_2D, 0);

    glGenFramebuffers(1, &s->fbo);
    glBindFramebuffer(GL_FRAMEBUFFER, s->fbo);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, s->tex, 0);
    GLenum st = glCheckFramebufferStatus(GL_FRAMEBUFFER);
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
    if (st != GL_FRAMEBUFFER_COMPLETE) {
        dmabuf_slot_destroy(d, s);
        return false;
    }

    s->width = w;
    s->height = h;
    return true;
}

static void gl_dmabuf_shutdown(gmpv_daemon_t *d) {
    if (d->egl_dpy != EGL_NO_DISPLAY && d->egl_ctx != EGL_NO_CONTEXT) {
        eglMakeCurrent(d->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, d->egl_ctx);
        for (int i = 0; i < GMPV_DMABUF_SLOTS; i++) {
            dmabuf_slot_destroy(d, &d->ring[i]);
        }
        eglMakeCurrent(d->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, EGL_NO_CONTEXT);
        eglDestroyContext(d->egl_dpy, d->egl_ctx);
        d->egl_ctx = EGL_NO_CONTEXT;
    }
    if (d->egl_dpy != EGL_NO_DISPLAY) {
        eglTerminate(d->egl_dpy);
        d->egl_dpy = EGL_NO_DISPLAY;
    }
    if (d->gbm) {
        gbm_device_destroy(d->gbm);
        d->gbm = NULL;
    }
    if (d->drm_fd >= 0) {
        close(d->drm_fd);
        d->drm_fd = -1;
    }
}

static int open_drm_render_node(void) {
    const char *env_dev = getenv("GENERIX_MPV_DRM_DEVICE");
    if (env_dev && env_dev[0]) {
        int fd = open(env_dev, O_RDWR | O_CLOEXEC);
        if (fd >= 0) return fd;
    }
    for (int i = 128; i < 136; i++) {
        char path[64];
        snprintf(path, sizeof(path), "/dev/dri/renderD%d", i);
        int fd = open(path, O_RDWR | O_CLOEXEC);
        if (fd >= 0) return fd;
    }
    return -1;
}

static bool gl_dmabuf_init(gmpv_daemon_t *d) {
    d->drm_fd = -1;
    d->egl_dpy = EGL_NO_DISPLAY;
    d->egl_ctx = EGL_NO_CONTEXT;
    for (int i = 0; i < GMPV_DMABUF_SLOTS; i++) {
        for (int p = 0; p < KMS_BRIDGE_MAX_FDS; p++) d->ring[i].fds[p] = -1;
        d->ring[i].egl_image = EGL_NO_IMAGE_KHR;
    }

    int drm_fd = open_drm_render_node();
    if (drm_fd < 0) return false;
    struct gbm_device *gbm = gbm_create_device(drm_fd);
    if (!gbm) {
        close(drm_fd);
        return false;
    }

    d->drm_fd = drm_fd;
    d->gbm = gbm;
    d->fn_eglGetPlatformDisplayEXT =
        (PFNEGLGETPLATFORMDISPLAYEXTPROC)eglGetProcAddress("eglGetPlatformDisplayEXT");
    d->fn_eglCreateImageKHR =
        (PFNEGLCREATEIMAGEKHRPROC)eglGetProcAddress("eglCreateImageKHR");
    d->fn_eglDestroyImageKHR =
        (PFNEGLDESTROYIMAGEKHRPROC)eglGetProcAddress("eglDestroyImageKHR");
    d->fn_glEGLImageTargetTexture2DOES =
        (PFNGLEGLIMAGETARGETTEXTURE2DOESPROC)eglGetProcAddress("glEGLImageTargetTexture2DOES");

    if (!d->fn_eglCreateImageKHR || !d->fn_eglDestroyImageKHR || !d->fn_glEGLImageTargetTexture2DOES) {
        gl_dmabuf_shutdown(d);
        return false;
    }

    EGLDisplay dpy = EGL_NO_DISPLAY;
    if (d->fn_eglGetPlatformDisplayEXT) {
        dpy = d->fn_eglGetPlatformDisplayEXT(EGL_PLATFORM_GBM_KHR, gbm, NULL);
    }
    if (dpy == EGL_NO_DISPLAY) {
        dpy = eglGetDisplay((EGLNativeDisplayType)gbm);
    }
    if (dpy == EGL_NO_DISPLAY) {
        gl_dmabuf_shutdown(d);
        return false;
    }
    d->egl_dpy = dpy;

    EGLint major = 0, minor = 0;
    if (!eglInitialize(dpy, &major, &minor)) {
        gl_dmabuf_shutdown(d);
        return false;
    }
    if (!eglBindAPI(EGL_OPENGL_ES_API)) {
        gl_dmabuf_shutdown(d);
        return false;
    }

    const char *exts = eglQueryString(dpy, EGL_EXTENSIONS);
    if (!exts || !strstr(exts, "EGL_KHR_surfaceless_context") ||
        !strstr(exts, "EGL_EXT_image_dma_buf_import")) {
        gl_dmabuf_shutdown(d);
        return false;
    }

    EGLConfig cfg = NULL;
    bool has_no_cfg = (strstr(exts, "EGL_KHR_no_config_context") != NULL);
    if (!has_no_cfg) {
        static const EGLint cfg_attrs[] = {
            EGL_RENDERABLE_TYPE, EGL_OPENGL_ES2_BIT,
            EGL_RED_SIZE, 8, EGL_GREEN_SIZE, 8, EGL_BLUE_SIZE, 8,
            EGL_NONE
        };
        EGLint ncfg = 0;
        if (!eglChooseConfig(dpy, cfg_attrs, &cfg, 1, &ncfg) || ncfg < 1) {
            gl_dmabuf_shutdown(d);
            return false;
        }
    }

    /* Prefer GLES 3.0 for modern mpv GPU video shaders, fall back to GLES 2.0 */
    static const EGLint ctx_attrs_3[] = { EGL_CONTEXT_CLIENT_VERSION, 3, EGL_NONE };
    static const EGLint ctx_attrs_2[] = { EGL_CONTEXT_CLIENT_VERSION, 2, EGL_NONE };
    EGLContext ctx = eglCreateContext(dpy, cfg, EGL_NO_CONTEXT, ctx_attrs_3);
    if (ctx == EGL_NO_CONTEXT) {
        ctx = eglCreateContext(dpy, cfg, EGL_NO_CONTEXT, ctx_attrs_2);
    }
    if (ctx == EGL_NO_CONTEXT) {
        gl_dmabuf_shutdown(d);
        return false;
    }
    d->egl_ctx = ctx;

    if (!eglMakeCurrent(dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, ctx)) {
        gl_dmabuf_shutdown(d);
        return false;
    }

    /* Verify that a real GBM DMA-BUF BO can be bound as an FBO color attachment */
    if (!dmabuf_slot_alloc(d, &d->ring[0], d->width, d->height) ||
        !dmabuf_slot_alloc(d, &d->ring[1], d->width, d->height)) {
        gl_dmabuf_shutdown(d);
        return false;
    }

    if (d->debug) {
        fprintf(stderr, "generix-mpv: DRM/GBM/EGL DMA-BUF ready (%s, %ux%u fmt=0x%x mod=0x%llx)\n",
                (const char *)glGetString(GL_RENDERER), d->width, d->height,
                d->ring[0].drm_format, (unsigned long long)d->ring[0].modifier);
    }
    return true;
}
#endif

/* --------------------------------------------------------------------------
 * GXBR v2 AF_UNIX SOCK_SEQPACKET connection & lifecycle
 * -------------------------------------------------------------------------- */
static bool gxbr_connect(gmpv_daemon_t *d, const char *sock_path) {
    if (!sock_path || !sock_path[0]) return false;
    int fd = socket(AF_UNIX, SOCK_SEQPACKET | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (fd < 0) return false;
    struct sockaddr_un addr;
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    snprintf(addr.sun_path, sizeof(addr.sun_path), "%.107s", sock_path);
    if (connect(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        close(fd);
        return false;
    }
    d->gxbr_fd = fd;
    kms_b2k_hello_v2_t hello;
    memset(&hello, 0, sizeof(hello));
    hello.peer_kind = GXBR_PEER_NATIVE_GENERIX;
    snprintf(hello.host_label, sizeof(hello.host_label), "generix-mpv");
    kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_HELLO_V2, 0, &hello, sizeof(hello), -1);
    return true;
}

bool gmpv_surface_init(gmpv_daemon_t *d) {
    d->width = clamp_dim(d->width ? d->width : GMPV_DEFAULT_W, GMPV_MIN_DIM, GMPV_MAX_W);
    d->height = clamp_dim(d->height ? d->height : GMPV_DEFAULT_H, GMPV_MIN_DIM, GMPV_MAX_H);
    d->bridge_id = 1u;
    d->visible = true;
    d->shm_fd = -1;
    d->gxbr_fd = -1;

    /* Prevent libmpv/EGL from probing any ambient Wayland socket in GXBR mode. */
    unsetenv("WAYLAND_DISPLAY");
    unsetenv("WAYLAND_SOCKET");

    if (d->headless_mode || !d->gxbr_sock_path[0]) {
        d->render_mode = GMPV_RENDER_HEADLESS;
        return shm_ensure(d, d->width, d->height);
    }

    if (!gxbr_connect(d, d->gxbr_sock_path)) {
        fprintf(stderr, "generix-mpv: failed to connect to GXBR socket %s (%s)\n",
                d->gxbr_sock_path, strerror(errno));
        return false;
    }

    bool want_shm = d->force_shm || (getenv("GENERIX_MPV_SHM") != NULL);
#ifdef GMPV_HAVE_GL_DMABUF
    if (!want_shm && gl_dmabuf_init(d)) {
        d->render_mode = GMPV_RENDER_DMABUF;
        return true;
    }
    if (!want_shm && d->debug) {
        fprintf(stderr, "generix-mpv: DMA-BUF init unavailable, falling back to SHM\n");
    }
#else
    (void)want_shm;
#endif

    d->render_mode = GMPV_RENDER_SHM;
    return shm_ensure(d, d->width, d->height);
}

bool gmpv_surface_map(gmpv_daemon_t *d) {
    if (!d || d->gxbr_fd < 0 || d->gxbr_mapped) return d && d->gxbr_mapped;
    kms_b2k_surface_map_t sm;
    memset(&sm, 0, sizeof(sm));
    sm.kind = 1u; /* HAL_SURFACE_TOPLEVEL */
    sm.init_w = d->width;
    sm.init_h = d->height;
    sm.flags = 6u; /* bit1=CSD, bit2=deco-valid */
    snprintf(sm.app_id, sizeof(sm.app_id), "%.127s", d->surface_tag);
    snprintf(sm.title, sizeof(sm.title), "%.255s",
             d->current_title[0] ? d->current_title : d->surface_tag);
    if (kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_SURFACE_MAP, d->bridge_id,
                            &sm, sizeof(sm), -1) == 0) {
        d->gxbr_mapped = true;
        return true;
    }
    return false;
}

void gmpv_surface_unmap(gmpv_daemon_t *d) {
    if (!d || d->gxbr_fd < 0 || !d->gxbr_mapped) return;
    kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_SURFACE_UNMAP, d->bridge_id, NULL, 0, -1);
    d->gxbr_mapped = false;
    d->shm_fd_sent = false;
}

void gmpv_surface_resize(gmpv_daemon_t *d, uint32_t w, uint32_t h) {
    if (!d) return;
    w = clamp_dim(w, GMPV_MIN_DIM, GMPV_MAX_W);
    h = clamp_dim(h, GMPV_MIN_DIM, GMPV_MAX_H);
    if (w == d->width && h == d->height) return;
    d->width = w;
    d->height = h;
    if (d->render_mode == GMPV_RENDER_SHM || d->render_mode == GMPV_RENDER_HEADLESS) {
        shm_ensure(d, w, h);
    }
    /* Re-render current frame immediately at the new geometry if active */
    if (d->mpv_rc && d->visible && !d->idle_active) {
        gmpv_surface_render_frame(d);
    }
}

void gmpv_surface_set_visible(gmpv_daemon_t *d, bool visible) {
    if (!d) return;
    d->visible = visible;
    if (visible && d->gxbr_fd >= 0 && !d->gxbr_mapped) {
        gmpv_surface_map(d);
    }
}

void gmpv_surface_on_gxbr_readable(gmpv_daemon_t *d) {
    if (!d || d->gxbr_fd < 0) return;
    uint8_t payload[4096];
    for (;;) {
        kms_bridge_hdr_t hdr;
        int got_fd = -1;
        int rc = kms_bridge_recv_msg(d->gxbr_fd, &hdr, payload, sizeof(payload), &got_fd);
        if (got_fd >= 0) close(got_fd);
        if (rc == 0) {
            close(d->gxbr_fd);
            d->gxbr_fd = -1;
            d->gxbr_mapped = false;
            return;
        }
        if (rc < 0) {
            if (errno == EAGAIN || errno == EWOULDBLOCK) break;
            close(d->gxbr_fd);
            d->gxbr_fd = -1;
            d->gxbr_mapped = false;
            return;
        }
        switch (hdr.kind) {
            case KMS_K2B_SURFACE_CONFIGURE:
                if (hdr.payload_len >= sizeof(kms_k2b_configure_t)) {
                    const kms_k2b_configure_t *cfg = (const kms_k2b_configure_t *)payload;
                    if (cfg->width >= GMPV_MIN_DIM && cfg->height >= GMPV_MIN_DIM) {
                        gmpv_surface_resize(d, cfg->width, cfg->height);
                    }
                }
                break;
            case KMS_K2B_SURFACE_CLOSE:
                gmpv_engine_stop(d);
                break;
            default:
                break;
        }
    }
}

bool gmpv_surface_render_frame(gmpv_daemon_t *d) {
    if (!d || !d->mpv_rc) return false;
    if (!d->visible) return false;

    uint32_t w = d->width;
    uint32_t h = d->height;
    if (w < GMPV_MIN_DIM || h < GMPV_MIN_DIM) return false;

#ifdef GMPV_HAVE_GL_DMABUF
    if (d->render_mode == GMPV_RENDER_DMABUF) {
        if (!eglMakeCurrent(d->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, d->egl_ctx)) {
            return false;
        }
        gmpv_dmabuf_slot_t *slot = &d->ring[d->ring_idx];
        if (!dmabuf_slot_alloc(d, slot, w, h)) {
            return false;
        }
        mpv_opengl_fbo fbo = {
            .fbo = (int)slot->fbo,
            .w = (int)w,
            .h = (int)h,
            .internal_format = 0
        };
        /* libmpv OpenGL FBO rendering with flip_y=0 matches hal_kms_gl.c's
         * DMA-BUF texture orientation (verified RED-top / BLUE-bottom in KMS). */
        int flip_y = 0;
        mpv_render_param params[] = {
            { MPV_RENDER_PARAM_OPENGL_FBO, &fbo },
            { MPV_RENDER_PARAM_FLIP_Y,     &flip_y },
            { MPV_RENDER_PARAM_INVALID,    NULL }
        };
        int rc = mpv_render_context_render(d->mpv_rc, params);
        if (rc < 0) return false;
        glFinish();

        if (d->gxbr_fd >= 0) {
            if (!d->gxbr_mapped) gmpv_surface_map(d);
            kms_b2k_commit_dmabuf_t cm;
            memset(&cm, 0, sizeof(cm));
            cm.width = w;
            cm.height = h;
            cm.drm_format = slot->drm_format;
            cm.stride = slot->strides[0];
            cm.offset = slot->offsets[0];
            cm.modifier = slot->modifier;
            cm.damage_x = 0;
            cm.damage_y = 0;
            cm.damage_w = w;
            cm.damage_h = h;
            cm.logical_w = w;
            cm.logical_h = h;
            cm.n_planes = slot->n_planes;
            for (uint32_t p = 0; p < slot->n_planes; p++) {
                cm.strides[p] = slot->strides[p];
                cm.offsets[p] = slot->offsets[p];
            }
            kms_bridge_send_msg_fds(d->gxbr_fd, KMS_B2K_SURFACE_COMMIT_DMABUF,
                                    d->bridge_id, &cm, sizeof(cm),
                                    slot->fds, (int)slot->n_planes);
        }

        d->ring_idx = (d->ring_idx + 1) % GMPV_DMABUF_SLOTS;
        mpv_render_context_report_swap(d->mpv_rc);
        d->frames_rendered++;
        return true;
    }
#endif

    if (d->render_mode == GMPV_RENDER_SHM || d->render_mode == GMPV_RENDER_HEADLESS) {
        if (!shm_ensure(d, w, h)) return false;
        int sz[2] = { (int)w, (int)h };
        size_t stride = (size_t)w * 4u;
        mpv_render_param params[] = {
            { MPV_RENDER_PARAM_SW_SIZE,    sz },
            { MPV_RENDER_PARAM_SW_FORMAT,  (void *)"bgr0" },
            { MPV_RENDER_PARAM_SW_STRIDE,  &stride },
            { MPV_RENDER_PARAM_SW_POINTER, d->shm_map },
            { MPV_RENDER_PARAM_INVALID,    NULL }
        };
        int rc = mpv_render_context_render(d->mpv_rc, params);
        if (rc < 0) return false;

        d->last_top_rgb = sample_bgr0_rgb(d->shm_map, w, h, w / 2u, h / 4u);
        d->last_bot_rgb = sample_bgr0_rgb(d->shm_map, w, h, w / 2u, (h * 3u) / 4u);

        if (d->render_mode == GMPV_RENDER_SHM && d->gxbr_fd >= 0) {
            if (!d->gxbr_mapped) gmpv_surface_map(d);
            bool send_fd = !d->shm_fd_sent;
            kms_b2k_commit_shm_t cm;
            memset(&cm, 0, sizeof(cm));
            cm.width = w;
            cm.height = h;
            cm.stride = (uint32_t)stride;
            cm.format = KMS_BRIDGE_SHM_XRGB8888;
            cm.shm_size = (uint32_t)d->shm_size;
            cm.has_fd = send_fd ? 1u : 0u;
            cm.damage_x = 0;
            cm.damage_y = 0;
            cm.damage_w = w;
            cm.damage_h = h;
            cm.logical_w = w;
            cm.logical_h = h;
            if (kms_bridge_send_msg(d->gxbr_fd, KMS_B2K_SURFACE_COMMIT_SHM,
                                    d->bridge_id, &cm, sizeof(cm),
                                    send_fd ? d->shm_fd : -1) == 0) {
                d->shm_fd_sent = true;
            }
        }
        mpv_render_context_report_swap(d->mpv_rc);
        d->frames_rendered++;
        return true;
    }

    return false;
}

void gmpv_surface_shutdown(gmpv_daemon_t *d) {
    if (!d) return;
    gmpv_surface_unmap(d);
#ifdef GMPV_HAVE_GL_DMABUF
    gl_dmabuf_shutdown(d);
#endif
    shm_release(d);
    if (d->gxbr_fd >= 0) {
        close(d->gxbr_fd);
        d->gxbr_fd = -1;
    }
}
