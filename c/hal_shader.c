#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"

#include <drm_fourcc.h>
#include <errno.h>
#include <fcntl.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <wlr/interfaces/wlr_buffer.h>
#include <wlr/render/allocator.h>
#include <wlr/render/dmabuf.h>
#include <wlr/render/drm_format_set.h>
#include <wlr/render/egl.h>
#include <wlr/render/gles2.h>
#include <wlr/render/wlr_renderer.h>
#include <wlr/render/wlr_texture.h>
#include <wlr/types/wlr_buffer.h>

typedef void (*pfn_glUniform1ui_t)(GLint, GLuint);
typedef void (*pfn_glUniform2ui_t)(GLint, GLuint, GLuint);
typedef void (*pfn_glUniform3ui_t)(GLint, GLuint, GLuint, GLuint);
typedef void (*pfn_glUniform4ui_t)(GLint, GLuint, GLuint, GLuint, GLuint);
typedef void (*pfn_glVertexAttribDivisor_t)(GLuint, GLuint);
typedef void (*pfn_glDrawArraysInstanced_t)(GLenum, GLint, GLsizei, GLsizei);

static pfn_glUniform1ui_t          fn_glUniform1ui = NULL;
static pfn_glUniform2ui_t          fn_glUniform2ui = NULL;
static pfn_glUniform3ui_t          fn_glUniform3ui = NULL;
static pfn_glUniform4ui_t          fn_glUniform4ui = NULL;
static pfn_glVertexAttribDivisor_t fn_glVertexAttribDivisor = NULL;
static pfn_glDrawArraysInstanced_t fn_glDrawArraysInstanced = NULL;

static const float k_ui_unit_quad[12] = {
    0.0f, 0.0f,
    1.0f, 0.0f,
    1.0f, 1.0f,
    0.0f, 0.0f,
    1.0f, 1.0f,
    0.0f, 1.0f,
};

struct hal_dmabuf_wlr_buffer {
    struct wlr_buffer            base;
    struct wlr_dmabuf_attributes attribs;
};

static void hal_dmabuf_buf_destroy(struct wlr_buffer *wlr_buf) {
    struct hal_dmabuf_wlr_buffer *buf = wl_container_of(wlr_buf, buf, base);
    wlr_dmabuf_attributes_finish(&buf->attribs);
    free(buf);
}

static bool hal_dmabuf_buf_get_dmabuf(struct wlr_buffer *wlr_buf,
                                      struct wlr_dmabuf_attributes *attribs) {
    struct hal_dmabuf_wlr_buffer *buf = wl_container_of(wlr_buf, buf, base);
    *attribs = buf->attribs;
    return true;
}

static const struct wlr_buffer_impl hal_dmabuf_wlr_buffer_impl = {
    .destroy    = hal_dmabuf_buf_destroy,
    .get_dmabuf = hal_dmabuf_buf_get_dmabuf,
};

#define MAX_SHADER_TEX_UNITS 8u
#define MAX_SHADER_TARGET_DIM 16384u

/* Fullscreen triangle in NDC: (-1,-1)->uv(0,0) top-left of FBO/wlr_scene,
 * (3,-1)->uv(2,0), (-1,3)->uv(0,2). Zero vertical flip needed. */
static const float k_fullscreen_tri[6] = {
    -1.0f, -1.0f,
     3.0f, -1.0f,
    -1.0f,  3.0f,
};

static const char k_vert_es300[] =
    "#version 300 es\n"
    "layout(location = 0) in vec2 a_pos;\n"
    "out vec2 v_uv;\n"
    "void main() {\n"
    "    v_uv = a_pos * 0.5 + 0.5;\n"
    "    gl_Position = vec4(a_pos, 0.0, 1.0);\n"
    "}\n";

static const char k_vert_es100[] =
    "#version 100\n"
    "attribute vec2 a_pos;\n"
    "varying vec2 v_uv;\n"
    "void main() {\n"
    "    v_uv = a_pos * 0.5 + 0.5;\n"
    "    gl_Position = vec4(a_pos, 0.0, 1.0);\n"
    "}\n";

static void write_err(char *buf, uint32_t cap, const char *msg) {
    if (!buf || cap == 0) return;
    snprintf(buf, cap, "%s", msg ? msg : "");
}

static bool frag_wants_es300(const char *src) {
    if (!src) return false;
    const char *p = src;
    while (*p == ' ' || *p == '\t' || *p == '\r' || *p == '\n') p++;
    if (strncmp(p, "#version", 8) != 0) return false;
    p += 8;
    while (*p == ' ' || *p == '\t') p++;
    return strncmp(p, "300", 3) == 0;
}

/* --------------------------------------------------------------------------
 * EGL & GL State Save / Restore (never disturb wlroots' GLES2 renderer)
 * -------------------------------------------------------------------------- */
typedef struct saved_egl_ctx {
    EGLDisplay dpy;
    EGLSurface draw;
    EGLSurface read;
    EGLContext ctx;
} saved_egl_ctx_t;

static bool wlr_shader_get_egl(hal_ctx_t *ctx, EGLDisplay *out_dpy, EGLContext *out_ctx) {
    if (!ctx || !ctx->renderer || !wlr_renderer_is_gles2(ctx->renderer)) return false;
    struct wlr_egl *wlr_egl = wlr_gles2_renderer_get_egl(ctx->renderer);
    if (!wlr_egl) return false;
    EGLDisplay dpy = wlr_egl_get_display(wlr_egl);
    EGLContext egl_ctx = wlr_egl_get_context(wlr_egl);
    if (dpy == EGL_NO_DISPLAY || egl_ctx == EGL_NO_CONTEXT) return false;
    *out_dpy = dpy;
    *out_ctx = egl_ctx;
    return true;
}

static bool egl_enter(EGLDisplay target_dpy, EGLContext target_ctx, saved_egl_ctx_t *saved) {
    saved->dpy  = eglGetCurrentDisplay();
    saved->draw = eglGetCurrentSurface(EGL_DRAW);
    saved->read = eglGetCurrentSurface(EGL_READ);
    saved->ctx  = eglGetCurrentContext();
    if (saved->dpy == target_dpy && saved->ctx == target_ctx &&
        saved->draw == EGL_NO_SURFACE && saved->read == EGL_NO_SURFACE) {
        return true;
    }
    return eglMakeCurrent(target_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, target_ctx) == EGL_TRUE;
}

static void egl_leave(EGLDisplay target_dpy, const saved_egl_ctx_t *saved) {
    if (saved->dpy != EGL_NO_DISPLAY && saved->ctx != EGL_NO_CONTEXT) {
        eglMakeCurrent(saved->dpy, saved->draw, saved->read, saved->ctx);
    } else if (target_dpy != EGL_NO_DISPLAY) {
        eglMakeCurrent(target_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, EGL_NO_CONTEXT);
    }
}

typedef struct saved_gl_state {
    GLint     program;
    GLint     fbo;
    GLint     viewport[4];
    GLboolean scissor;
    GLboolean blend;
    GLboolean cull;
    GLboolean depth;
    GLint     active_tex;
    GLint     array_buf;
    GLint     attrib0_enabled;
    GLint     tex_bindings[MAX_SHADER_TEX_UNITS];
    uint32_t  tex_units_saved;
} saved_gl_state_t;

static void gl_state_save(saved_gl_state_t *st, uint32_t tex_units) {
    memset(st, 0, sizeof(*st));
    glGetIntegerv(GL_CURRENT_PROGRAM, &st->program);
    glGetIntegerv(GL_FRAMEBUFFER_BINDING, &st->fbo);
    glGetIntegerv(GL_VIEWPORT, st->viewport);
    st->scissor = glIsEnabled(GL_SCISSOR_TEST);
    st->blend   = glIsEnabled(GL_BLEND);
    st->cull    = glIsEnabled(GL_CULL_FACE);
    st->depth   = glIsEnabled(GL_DEPTH_TEST);
    glGetIntegerv(GL_ACTIVE_TEXTURE, &st->active_tex);
    glGetIntegerv(GL_ARRAY_BUFFER_BINDING, &st->array_buf);
    glGetVertexAttribiv(0, GL_VERTEX_ATTRIB_ARRAY_ENABLED, &st->attrib0_enabled);

    if (tex_units > MAX_SHADER_TEX_UNITS) tex_units = MAX_SHADER_TEX_UNITS;
    st->tex_units_saved = tex_units;
    for (uint32_t u = 0; u < tex_units; u++) {
        glActiveTexture((GLenum)(GL_TEXTURE0 + u));
        glGetIntegerv(GL_TEXTURE_BINDING_2D, &st->tex_bindings[u]);
    }
}

static void gl_state_restore(const saved_gl_state_t *st) {
    for (uint32_t u = 0; u < st->tex_units_saved; u++) {
        glActiveTexture((GLenum)(GL_TEXTURE0 + u));
        glBindTexture(GL_TEXTURE_2D, (GLuint)st->tex_bindings[u]);
    }
    glActiveTexture((GLenum)st->active_tex);
    if (st->attrib0_enabled) {
        glEnableVertexAttribArray(0);
    } else {
        glDisableVertexAttribArray(0);
    }
    glBindBuffer(GL_ARRAY_BUFFER, (GLuint)st->array_buf);
    if (st->scissor) glEnable(GL_SCISSOR_TEST); else glDisable(GL_SCISSOR_TEST);
    if (st->blend)   glEnable(GL_BLEND);        else glDisable(GL_BLEND);
    if (st->cull)    glEnable(GL_CULL_FACE);    else glDisable(GL_CULL_FACE);
    if (st->depth)   glEnable(GL_DEPTH_TEST);   else glDisable(GL_DEPTH_TEST);
    glViewport(st->viewport[0], st->viewport[1], st->viewport[2], st->viewport[3]);
    glBindFramebuffer(GL_FRAMEBUFFER, (GLuint)st->fbo);
    glUseProgram((GLuint)st->program);
}

/* --------------------------------------------------------------------------
 * Shader Compilation & Program Lookup (Tier 0 wlr_thread only)
 * -------------------------------------------------------------------------- */
static struct hal_shader_slot *find_shader(hal_ctx_t *ctx, hal_handle_t h) {
    uint32_t idx = handle_index(h);
    if (idx >= MAX_SHADERS) return NULL;
    struct hal_shader_slot *slot = &ctx->shaders[idx];
    if (!slot->in_use || slot->gen != handle_gen(h)) return NULL;
    return slot;
}

static GLint slot_get_uniform_loc(struct hal_shader_slot *slot, const char *name) {
    if (!slot || !name || !name[0]) return -1;
    for (uint32_t i = 0; i < slot->unif_cache_count; i++) {
        if (slot->unif_cache[i].ptr_hint == name) {
            return (GLint)slot->unif_cache[i].loc;
        }
    }
    for (uint32_t i = 0; i < slot->unif_cache_count; i++) {
        if (strcmp(slot->unif_cache[i].name, name) == 0) {
            slot->unif_cache[i].ptr_hint = name;
            return (GLint)slot->unif_cache[i].loc;
        }
    }
    GLint loc = glGetUniformLocation((GLuint)slot->program, name);
    if (slot->unif_cache_count < HAL_SHADER_MAX_CACHED_UNIFS) {
        struct hal_shader_unif_cache_entry *e = &slot->unif_cache[slot->unif_cache_count++];
        e->ptr_hint = name;
        snprintf(e->name, sizeof(e->name), "%s", name);
        e->loc = (int32_t)loc;
    }
    return loc;
}

static GLuint compile_stage(GLenum stage, const char *src, char *err_buf, uint32_t err_cap) {
    GLuint sh = glCreateShader(stage);
    if (sh == 0) {
        write_err(err_buf, err_cap, "glCreateShader failed");
        return 0;
    }
    glShaderSource(sh, 1, &src, NULL);
    glCompileShader(sh);
    GLint ok = GL_FALSE;
    glGetShaderiv(sh, GL_COMPILE_STATUS, &ok);
    if (ok != GL_TRUE) {
        if (err_buf && err_cap > 0) {
            GLsizei written = 0;
            glGetShaderInfoLog(sh, (GLsizei)err_cap, &written, err_buf);
            if (written == 0) {
                write_err(err_buf, err_cap,
                          stage == GL_VERTEX_SHADER ? "vertex shader compile failed"
                                                    : "fragment shader compile failed");
            }
        }
        glDeleteShader(sh);
        return 0;
    }
    return sh;
}

static GLuint compile_program_on_current_ctx(const char *frag_glsl,
                                             char *err_buf, uint32_t err_cap) {
    const char *vert_src = frag_wants_es300(frag_glsl) ? k_vert_es300 : k_vert_es100;
    GLuint vs = compile_stage(GL_VERTEX_SHADER, vert_src, err_buf, err_cap);
    if (vs == 0) return 0;
    GLuint fs = compile_stage(GL_FRAGMENT_SHADER, frag_glsl, err_buf, err_cap);
    if (fs == 0) {
        glDeleteShader(vs);
        return 0;
    }
    GLuint prog = glCreateProgram();
    if (prog == 0) {
        glDeleteShader(vs);
        glDeleteShader(fs);
        write_err(err_buf, err_cap, "glCreateProgram failed");
        return 0;
    }
    glAttachShader(prog, vs);
    glAttachShader(prog, fs);
    glBindAttribLocation(prog, 0, "a_pos");
    glLinkProgram(prog);
    glDeleteShader(vs);
    glDeleteShader(fs);

    GLint linked = GL_FALSE;
    glGetProgramiv(prog, GL_LINK_STATUS, &linked);
    if (linked != GL_TRUE) {
        if (err_buf && err_cap > 0) {
            GLsizei written = 0;
            glGetProgramInfoLog(prog, (GLsizei)err_cap, &written, err_buf);
            if (written == 0) {
                write_err(err_buf, err_cap, "shader program link failed");
            }
        }
        glDeleteProgram(prog);
        return 0;
    }
    write_err(err_buf, err_cap, "");
    return prog;
}

static struct wlr_buffer *alloc_gpu_buffer(hal_ctx_t *ctx, uint32_t width, uint32_t height,
                                           EGLDisplay dpy, EGLContext egl_ctx) {
    if (!ctx->allocator || !ctx->renderer) return NULL;
    const struct wlr_drm_format_set *fmts =
        wlr_renderer_get_texture_formats(ctx->renderer, ctx->allocator->buffer_caps);
    const uint32_t try_fourccs[2] = { DRM_FORMAT_ARGB8888, DRM_FORMAT_XRGB8888 };

    for (int i = 0; i < 2; i++) {
        const struct wlr_drm_format *fmt =
            fmts ? wlr_drm_format_set_get(fmts, try_fourccs[i]) : NULL;
        if (!fmt) continue;
        struct wlr_buffer *buf =
            wlr_allocator_create_buffer(ctx->allocator, (int)width, (int)height, fmt);
        if (!buf) continue;
        saved_egl_ctx_t saved;
        GLuint fbo = 0;
        if (egl_enter(dpy, egl_ctx, &saved)) {
            fbo = wlr_gles2_renderer_get_buffer_fbo(ctx->renderer, buf);
            if (fbo != 0) {
                GLint prev_fbo = 0;
                GLint prev_vp[4] = {0, 0, 0, 0};
                GLboolean prev_sc = glIsEnabled(GL_SCISSOR_TEST);
                glGetIntegerv(GL_FRAMEBUFFER_BINDING, &prev_fbo);
                glGetIntegerv(GL_VIEWPORT, prev_vp);
                glBindFramebuffer(GL_FRAMEBUFFER, fbo);
                glViewport(0, 0, (GLsizei)width, (GLsizei)height);
                glDisable(GL_SCISSOR_TEST);
                glClearColor(0.0f, 0.0f, 0.0f, 0.0f);
                glClear(GL_COLOR_BUFFER_BIT);
                if (prev_sc) glEnable(GL_SCISSOR_TEST);
                glViewport(prev_vp[0], prev_vp[1], prev_vp[2], prev_vp[3]);
                glBindFramebuffer(GL_FRAMEBUFFER, (GLuint)prev_fbo);
            }
            egl_leave(dpy, &saved);
        }
        if (fbo != 0) return buf;
        wlr_buffer_drop(buf);
    }

    uint64_t fallback_mods[2] = { DRM_FORMAT_MOD_LINEAR, DRM_FORMAT_MOD_INVALID };
    for (int i = 0; i < 2; i++) {
        struct wlr_drm_format fallback = {
            .format = try_fourccs[i],
            .len = 2,
            .capacity = 2,
            .modifiers = fallback_mods,
        };
        struct wlr_buffer *buf =
            wlr_allocator_create_buffer(ctx->allocator, (int)width, (int)height, &fallback);
        if (!buf) continue;
        saved_egl_ctx_t saved;
        GLuint fbo = 0;
        if (egl_enter(dpy, egl_ctx, &saved)) {
            fbo = wlr_gles2_renderer_get_buffer_fbo(ctx->renderer, buf);
            if (fbo != 0) {
                GLint prev_fbo = 0;
                GLint prev_vp[4] = {0, 0, 0, 0};
                GLboolean prev_sc = glIsEnabled(GL_SCISSOR_TEST);
                glGetIntegerv(GL_FRAMEBUFFER_BINDING, &prev_fbo);
                glGetIntegerv(GL_VIEWPORT, prev_vp);
                glBindFramebuffer(GL_FRAMEBUFFER, fbo);
                glViewport(0, 0, (GLsizei)width, (GLsizei)height);
                glDisable(GL_SCISSOR_TEST);
                glClearColor(0.0f, 0.0f, 0.0f, 0.0f);
                glClear(GL_COLOR_BUFFER_BIT);
                if (prev_sc) glEnable(GL_SCISSOR_TEST);
                glViewport(prev_vp[0], prev_vp[1], prev_vp[2], prev_vp[3]);
                glBindFramebuffer(GL_FRAMEBUFFER, (GLuint)prev_fbo);
            }
            egl_leave(dpy, &saved);
        }
        if (fbo != 0) return buf;
        wlr_buffer_drop(buf);
    }
    return NULL;
}

/* --------------------------------------------------------------------------
 * Tier 0 Request Implementations (always run on wlr_thread)
 * -------------------------------------------------------------------------- */
static void exec_shader_create(hal_ctx_t *ctx, struct hal_shader_req *req) {
    req->out_handle = HAL_HANDLE_NULL;
    if (!req->frag_glsl || !req->frag_glsl[0]) {
        write_err(req->err_buf, req->err_cap, "Empty fragment shader source");
        return;
    }
    EGLDisplay dpy = EGL_NO_DISPLAY;
    EGLContext egl_ctx = EGL_NO_CONTEXT;
    if (!wlr_shader_get_egl(ctx, &dpy, &egl_ctx)) {
        write_err(req->err_buf, req->err_cap, "wlroots GLES2 EGL context unavailable");
        return;
    }

    int free_idx = -1;
    for (uint32_t i = 0; i < MAX_SHADERS; i++) {
        if (!ctx->shaders[i].in_use) {
            free_idx = (int)i;
            break;
        }
    }
    if (free_idx < 0) {
        write_err(req->err_buf, req->err_cap, "Maximum Tier 0 shader slots exhausted");
        return;
    }

    saved_egl_ctx_t saved;
    if (!egl_enter(dpy, egl_ctx, &saved)) {
        write_err(req->err_buf, req->err_cap, "eglMakeCurrent failed on wlroots EGL context");
        return;
    }
    GLuint prog = compile_program_on_current_ctx(req->frag_glsl, req->err_buf, req->err_cap);
    GLint loc_res = prog ? glGetUniformLocation(prog, "u_resolution") : -1;
    GLint loc_time = prog ? glGetUniformLocation(prog, "u_time") : -1;
    GLint loc_scale = prog ? glGetUniformLocation(prog, "u_scale") : -1;
    egl_leave(dpy, &saved);

    if (prog == 0) return;

    struct hal_shader_slot *slot = &ctx->shaders[free_idx];
    slot->in_use = true;
    slot->gen++;
    slot->handle = make_handle(slot->gen, (uint32_t)free_idx);
    slot->program = (uint32_t)prog;
    slot->u_resolution = (int32_t)loc_res;
    slot->u_time = (int32_t)loc_time;
    slot->u_scale = (int32_t)loc_scale;
    slot->unif_cache_count = 0;
    req->out_handle = slot->handle;
}

static void exec_shader_destroy(hal_ctx_t *ctx, struct hal_shader_req *req) {
    struct hal_shader_slot *slot = find_shader(ctx, req->shader_id);
    if (!slot) return;
    GLuint prog = (GLuint)slot->program;
    slot->program = 0;
    slot->in_use = false;
    slot->handle = HAL_HANDLE_NULL;
    if (prog != 0) {
        EGLDisplay dpy = EGL_NO_DISPLAY;
        EGLContext egl_ctx = EGL_NO_CONTEXT;
        if (wlr_shader_get_egl(ctx, &dpy, &egl_ctx)) {
            saved_egl_ctx_t saved;
            if (egl_enter(dpy, egl_ctx, &saved)) {
                glDeleteProgram(prog);
                egl_leave(dpy, &saved);
            }
        }
    }
}

static void exec_shader_target_create(hal_ctx_t *ctx, struct hal_shader_req *req) {
    req->out_handle = HAL_HANDLE_NULL;
    if (req->width == 0 || req->height == 0 ||
        req->width > MAX_SHADER_TARGET_DIM || req->height > MAX_SHADER_TARGET_DIM) {
        return;
    }
    EGLDisplay dpy = EGL_NO_DISPLAY;
    EGLContext egl_ctx = EGL_NO_CONTEXT;
    if (!wlr_shader_get_egl(ctx, &dpy, &egl_ctx)) return;

    struct wlr_buffer *b0 = alloc_gpu_buffer(ctx, req->width, req->height, dpy, egl_ctx);
    if (!b0) return;
    struct wlr_buffer *b1 = alloc_gpu_buffer(ctx, req->width, req->height, dpy, egl_ctx);
    if (!b1) {
        wlr_buffer_drop(b0);
        return;
    }

    hal_handle_t h = HAL_HANDLE_NULL;
    pthread_mutex_lock(&ctx->tex_lock);
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        struct hal_texture_slot *s = &ctx->textures[i];
        if (!s->in_use && !s->pending_destroy) {
            s->in_use = true;
            s->pending_destroy = false;
            s->gen++;
            s->handle = make_handle(s->gen, i);
            s->width = req->width;
            s->height = req->height;
            s->format = HAL_TEX_FMT_BGRA8888_PREMUL;
            s->argb_pixels = NULL;
            s->wlr_buf = NULL;
            s->wlr_bufs[0] = NULL;
            s->wlr_bufs[1] = NULL;
            s->active_buf = 0;
            s->buf_dirty[0] = false;
            s->buf_dirty[1] = false;
            s->dirty = false;
            s->dirty_box_valid = false;
            s->is_gpu_target = true;
            s->gpu_bufs[0] = b0;
            s->gpu_bufs[1] = b1;
            s->gpu_active = 0;
            s->gpu_current_buf = b0;
            s->gpu_dirty = false;
            h = s->handle;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);

    if (h == HAL_HANDLE_NULL) {
        wlr_buffer_drop(b0);
        wlr_buffer_drop(b1);
        return;
    }
    req->out_handle = h;
}

static void exec_shader_render(hal_ctx_t *ctx, struct hal_shader_req *req) {
    req->out_rc = -1;
    struct hal_shader_slot *ss = find_shader(ctx, req->shader_id);
    if (!ss || ss->program == 0 || ctx->shader_quad_vbo == 0) return;

    struct wlr_buffer *dst_buf = NULL;
    uint32_t width = 0, height = 0;
    int next_idx = 0;

    pthread_mutex_lock(&ctx->tex_lock);
    uint32_t tidx = handle_index(req->target_tex_id);
    if (tidx < MAX_TEXTURES) {
        struct hal_texture_slot *ts = &ctx->textures[tidx];
        if (ts->in_use && !ts->pending_destroy &&
            ts->gen == handle_gen(req->target_tex_id) &&
            ts->is_gpu_target && ts->gpu_bufs[0] && ts->gpu_bufs[1]) {
            next_idx = 1 - ts->gpu_active;
            dst_buf = ts->gpu_bufs[next_idx];
            width = ts->width;
            height = ts->height;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (!dst_buf || width == 0 || height == 0) return;

    /* Pre-resolve any HAL_UNIFORM_TEX sampler inputs outside our eglMakeCurrent so
     * wlroots' wlr_texture_from_buffer manages its own EGL save/restore cleanly. */
    struct wlr_texture *tmp_textures[MAX_SHADER_TEX_UNITS];
    GLuint tex_gl_ids[MAX_SHADER_TEX_UNITS];
    GLenum tex_gl_targets[MAX_SHADER_TEX_UNITS];
    uint32_t tex_uniform_map[MAX_SHADER_TEX_UNITS];
    uint32_t n_tex = 0;
    memset(tmp_textures, 0, sizeof(tmp_textures));

    if (req->uniforms && req->uniform_count > 0) {
        for (uint32_t i = 0; i < req->uniform_count && n_tex < MAX_SHADER_TEX_UNITS; i++) {
            const hal_shader_uniform_t *u = &req->uniforms[i];
            if (u->kind != HAL_UNIFORM_TEX || !u->name || !u->name[0]) continue;
            struct wlr_buffer *src_buf = hal_priv_find_texture_buffer(ctx, u->v.tex_handle);
            if (!src_buf) continue;
            struct wlr_texture *tex = wlr_texture_from_buffer(ctx->renderer, src_buf);
            if (!tex) continue;
            if (!wlr_texture_is_gles2(tex)) {
                wlr_texture_destroy(tex);
                continue;
            }
            struct wlr_gles2_texture_attribs attribs;
            memset(&attribs, 0, sizeof(attribs));
            wlr_gles2_texture_get_attribs(tex, &attribs);
            if (attribs.tex == 0 || attribs.target != GL_TEXTURE_2D) {
                wlr_texture_destroy(tex);
                continue;
            }
            tmp_textures[n_tex] = tex;
            tex_gl_ids[n_tex] = attribs.tex;
            tex_gl_targets[n_tex] = attribs.target;
            tex_uniform_map[n_tex] = i;
            n_tex++;
        }
    }

    EGLDisplay dpy = EGL_NO_DISPLAY;
    EGLContext egl_ctx = EGL_NO_CONTEXT;
    if (!wlr_shader_get_egl(ctx, &dpy, &egl_ctx)) {
        for (uint32_t k = 0; k < n_tex; k++) wlr_texture_destroy(tmp_textures[k]);
        return;
    }

    saved_egl_ctx_t saved_egl;
    if (!egl_enter(dpy, egl_ctx, &saved_egl)) {
        for (uint32_t k = 0; k < n_tex; k++) wlr_texture_destroy(tmp_textures[k]);
        return;
    }

    GLuint fbo = wlr_gles2_renderer_get_buffer_fbo(ctx->renderer, dst_buf);
    if (fbo == 0) {
        egl_leave(dpy, &saved_egl);
        for (uint32_t k = 0; k < n_tex; k++) wlr_texture_destroy(tmp_textures[k]);
        return;
    }

    saved_gl_state_t gl_st;
    gl_state_save(&gl_st, n_tex);

    glBindFramebuffer(GL_FRAMEBUFFER, fbo);
    glViewport(0, 0, (GLsizei)width, (GLsizei)height);
    glDisable(GL_SCISSOR_TEST);
    glDisable(GL_BLEND);
    glDisable(GL_CULL_FACE);
    glDisable(GL_DEPTH_TEST);

    glUseProgram((GLuint)ss->program);
    if (ss->u_resolution >= 0) glUniform2f(ss->u_resolution, (float)width, (float)height);
    if (ss->u_time >= 0)       glUniform1f(ss->u_time, req->time_sec);
    if (ss->u_scale >= 0)      glUniform1f(ss->u_scale, req->scale);

    if (req->uniforms && req->uniform_count > 0) {
        for (uint32_t i = 0; i < req->uniform_count; i++) {
            const hal_shader_uniform_t *u = &req->uniforms[i];
            if (!u->name || !u->name[0]) continue;
            if (u->kind == HAL_UNIFORM_TEX) continue;
            GLint loc = slot_get_uniform_loc(ss, u->name);
            if (loc < 0) continue;
            switch (u->kind) {
            case HAL_UNIFORM_FLOAT:
                glUniform1f(loc, u->v.f[0]);
                break;
            case HAL_UNIFORM_INT:
            case HAL_UNIFORM_BOOL:
                glUniform1i(loc, u->v.i[0]);
                break;
            case HAL_UNIFORM_VEC2:
                glUniform2f(loc, u->v.f[0], u->v.f[1]);
                break;
            case HAL_UNIFORM_VEC3:
                glUniform3f(loc, u->v.f[0], u->v.f[1], u->v.f[2]);
                break;
            case HAL_UNIFORM_VEC4:
                glUniform4f(loc, u->v.f[0], u->v.f[1], u->v.f[2], u->v.f[3]);
                break;
            case HAL_UNIFORM_IVEC2:
                glUniform2i(loc, u->v.i[0], u->v.i[1]);
                break;
            case HAL_UNIFORM_IVEC3:
                glUniform3i(loc, u->v.i[0], u->v.i[1], u->v.i[2]);
                break;
            case HAL_UNIFORM_IVEC4:
                glUniform4i(loc, u->v.i[0], u->v.i[1], u->v.i[2], u->v.i[3]);
                break;
            case HAL_UNIFORM_UINT:
                if (fn_glUniform1ui) fn_glUniform1ui(loc, u->v.u[0]);
                break;
            case HAL_UNIFORM_UVEC2:
                if (fn_glUniform2ui) fn_glUniform2ui(loc, u->v.u[0], u->v.u[1]);
                break;
            case HAL_UNIFORM_UVEC3:
                if (fn_glUniform3ui) fn_glUniform3ui(loc, u->v.u[0], u->v.u[1], u->v.u[2]);
                break;
            case HAL_UNIFORM_UVEC4:
                if (fn_glUniform4ui) fn_glUniform4ui(loc, u->v.u[0], u->v.u[1], u->v.u[2], u->v.u[3]);
                break;
            default:
                break;
            }
        }
    }

    for (uint32_t k = 0; k < n_tex; k++) {
        const hal_shader_uniform_t *u = &req->uniforms[tex_uniform_map[k]];
        GLint loc = slot_get_uniform_loc(ss, u->name);
        if (loc < 0) continue;
        glActiveTexture((GLenum)(GL_TEXTURE0 + k));
        glBindTexture(tex_gl_targets[k], tex_gl_ids[k]);
        glUniform1i(loc, (GLint)k);
    }

    glBindBuffer(GL_ARRAY_BUFFER, (GLuint)ctx->shader_quad_vbo);
    glEnableVertexAttribArray(0);
    glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 0, (const void *)0);
    glDrawArrays(GL_TRIANGLES, 0, 3);
    glFlush();

    gl_state_restore(&gl_st);
    egl_leave(dpy, &saved_egl);

    for (uint32_t k = 0; k < n_tex; k++) {
        wlr_texture_destroy(tmp_textures[k]);
    }

    bool swapped = false;
    pthread_mutex_lock(&ctx->tex_lock);
    if (tidx < MAX_TEXTURES) {
        struct hal_texture_slot *ts = &ctx->textures[tidx];
        if (ts->in_use && !ts->pending_destroy &&
            ts->gen == handle_gen(req->target_tex_id) &&
            ts->is_gpu_target) {
            ts->gpu_active = next_idx;
            ts->gpu_current_buf = dst_buf;
            ts->gpu_dirty = true;
            swapped = true;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);

    if (swapped) {
        atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
        req->out_rc = 0;
    }
}

static void exec_shader_import_dmabuf(hal_ctx_t *ctx, struct hal_shader_req *req) {
    req->out_handle = HAL_HANDLE_NULL;
    if (!ctx || !ctx->renderer) return;

    /* Fast path: touch an already-imported DMA-BUF texture handle in place. */
    if (req->dmabuf_fd < 0 && req->target_tex_id != HAL_HANDLE_NULL) {
        bool ok = false;
        pthread_mutex_lock(&ctx->tex_lock);
        uint32_t tidx = handle_index(req->target_tex_id);
        if (tidx < MAX_TEXTURES) {
            struct hal_texture_slot *ts = &ctx->textures[tidx];
            if (ts->in_use && !ts->pending_destroy &&
                ts->gen == handle_gen(req->target_tex_id) &&
                ts->is_gpu_target && ts->gpu_current_buf != NULL) {
                ts->gpu_dirty = true;
                ok = true;
            }
        }
        pthread_mutex_unlock(&ctx->tex_lock);
        if (ok) {
            atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
            req->out_handle = req->target_tex_id;
        }
        return;
    }

    if (req->dmabuf_fd < 0 || req->width == 0 || req->height == 0 ||
        req->width > MAX_SHADER_TARGET_DIM || req->height > MAX_SHADER_TARGET_DIM ||
        req->stride == 0) {
        return;
    }

    int dup_fd = fcntl(req->dmabuf_fd, F_DUPFD_CLOEXEC, 0);
    if (dup_fd < 0) return;

    struct hal_dmabuf_wlr_buffer *dbuf = calloc(1, sizeof(*dbuf));
    if (!dbuf) {
        close(dup_fd);
        return;
    }
    dbuf->attribs.width     = (int32_t)req->width;
    dbuf->attribs.height    = (int32_t)req->height;
    dbuf->attribs.format    = req->drm_format ? req->drm_format : DRM_FORMAT_ABGR8888;
    dbuf->attribs.modifier  = req->modifier;
    dbuf->attribs.n_planes  = 1;
    dbuf->attribs.offset[0] = req->offset;
    dbuf->attribs.stride[0] = req->stride;
    dbuf->attribs.fd[0]     = dup_fd;
    wlr_buffer_init(&dbuf->base, &hal_dmabuf_wlr_buffer_impl,
                    (int)req->width, (int)req->height);

    /* Validate that wlroots' renderer can import this DMA-BUF before exposing it. */
    struct wlr_texture *probe = wlr_texture_from_buffer(ctx->renderer, &dbuf->base);
    if (!probe) {
        wlr_buffer_drop(&dbuf->base);
        return;
    }
    wlr_texture_destroy(probe);

    if (req->target_tex_id != HAL_HANDLE_NULL) {
        struct wlr_buffer *drop_old = NULL;
        bool updated = false;
        pthread_mutex_lock(&ctx->tex_lock);
        uint32_t tidx = handle_index(req->target_tex_id);
        if (tidx < MAX_TEXTURES) {
            struct hal_texture_slot *ts = &ctx->textures[tidx];
            if (ts->in_use && !ts->pending_destroy &&
                ts->gen == handle_gen(req->target_tex_id) &&
                ts->is_gpu_target) {
                int next_idx = 1 - ts->gpu_active;
                drop_old = ts->gpu_bufs[next_idx];
                ts->gpu_bufs[next_idx] = &dbuf->base;
                ts->gpu_active = next_idx;
                ts->gpu_current_buf = &dbuf->base;
                ts->width = req->width;
                ts->height = req->height;
                ts->gpu_dirty = true;
                updated = true;
            }
        }
        pthread_mutex_unlock(&ctx->tex_lock);
        if (drop_old) wlr_buffer_drop(drop_old);
        if (!updated) {
            wlr_buffer_drop(&dbuf->base);
            return;
        }
        atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
        req->out_handle = req->target_tex_id;
        return;
    }

    hal_handle_t h = HAL_HANDLE_NULL;
    pthread_mutex_lock(&ctx->tex_lock);
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        if (!ctx->textures[i].in_use && !ctx->textures[i].pending_destroy) {
            struct hal_texture_slot *s = &ctx->textures[i];
            s->in_use = true;
            s->pending_destroy = false;
            s->gen++;
            if (s->gen == 0) s->gen = 1;
            s->handle = make_handle(s->gen, i);
            s->width = req->width;
            s->height = req->height;
            s->format = HAL_TEX_FMT_BGRA8888_PREMUL;
            s->argb_pixels = NULL;
            s->wlr_buf = NULL;
            s->wlr_bufs[0] = NULL;
            s->wlr_bufs[1] = NULL;
            s->active_buf = 0;
            s->buf_dirty[0] = false;
            s->buf_dirty[1] = false;
            s->dirty = false;
            s->dirty_box_valid = false;
            s->is_gpu_target = true;
            s->gpu_bufs[0] = &dbuf->base;
            s->gpu_bufs[1] = NULL;
            s->gpu_active = 0;
            s->gpu_current_buf = &dbuf->base;
            s->gpu_dirty = false;
            h = s->handle;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);

    if (h == HAL_HANDLE_NULL) {
        wlr_buffer_drop(&dbuf->base);
        return;
    }
    req->out_handle = h;
}

static void exec_shader_create_pipeline(hal_ctx_t *ctx, struct hal_shader_req *req) {
    req->out_handle = HAL_HANDLE_NULL;
    if (!req->vert_glsl || !req->vert_glsl[0] || !req->frag_glsl || !req->frag_glsl[0]) {
        write_err(req->err_buf, req->err_cap, "Empty vertex or fragment shader source");
        return;
    }
    EGLDisplay dpy = EGL_NO_DISPLAY;
    EGLContext egl_ctx = EGL_NO_CONTEXT;
    if (!wlr_shader_get_egl(ctx, &dpy, &egl_ctx)) {
        write_err(req->err_buf, req->err_cap, "wlroots GLES2 EGL context unavailable");
        return;
    }
    uint32_t free_idx = MAX_SHADERS;
    for (uint32_t i = 0; i < MAX_SHADERS; i++) {
        if (!ctx->shaders[i].in_use) {
            free_idx = i;
            break;
        }
    }
    if (free_idx >= MAX_SHADERS) {
        write_err(req->err_buf, req->err_cap, "Tier 0 shader table full");
        return;
    }

    saved_egl_ctx_t saved;
    if (!egl_enter(dpy, egl_ctx, &saved)) {
        write_err(req->err_buf, req->err_cap, "eglMakeCurrent failed");
        return;
    }

    GLuint vs = compile_stage(GL_VERTEX_SHADER, req->vert_glsl, req->err_buf, req->err_cap);
    GLuint fs = vs ? compile_stage(GL_FRAGMENT_SHADER, req->frag_glsl, req->err_buf, req->err_cap) : 0;
    GLuint prog = 0;
    if (vs && fs) {
        prog = glCreateProgram();
        if (prog != 0) {
            glAttachShader(prog, vs);
            glAttachShader(prog, fs);
            if (!frag_wants_es300(req->frag_glsl)) {
                glBindAttribLocation(prog, 0, "a_quad");
                glBindAttribLocation(prog, 1, "a_rect");
                glBindAttribLocation(prog, 2, "a_clip");
                glBindAttribLocation(prog, 3, "a_uv");
                glBindAttribLocation(prog, 4, "a_color");
                glBindAttribLocation(prog, 5, "a_color2");
                glBindAttribLocation(prog, 6, "a_params");
            }
            glLinkProgram(prog);
            GLint linked = GL_FALSE;
            glGetProgramiv(prog, GL_LINK_STATUS, &linked);
            if (!linked) {
                if (req->err_buf && req->err_cap > 0) {
                    GLsizei len = 0;
                    glGetProgramInfoLog(prog, (GLsizei)(req->err_cap - 1), &len, req->err_buf);
                    req->err_buf[len >= 0 ? (size_t)len : 0] = '\0';
                }
                glDeleteProgram(prog);
                prog = 0;
            }
        }
    }
    if (vs) glDeleteShader(vs);
    if (fs) glDeleteShader(fs);

    if (prog != 0) {
        struct hal_shader_slot *slot = &ctx->shaders[free_idx];
        memset(slot, 0, sizeof(*slot));
        slot->in_use = true;
        slot->gen = ctx->shaders[free_idx].gen + 1;
        if (slot->gen == 0) slot->gen = 1;
        slot->handle = make_handle(slot->gen, free_idx);
        slot->program = (uint32_t)prog;
        slot->u_resolution = glGetUniformLocation(prog, "u_resolution");
        slot->u_time = glGetUniformLocation(prog, "u_time");
        slot->u_scale = glGetUniformLocation(prog, "u_scale");
        req->out_handle = slot->handle;
    }
    egl_leave(dpy, &saved);
}

static void exec_shader_upload_atlas(hal_ctx_t *ctx, struct hal_shader_req *req) {
    req->out_u32 = 0;
    EGLDisplay dpy = EGL_NO_DISPLAY;
    EGLContext egl_ctx = EGL_NO_CONTEXT;
    if (!wlr_shader_get_egl(ctx, &dpy, &egl_ctx)) return;
    saved_egl_ctx_t saved;
    if (!egl_enter(dpy, egl_ctx, &saved)) return;

    if (!req->atlas_pixels) {
        if (req->atlas_tex != 0) {
            GLuint t = (GLuint)req->atlas_tex;
            glDeleteTextures(1, &t);
        }
        egl_leave(dpy, &saved);
        return;
    }
    if (req->width == 0 || req->height == 0 ||
        req->width > MAX_SHADER_TARGET_DIM || req->height > MAX_SHADER_TARGET_DIM) {
        egl_leave(dpy, &saved);
        return;
    }

    GLint prev_active = 0, prev_tex = 0;
    glGetIntegerv(GL_ACTIVE_TEXTURE, &prev_active);
    glActiveTexture(GL_TEXTURE0);
    glGetIntegerv(GL_TEXTURE_BINDING_2D, &prev_tex);

    GLuint tex = (GLuint)req->atlas_tex;
    bool fresh = (tex == 0);
    if (fresh) {
        glGenTextures(1, &tex);
    }
    if (tex != 0) {
        glBindTexture(GL_TEXTURE_2D, tex);
        if (fresh) {
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
        }
        glPixelStorei(GL_UNPACK_ALIGNMENT, 4);
        glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, (GLsizei)req->width, (GLsizei)req->height,
                     0, GL_RGBA, GL_UNSIGNED_BYTE, req->atlas_pixels);
        req->out_u32 = (uint32_t)tex;
    }

    glBindTexture(GL_TEXTURE_2D, (GLuint)prev_tex);
    glActiveTexture((GLenum)prev_active);
    egl_leave(dpy, &saved);
}

static void exec_shader_draw_ui_batch(hal_ctx_t *ctx, struct hal_shader_req *req) {
    req->out_rc = -1;
    struct hal_shader_slot *ss = find_shader(ctx, req->shader_id);
    if (!ss || ss->program == 0 || ctx->shader_ui_quad_vbo == 0 || ctx->shader_ui_inst_vbo == 0) {
        return;
    }

    struct wlr_buffer *dst_buf = NULL;
    uint32_t width = 0, height = 0;
    int next_idx = 0;

    pthread_mutex_lock(&ctx->tex_lock);
    uint32_t tidx = handle_index(req->target_tex_id);
    if (tidx < MAX_TEXTURES) {
        struct hal_texture_slot *ts = &ctx->textures[tidx];
        if (ts->in_use && !ts->pending_destroy &&
            ts->gen == handle_gen(req->target_tex_id) &&
            ts->is_gpu_target && ts->gpu_bufs[0] && ts->gpu_bufs[1]) {
            next_idx = 1 - ts->gpu_active;
            dst_buf = ts->gpu_bufs[next_idx];
            width = ts->width;
            height = ts->height;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (!dst_buf || width == 0 || height == 0) return;

    EGLDisplay dpy = EGL_NO_DISPLAY;
    EGLContext egl_ctx = EGL_NO_CONTEXT;
    if (!wlr_shader_get_egl(ctx, &dpy, &egl_ctx)) return;
    saved_egl_ctx_t saved_egl;
    if (!egl_enter(dpy, egl_ctx, &saved_egl)) return;

    GLuint fbo = wlr_gles2_renderer_get_buffer_fbo(ctx->renderer, dst_buf);
    if (fbo == 0) {
        egl_leave(dpy, &saved_egl);
        return;
    }

    saved_gl_state_t gl_st;
    gl_state_save(&gl_st, 1);

    glBindFramebuffer(GL_FRAMEBUFFER, fbo);
    glViewport(0, 0, (GLsizei)width, (GLsizei)height);
    glDisable(GL_SCISSOR_TEST);
    glDisable(GL_CULL_FACE);
    glDisable(GL_DEPTH_TEST);

    if (req->ui_flags & HAL_UI_FLAG_CLEAR) {
        glClearColor(req->clear_rgba[0], req->clear_rgba[1],
                     req->clear_rgba[2], req->clear_rgba[3]);
        glClear(GL_COLOR_BUFFER_BIT);
    }

    if (req->ui_count > 0 && req->ui_instances) {
        glEnable(GL_BLEND);
        glBlendFuncSeparate(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA,
                            GL_ONE, GL_ONE_MINUS_SRC_ALPHA);

        glUseProgram((GLuint)ss->program);
        if (ss->u_resolution >= 0) {
            glUniform2f(ss->u_resolution, (float)width, (float)height);
        }
        {
            GLint env_loc = slot_get_uniform_loc(ss, "u_ui_env");
            if (env_loc >= 0) {
                glUniform4fv(env_loc, 1, ctx->shader_ui_env);
            }
            GLint ptr_loc = slot_get_uniform_loc(ss, "u_ui_ptr");
            if (ptr_loc >= 0) {
                glUniform4fv(ptr_loc, 1, ctx->shader_ui_ptr);
            }
        }
        if (req->atlas_tex != 0) {
            GLint loc = slot_get_uniform_loc(ss, "u_atlas");
            glActiveTexture(GL_TEXTURE0);
            glBindTexture(GL_TEXTURE_2D, (GLuint)req->atlas_tex);
            GLint flt = (req->ui_flags & HAL_UI_FLAG_LINEAR) ? GL_LINEAR : GL_NEAREST;
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, flt);
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, flt);
            if (loc >= 0) glUniform1i(loc, 0);
        }

        const bool use_inst = (fn_glVertexAttribDivisor != NULL &&
                               fn_glDrawArraysInstanced != NULL);
        if (use_inst) {
            /* GLES 3.0+ fast path: 1 glDrawArraysInstanced call */
            glBindBuffer(GL_ARRAY_BUFFER, (GLuint)ctx->shader_ui_quad_vbo);
            glEnableVertexAttribArray(0);
            glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 8, (const void *)0);
            fn_glVertexAttribDivisor(0, 0);

            glBindBuffer(GL_ARRAY_BUFFER, (GLuint)ctx->shader_ui_inst_vbo);
            glBufferData(GL_ARRAY_BUFFER,
                         (GLsizeiptr)((size_t)req->ui_count * 24u * sizeof(float)),
                         req->ui_instances, GL_STREAM_DRAW);

            for (GLuint loc = 1; loc <= 6; loc++) {
                glEnableVertexAttribArray(loc);
                glVertexAttribPointer(loc, 4, GL_FLOAT, GL_FALSE, 96,
                                      (const void *)(uintptr_t)((loc - 1u) * 16u));
                fn_glVertexAttribDivisor(loc, 1);
            }

            fn_glDrawArraysInstanced(GL_TRIANGLES, 0, 6, (GLsizei)req->ui_count);

            for (GLuint loc = 1; loc <= 6; loc++) {
                fn_glVertexAttribDivisor(loc, 0);
                glDisableVertexAttribArray(loc);
            }
        } else {
            /* GLES 2.0 universal fallback: expand instances into 6-vertex quad VBO */
            uint32_t need = req->ui_count * 6u * 26u;
            if (need > ctx->shader_ui_gles2_cap) {
                float *nb = realloc(ctx->shader_ui_gles2_buf, (size_t)need * sizeof(float));
                if (nb) {
                    ctx->shader_ui_gles2_buf = nb;
                    ctx->shader_ui_gles2_cap = need;
                }
            }
            if (ctx->shader_ui_gles2_buf && need <= ctx->shader_ui_gles2_cap) {
                float *dst = ctx->shader_ui_gles2_buf;
                for (uint32_t i = 0; i < req->ui_count; i++) {
                    const float *inst = req->ui_instances + (size_t)i * 24u;
                    for (uint32_t v = 0; v < 6u; v++) {
                        dst[0] = k_ui_unit_quad[v * 2u];
                        dst[1] = k_ui_unit_quad[v * 2u + 1u];
                        memcpy(dst + 2, inst, 24u * sizeof(float));
                        dst += 26u;
                    }
                }
                glBindBuffer(GL_ARRAY_BUFFER, (GLuint)ctx->shader_ui_inst_vbo);
                glBufferData(GL_ARRAY_BUFFER, (GLsizeiptr)((size_t)need * sizeof(float)),
                             ctx->shader_ui_gles2_buf, GL_STREAM_DRAW);
                glEnableVertexAttribArray(0);
                glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 104, (const void *)0);
                for (GLuint loc = 1; loc <= 6; loc++) {
                    glEnableVertexAttribArray(loc);
                    glVertexAttribPointer(loc, 4, GL_FLOAT, GL_FALSE, 104,
                                          (const void *)(uintptr_t)(8u + (loc - 1u) * 16u));
                }
                glDrawArrays(GL_TRIANGLES, 0, (GLsizei)(req->ui_count * 6u));
                for (GLuint loc = 1; loc <= 6; loc++) {
                    glDisableVertexAttribArray(loc);
                }
            }
        }
        glFlush();
    }

    gl_state_restore(&gl_st);
    egl_leave(dpy, &saved_egl);

    if (req->ui_flags & HAL_UI_FLAG_SWAP) {
        bool swapped = false;
        pthread_mutex_lock(&ctx->tex_lock);
        if (tidx < MAX_TEXTURES) {
            struct hal_texture_slot *ts = &ctx->textures[tidx];
            if (ts->in_use && !ts->pending_destroy &&
                ts->gen == handle_gen(req->target_tex_id) &&
                ts->is_gpu_target) {
                ts->gpu_active = next_idx;
                ts->gpu_current_buf = dst_buf;
                ts->gpu_dirty = true;
                swapped = true;
            }
        }
        pthread_mutex_unlock(&ctx->tex_lock);
        if (swapped) {
            atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
            req->out_rc = 0;
        }
    } else {
        req->out_rc = 0;
    }
}

static void exec_req_on_wlr_thread(hal_ctx_t *ctx, struct hal_shader_req *req) {
    switch (req->op) {
    case SHADER_OP_CREATE:
        exec_shader_create(ctx, req);
        break;
    case SHADER_OP_DESTROY:
        exec_shader_destroy(ctx, req);
        break;
    case SHADER_OP_TARGET_CREATE:
        exec_shader_target_create(ctx, req);
        break;
    case SHADER_OP_RENDER:
        exec_shader_render(ctx, req);
        break;
    case SHADER_OP_IMPORT_DMABUF:
        exec_shader_import_dmabuf(ctx, req);
        break;
    case SHADER_OP_CREATE_PIPELINE:
        exec_shader_create_pipeline(ctx, req);
        break;
    case SHADER_OP_UPLOAD_ATLAS:
        exec_shader_upload_atlas(ctx, req);
        break;
    case SHADER_OP_DRAW_UI_BATCH:
        exec_shader_draw_ui_batch(ctx, req);
        break;
    default:
        break;
    }
}

/* --------------------------------------------------------------------------
 * Tier 0 Lifecycle Hooks (called from c/hal_wlroots.c on wlr_thread)
 * -------------------------------------------------------------------------- */
void hal_priv_shader_init(hal_ctx_t *ctx) {
    if (!ctx) return;
    atomic_store_explicit(&ctx->shader_supported, false, memory_order_release);
    atomic_store_explicit(&ctx->shader_gles3, false, memory_order_release);
    ctx->shader_quad_vbo = 0;

    EGLDisplay dpy = EGL_NO_DISPLAY;
    EGLContext egl_ctx = EGL_NO_CONTEXT;
    if (!wlr_shader_get_egl(ctx, &dpy, &egl_ctx)) {
        return;
    }

    saved_egl_ctx_t saved;
    if (!egl_enter(dpy, egl_ctx, &saved)) {
        return;
    }

    const char *ver = (const char *)glGetString(GL_VERSION);
    if (ver && strstr(ver, "OpenGL ES 3.") != NULL) {
        atomic_store_explicit(&ctx->shader_gles3, true, memory_order_release);
        fn_glUniform1ui = (pfn_glUniform1ui_t)eglGetProcAddress("glUniform1ui");
        fn_glUniform2ui = (pfn_glUniform2ui_t)eglGetProcAddress("glUniform2ui");
        fn_glUniform3ui = (pfn_glUniform3ui_t)eglGetProcAddress("glUniform3ui");
        fn_glUniform4ui = (pfn_glUniform4ui_t)eglGetProcAddress("glUniform4ui");
        fn_glVertexAttribDivisor = (pfn_glVertexAttribDivisor_t)eglGetProcAddress("glVertexAttribDivisor");
        fn_glDrawArraysInstanced = (pfn_glDrawArraysInstanced_t)eglGetProcAddress("glDrawArraysInstanced");
    } else {
        fn_glUniform1ui = NULL;
        fn_glUniform2ui = NULL;
        fn_glUniform3ui = NULL;
        fn_glUniform4ui = NULL;
        fn_glVertexAttribDivisor = NULL;
        fn_glDrawArraysInstanced = NULL;
    }

    GLint prev_vbo = 0;
    glGetIntegerv(GL_ARRAY_BUFFER_BINDING, &prev_vbo);
    GLuint vbo = 0;
    glGenBuffers(1, &vbo);
    if (vbo != 0) {
        glBindBuffer(GL_ARRAY_BUFFER, vbo);
        glBufferData(GL_ARRAY_BUFFER, sizeof(k_fullscreen_tri), k_fullscreen_tri, GL_STATIC_DRAW);
        ctx->shader_quad_vbo = (uint32_t)vbo;
    }
    GLuint ui_vbos[2] = {0, 0};
    glGenBuffers(2, ui_vbos);
    if (ui_vbos[0] != 0 && ui_vbos[1] != 0) {
        glBindBuffer(GL_ARRAY_BUFFER, ui_vbos[0]);
        glBufferData(GL_ARRAY_BUFFER, sizeof(k_ui_unit_quad), k_ui_unit_quad, GL_STATIC_DRAW);
        ctx->shader_ui_quad_vbo = (uint32_t)ui_vbos[0];
        ctx->shader_ui_inst_vbo = (uint32_t)ui_vbos[1];
    }
    glBindBuffer(GL_ARRAY_BUFFER, (GLuint)prev_vbo);

    egl_leave(dpy, &saved);

    if (ctx->shader_quad_vbo != 0) {
        atomic_store_explicit(&ctx->shader_supported, true, memory_order_release);
    }
}

void hal_priv_shader_service(hal_ctx_t *ctx) {
    if (!ctx) return;
    pthread_mutex_lock(&ctx->shader_lock);
    struct hal_shader_req *req = ctx->shader_req;
    pthread_mutex_unlock(&ctx->shader_lock);
    if (!req) return;

    exec_req_on_wlr_thread(ctx, req);

    pthread_mutex_lock(&ctx->shader_lock);
    if (ctx->shader_req == req) {
        ctx->shader_req = NULL;
    }
    pthread_cond_broadcast(&ctx->shader_cond);
    pthread_mutex_unlock(&ctx->shader_lock);
}

void hal_priv_shader_cleanup(hal_ctx_t *ctx) {
    if (!ctx) return;
    atomic_store_explicit(&ctx->shader_supported, false, memory_order_release);

    EGLDisplay dpy = EGL_NO_DISPLAY;
    EGLContext egl_ctx = EGL_NO_CONTEXT;
    bool have_egl = wlr_shader_get_egl(ctx, &dpy, &egl_ctx);
    saved_egl_ctx_t saved;
    bool entered = have_egl && egl_enter(dpy, egl_ctx, &saved);

    for (uint32_t i = 0; i < MAX_SHADERS; i++) {
        if (ctx->shaders[i].in_use && ctx->shaders[i].program != 0) {
            if (entered) {
                glDeleteProgram((GLuint)ctx->shaders[i].program);
            }
            ctx->shaders[i].program = 0;
        }
        ctx->shaders[i].in_use = false;
        ctx->shaders[i].handle = HAL_HANDLE_NULL;
    }
    if (ctx->shader_quad_vbo != 0) {
        if (entered) {
            GLuint vbo = (GLuint)ctx->shader_quad_vbo;
            glDeleteBuffers(1, &vbo);
        }
        ctx->shader_quad_vbo = 0;
    }
    if (ctx->shader_ui_quad_vbo != 0) {
        if (entered) {
            GLuint vbo = (GLuint)ctx->shader_ui_quad_vbo;
            glDeleteBuffers(1, &vbo);
        }
        ctx->shader_ui_quad_vbo = 0;
    }
    if (ctx->shader_ui_inst_vbo != 0) {
        if (entered) {
            GLuint vbo = (GLuint)ctx->shader_ui_inst_vbo;
            glDeleteBuffers(1, &vbo);
        }
        ctx->shader_ui_inst_vbo = 0;
    }
    free(ctx->shader_ui_gles2_buf);
    ctx->shader_ui_gles2_buf = NULL;
    ctx->shader_ui_gles2_cap = 0;

    if (entered) {
        egl_leave(dpy, &saved);
    }
}

/* --------------------------------------------------------------------------
 * Synchronous Cross-Thread Request Submission (Tier 1 -> Tier 0 wlr_thread)
 * -------------------------------------------------------------------------- */
static bool shader_submit_req(hal_ctx_t *ctx, struct hal_shader_req *req) {
    if (!ctx || !atomic_load_explicit(&ctx->shader_supported, memory_order_acquire)) {
        return false;
    }
    if (ctx->thread_started && pthread_equal(pthread_self(), ctx->wlr_thread)) {
        exec_req_on_wlr_thread(ctx, req);
        return true;
    }
    pthread_mutex_lock(&ctx->shader_lock);
    while (ctx->shader_online && ctx->shader_req != NULL) {
        pthread_cond_wait(&ctx->shader_cond, &ctx->shader_lock);
    }
    if (!ctx->shader_online) {
        pthread_mutex_unlock(&ctx->shader_lock);
        return false;
    }
    ctx->shader_req = req;
    hal_priv_signal_ctrl(ctx);
    while (ctx->shader_req == req) {
        pthread_cond_wait(&ctx->shader_cond, &ctx->shader_lock);
    }
    pthread_mutex_unlock(&ctx->shader_lock);
    return true;
}

/* --------------------------------------------------------------------------
 * Public C11 HAL Shader ABI Entrypoints (c/hal.h)
 * -------------------------------------------------------------------------- */
int hal_shader_supported(hal_ctx_t *ctx) {
    if (!ctx) return 0;
    return atomic_load_explicit(&ctx->shader_supported, memory_order_acquire) ? 1 : 0;
}

int hal_shader_gles_version(hal_ctx_t *ctx) {
    if (!ctx || !atomic_load_explicit(&ctx->shader_supported, memory_order_acquire)) {
        return 0;
    }
    return atomic_load_explicit(&ctx->shader_gles3, memory_order_acquire) ? 3 : 2;
}

hal_handle_t hal_shader_create(hal_ctx_t *ctx, const char *frag_glsl,
                               char *err_buf, uint32_t err_cap) {
    if (!ctx) {
        write_err(err_buf, err_cap, "NULL HAL context");
        return HAL_HANDLE_NULL;
    }
    if (!hal_shader_supported(ctx)) {
        write_err(err_buf, err_cap, "GPU shader pipeline requires wlroots GLES2 renderer");
        return HAL_HANDLE_NULL;
    }
    struct hal_shader_req req;
    memset(&req, 0, sizeof(req));
    req.op = SHADER_OP_CREATE;
    req.frag_glsl = frag_glsl;
    req.err_buf = err_buf;
    req.err_cap = err_cap;
    req.out_handle = HAL_HANDLE_NULL;
    if (!shader_submit_req(ctx, &req)) {
        write_err(err_buf, err_cap, "Tier 0 shader pipeline offline");
        return HAL_HANDLE_NULL;
    }
    return req.out_handle;
}

void hal_shader_destroy(hal_ctx_t *ctx, hal_handle_t shader_id) {
    if (!ctx || shader_id == HAL_HANDLE_NULL || !hal_shader_supported(ctx)) return;
    struct hal_shader_req req;
    memset(&req, 0, sizeof(req));
    req.op = SHADER_OP_DESTROY;
    req.shader_id = shader_id;
    shader_submit_req(ctx, &req);
}

hal_handle_t hal_shader_target_create(hal_ctx_t *ctx, uint32_t width, uint32_t height) {
    if (!ctx || width == 0 || height == 0 || !hal_shader_supported(ctx)) {
        return HAL_HANDLE_NULL;
    }
    struct hal_shader_req req;
    memset(&req, 0, sizeof(req));
    req.op = SHADER_OP_TARGET_CREATE;
    req.width = width;
    req.height = height;
    req.out_handle = HAL_HANDLE_NULL;
    if (!shader_submit_req(ctx, &req)) return HAL_HANDLE_NULL;
    return req.out_handle;
}

int hal_shader_render(hal_ctx_t *ctx, hal_handle_t shader_id,
                      hal_handle_t target_tex_id,
                      float time_sec, float scale,
                      const hal_shader_uniform_t *uniforms, uint32_t uniform_count) {
    if (!ctx || shader_id == HAL_HANDLE_NULL || target_tex_id == HAL_HANDLE_NULL ||
        !hal_shader_supported(ctx)) {
        return -1;
    }
    if (uniform_count > 0 && !uniforms) return -1;
    struct hal_shader_req req;
    memset(&req, 0, sizeof(req));
    req.op = SHADER_OP_RENDER;
    req.shader_id = shader_id;
    req.target_tex_id = target_tex_id;
    req.time_sec = time_sec;
    req.scale = scale;
    req.uniforms = uniforms;
    req.uniform_count = uniform_count;
    req.out_rc = -1;
    if (!shader_submit_req(ctx, &req)) return -1;
    return req.out_rc;
}

hal_handle_t hal_shader_import_dmabuf(hal_ctx_t *ctx, hal_handle_t existing_tex_id,
                                      int dmabuf_fd, uint32_t width, uint32_t height,
                                      uint32_t drm_format, uint32_t stride,
                                      uint32_t offset, uint64_t modifier) {
    if (!ctx || !hal_shader_supported(ctx)) {
        return HAL_HANDLE_NULL;
    }
    if (dmabuf_fd < 0 && existing_tex_id == HAL_HANDLE_NULL) {
        return HAL_HANDLE_NULL;
    }
    struct hal_shader_req req;
    memset(&req, 0, sizeof(req));
    req.op = SHADER_OP_IMPORT_DMABUF;
    req.target_tex_id = existing_tex_id;
    req.dmabuf_fd = dmabuf_fd;
    req.width = width;
    req.height = height;
    req.drm_format = drm_format;
    req.stride = stride;
    req.offset = offset;
    req.modifier = modifier;
    req.out_handle = HAL_HANDLE_NULL;
    if (!shader_submit_req(ctx, &req)) return HAL_HANDLE_NULL;
    return req.out_handle;
}

hal_handle_t hal_shader_create_pipeline(hal_ctx_t *ctx,
                                        const char *vert_glsl,
                                        const char *frag_glsl,
                                        char *err_buf, uint32_t err_cap) {
    if (!ctx) {
        write_err(err_buf, err_cap, "NULL HAL context");
        return HAL_HANDLE_NULL;
    }
    if (!hal_shader_supported(ctx)) {
        write_err(err_buf, err_cap, "GPU shader pipeline requires wlroots GLES2 renderer");
        return HAL_HANDLE_NULL;
    }
    struct hal_shader_req req;
    memset(&req, 0, sizeof(req));
    req.op = SHADER_OP_CREATE_PIPELINE;
    req.vert_glsl = vert_glsl;
    req.frag_glsl = frag_glsl;
    req.err_buf = err_buf;
    req.err_cap = err_cap;
    req.out_handle = HAL_HANDLE_NULL;
    if (!shader_submit_req(ctx, &req)) {
        write_err(err_buf, err_cap, "Tier 0 shader pipeline offline");
        return HAL_HANDLE_NULL;
    }
    return req.out_handle;
}

uint32_t hal_shader_upload_atlas(hal_ctx_t *ctx, uint32_t existing_tex,
                                 uint32_t width, uint32_t height,
                                 const uint8_t *rgba_pixels) {
    if (!ctx || !hal_shader_supported(ctx)) return 0;
    struct hal_shader_req req;
    memset(&req, 0, sizeof(req));
    req.op = SHADER_OP_UPLOAD_ATLAS;
    req.atlas_tex = existing_tex;
    req.width = width;
    req.height = height;
    req.atlas_pixels = rgba_pixels;
    req.out_u32 = 0;
    if (!shader_submit_req(ctx, &req)) return 0;
    return req.out_u32;
}

int hal_shader_draw_ui_batch(hal_ctx_t *ctx, hal_handle_t pipe_id,
                             hal_handle_t target_tex_id,
                             uint32_t atlas_tex,
                             const float *instances,
                             uint32_t instance_count,
                             uint32_t flags,
                             float cr, float cg, float cb, float ca) {
    if (!ctx || pipe_id == HAL_HANDLE_NULL || target_tex_id == HAL_HANDLE_NULL ||
        !hal_shader_supported(ctx)) {
        return -1;
    }
    if (instance_count > 0 && !instances) return -1;
    struct hal_shader_req req;
    memset(&req, 0, sizeof(req));
    req.op = SHADER_OP_DRAW_UI_BATCH;
    req.shader_id = pipe_id;
    req.target_tex_id = target_tex_id;
    req.atlas_tex = atlas_tex;
    req.ui_instances = instances;
    req.ui_count = instance_count;
    req.ui_flags = flags;
    req.clear_rgba[0] = cr;
    req.clear_rgba[1] = cg;
    req.clear_rgba[2] = cb;
    req.clear_rgba[3] = ca;
    req.out_rc = -1;
    if (!shader_submit_req(ctx, &req)) return -1;
    return req.out_rc;
}

void hal_shader_set_ui_env(hal_ctx_t *ctx, float x, float y, float z, float w) {
    if (!ctx) return;
    ctx->shader_ui_env[0] = x;
    ctx->shader_ui_env[1] = y;
    ctx->shader_ui_env[2] = z;
    ctx->shader_ui_env[3] = w;
}

void hal_shader_set_ui_ptr(hal_ctx_t *ctx, float style, float radius_px,
                           float intensity, float flags) {
    if (!ctx) return;
    ctx->shader_ui_ptr[0] = style;
    ctx->shader_ui_ptr[1] = radius_px;
    ctx->shader_ui_ptr[2] = intensity;
    ctx->shader_ui_ptr[3] = flags;
}

int hal_set_display_filter(hal_ctx_t *ctx, const hal_display_filter_cfg_t *cfg) {
    (void)ctx;
    (void)cfg;
    return -1;
}
