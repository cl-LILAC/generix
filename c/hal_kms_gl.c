/*
 * c/hal_kms_gl.c — Unified Shared-Context GLES2/3 Scene Compositor +
 * Tier 0 GPU Shader & GPU-UI Instanced Batch Engine for build/libhal_kms.so.
 *
 * Everything runs in ONE single EGL/GLES context owned by the KMS render thread:
 *   - Built-in scene ops (HAL_OP_CLEAR, PUSH/POP_CLIP, RECT, TEXTURED_QUAD)
 *   - Full Tier 0 shader pipeline (hal_shader_create/target_create/render)
 *   - Shared-context GPU-UI instanced batching (GLES 3.x instanced + GLES 2.0
 *     expanded quad-VBO fallback + u_ui_env theme materials & pointer catch-light)
 *   - Zero-copy Linux DMA-BUF texture import (Phase C foundation!)
 *   - Top-down glReadPixels capture for hal_capture_rgba
 */

#include "hal_kms_priv.h"

#include <dlfcn.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

/* Dynamic GLES 3.0+ & EGL/GLES extension function pointers */
typedef void (*pfn_glVertexAttribDivisor)(GLuint index, GLuint divisor);
typedef void (*pfn_glDrawArraysInstanced)(GLenum mode, GLint first, GLsizei count, GLsizei primcount);
typedef void (*pfn_glUniform1ui)(GLint location, GLuint v0);
typedef void (*pfn_glUniform2uiv)(GLint location, GLsizei count, const GLuint *value);
typedef void (*pfn_glUniform3uiv)(GLint location, GLsizei count, const GLuint *value);
typedef void (*pfn_glUniform4uiv)(GLint location, GLsizei count, const GLuint *value);
typedef EGLDisplay (*pfn_eglGetPlatformDisplayEXT)(EGLenum platform, void *native_display, const EGLint *attrib_list);
typedef EGLSurface (*pfn_eglCreatePlatformWindowSurfaceEXT)(EGLDisplay dpy, EGLConfig config, void *native_window, const EGLint *attrib_list);
typedef EGLImageKHR (*pfn_eglCreateImageKHR)(EGLDisplay dpy, EGLContext ctx, EGLenum target, EGLClientBuffer buffer, const EGLint *attrib_list);
typedef EGLBoolean (*pfn_eglDestroyImageKHR)(EGLDisplay dpy, EGLImageKHR image);
typedef void (*pfn_glEGLImageTargetTexture2DOES)(GLenum target, GLeglImageOES image);

static pfn_glVertexAttribDivisor      fn_glVertexAttribDivisor = NULL;
static pfn_glDrawArraysInstanced      fn_glDrawArraysInstanced = NULL;
static pfn_glUniform1ui               fn_glUniform1ui = NULL;
static pfn_glUniform2uiv              fn_glUniform2uiv = NULL;
static pfn_glUniform3uiv              fn_glUniform3uiv = NULL;
static pfn_glUniform4uiv              fn_glUniform4uiv = NULL;
static pfn_eglGetPlatformDisplayEXT          fn_eglGetPlatformDisplayEXT = NULL;
static pfn_eglCreatePlatformWindowSurfaceEXT fn_eglCreatePlatformWindowSurfaceEXT = NULL;
static pfn_eglCreateImageKHR                 fn_eglCreateImageKHR = NULL;
static pfn_eglDestroyImageKHR         fn_eglDestroyImageKHR = NULL;
static pfn_glEGLImageTargetTexture2DOES fn_glEGLImageTargetTexture2DOES = NULL;

static const float k_unit_quad[12] = {
    0.0f, 0.0f,  1.0f, 0.0f,  1.0f, 1.0f,
    0.0f, 0.0f,  1.0f, 1.0f,  0.0f, 1.0f
};

static void write_err(char *buf, uint32_t cap, const char *msg) {
    if (!buf || cap == 0) return;
    snprintf(buf, cap, "%s", msg ? msg : "");
}

static void resolve_gl_procs(void) {
    if (!fn_glVertexAttribDivisor)
        fn_glVertexAttribDivisor = (pfn_glVertexAttribDivisor)eglGetProcAddress("glVertexAttribDivisor");
    if (!fn_glDrawArraysInstanced)
        fn_glDrawArraysInstanced = (pfn_glDrawArraysInstanced)eglGetProcAddress("glDrawArraysInstanced");
    if (!fn_glUniform1ui)
        fn_glUniform1ui = (pfn_glUniform1ui)eglGetProcAddress("glUniform1ui");
    if (!fn_glUniform2uiv)
        fn_glUniform2uiv = (pfn_glUniform2uiv)eglGetProcAddress("glUniform2uiv");
    if (!fn_glUniform3uiv)
        fn_glUniform3uiv = (pfn_glUniform3uiv)eglGetProcAddress("glUniform3uiv");
    if (!fn_glUniform4uiv)
        fn_glUniform4uiv = (pfn_glUniform4uiv)eglGetProcAddress("glUniform4uiv");
    if (!fn_eglGetPlatformDisplayEXT)
        fn_eglGetPlatformDisplayEXT = (pfn_eglGetPlatformDisplayEXT)eglGetProcAddress("eglGetPlatformDisplayEXT");
    if (!fn_eglCreatePlatformWindowSurfaceEXT)
        fn_eglCreatePlatformWindowSurfaceEXT = (pfn_eglCreatePlatformWindowSurfaceEXT)eglGetProcAddress("eglCreatePlatformWindowSurfaceEXT");
    if (!fn_eglCreateImageKHR)
        fn_eglCreateImageKHR = (pfn_eglCreateImageKHR)eglGetProcAddress("eglCreateImageKHR");
    if (!fn_eglDestroyImageKHR)
        fn_eglDestroyImageKHR = (pfn_eglDestroyImageKHR)eglGetProcAddress("eglDestroyImageKHR");
    if (!fn_glEGLImageTargetTexture2DOES)
        fn_glEGLImageTargetTexture2DOES = (pfn_glEGLImageTargetTexture2DOES)eglGetProcAddress("glEGLImageTargetTexture2DOES");
}

static GLuint compile_gl_shader(GLenum stage, const char *src, char *err_buf, uint32_t err_cap) {
    GLuint sh = glCreateShader(stage);
    if (!sh) {
        write_err(err_buf, err_cap, "glCreateShader failed");
        return 0;
    }
    glShaderSource(sh, 1, &src, NULL);
    glCompileShader(sh);
    GLint ok = 0;
    glGetShaderiv(sh, GL_COMPILE_STATUS, &ok);
    if (!ok) {
        char log[1024];
        GLsizei len = 0;
        glGetShaderInfoLog(sh, (GLsizei)sizeof(log) - 1, &len, log);
        log[len] = '\0';
        write_err(err_buf, err_cap, log[0] ? log : "GLSL shader compile failed");
        glDeleteShader(sh);
        return 0;
    }
    return sh;
}

static GLuint link_gl_program(const char *vsrc, const char *fsrc,
                              bool bind_ui_attrs, char *err_buf, uint32_t err_cap) {
    GLuint vs = compile_gl_shader(GL_VERTEX_SHADER, vsrc, err_buf, err_cap);
    if (!vs) return 0;
    GLuint fs = compile_gl_shader(GL_FRAGMENT_SHADER, fsrc, err_buf, err_cap);
    if (!fs) {
        glDeleteShader(vs);
        return 0;
    }
    GLuint prog = glCreateProgram();
    if (!prog) {
        glDeleteShader(vs);
        glDeleteShader(fs);
        write_err(err_buf, err_cap, "glCreateProgram failed");
        return 0;
    }
    glAttachShader(prog, vs);
    glAttachShader(prog, fs);
    if (bind_ui_attrs) {
        glBindAttribLocation(prog, 0, "a_quad");
        glBindAttribLocation(prog, 1, "a_rect");
        glBindAttribLocation(prog, 2, "a_clip");
        glBindAttribLocation(prog, 3, "a_uv");
        glBindAttribLocation(prog, 4, "a_color");
        glBindAttribLocation(prog, 5, "a_color2");
        glBindAttribLocation(prog, 6, "a_params");
    } else {
        glBindAttribLocation(prog, 0, "a_pos");
    }
    glLinkProgram(prog);
    glDeleteShader(vs);
    glDeleteShader(fs);
    GLint ok = 0;
    glGetProgramiv(prog, GL_LINK_STATUS, &ok);
    if (!ok) {
        char log[1024];
        GLsizei len = 0;
        glGetProgramInfoLog(prog, (GLsizei)sizeof(log) - 1, &len, log);
        log[len] = '\0';
        write_err(err_buf, err_cap, log[0] ? log : "GLSL program link failed");
        glDeleteProgram(prog);
        return 0;
    }
    return prog;
}

static GLint shader_uniform_loc(struct kms_shader_slot *ss, const char *name) {
    for (uint32_t i = 0; i < ss->ucache_count; i++) {
        if (strcmp(ss->ucache_names[i], name) == 0) {
            return ss->ucache_locs[i];
        }
    }
    GLint loc = glGetUniformLocation(ss->program, name);
    if (ss->ucache_count < KMS_MAX_UNIFORMS) {
        snprintf(ss->ucache_names[ss->ucache_count], sizeof(ss->ucache_names[0]), "%s", name);
        ss->ucache_locs[ss->ucache_count] = loc;
        ss->ucache_count++;
    }
    return loc;
}

/* Built-in scene compositor shaders (top-left origin pixel coordinates + output transform!) */
static const char *k_rect_vs =
    "precision highp float;\n"
    "attribute vec2 a_pos;\n"
    "uniform vec2 u_res;\n"
    "uniform vec4 u_rect;\n"
    "uniform float u_xform;\n"
    "varying vec2 v_local_px;\n"
    "vec2 apply_xform(vec2 p, float xf) {\n"
    "  if (xf > 2.5) return vec2(p.y, -p.x);\n"
    "  if (xf > 1.5) return vec2(-p.x, -p.y);\n"
    "  if (xf > 0.5) return vec2(-p.y, p.x);\n"
    "  return p;\n"
    "}\n"
    "void main() {\n"
    "  vec2 px = u_rect.xy + a_pos * u_rect.zw;\n"
    "  v_local_px = a_pos * u_rect.zw;\n"
    "  vec2 ndc = (px / u_res) * 2.0 - 1.0;\n"
    "  vec2 p = apply_xform(vec2(ndc.x, -ndc.y), u_xform);\n"
    "  gl_Position = vec4(p, 0.0, 1.0);\n"
    "}\n";

static const char *k_rect_fs =
    "precision highp float;\n"
    "uniform vec4 u_rect;\n"
    "uniform vec4 u_fill;\n"
    "uniform vec4 u_border;\n"
    "uniform float u_bw;\n"
    "varying vec2 v_local_px;\n"
    "void main() {\n"
    "  bool on_border = (u_bw > 0.0) && (\n"
    "      v_local_px.x < u_bw || v_local_px.y < u_bw ||\n"
    "      v_local_px.x >= (u_rect.z - u_bw) || v_local_px.y >= (u_rect.w - u_bw));\n"
    "  vec4 col = on_border ? u_border : u_fill;\n"
    "  if (col.a <= 0.001) discard;\n"
    "  gl_FragColor = vec4(col.rgb * col.a, col.a);\n"
    "}\n";

static const char *k_quad_vs =
    "precision highp float;\n"
    "attribute vec2 a_pos;\n"
    "uniform vec2 u_res;\n"
    "uniform vec4 u_rect;\n"
    "uniform vec4 u_uv;\n"
    "uniform float u_xform;\n"
    "varying vec2 v_uv;\n"
    "vec2 apply_xform(vec2 p, float xf) {\n"
    "  if (xf > 2.5) return vec2(p.y, -p.x);\n"
    "  if (xf > 1.5) return vec2(-p.x, -p.y);\n"
    "  if (xf > 0.5) return vec2(-p.y, p.x);\n"
    "  return p;\n"
    "}\n"
    "void main() {\n"
    "  vec2 px = u_rect.xy + a_pos * u_rect.zw;\n"
    "  v_uv = mix(u_uv.xy, u_uv.zw, a_pos);\n"
    "  vec2 ndc = (px / u_res) * 2.0 - 1.0;\n"
    "  vec2 p = apply_xform(vec2(ndc.x, -ndc.y), u_xform);\n"
    "  gl_Position = vec4(p, 0.0, 1.0);\n"
    "}\n";

static const char *k_quad_fs =
    "precision highp float;\n"
    "uniform sampler2D u_tex;\n"
    "uniform float u_bgra;\n"
    "varying vec2 v_uv;\n"
    "void main() {\n"
    "  vec4 s = texture2D(u_tex, v_uv);\n"
    "  if (u_bgra > 0.5) s = vec4(s.bgr, s.a);\n"
    "  if (u_bgra > 1.5) s.a = 1.0;\n"
    "  gl_FragColor = s;\n"
    "}\n";

/* Fullscreen vertex shader for Tier 0 fragment-only glisp shaders */
static const char *k_fs_vert_es300 =
    "#version 300 es\n"
    "in vec2 a_pos;\n"
    "out vec2 v_uv;\n"
    "void main() {\n"
    "  v_uv = a_pos;\n"
    "  gl_Position = vec4(a_pos * 2.0 - 1.0, 0.0, 1.0);\n"
    "}\n";

static const char *k_fs_vert_es100 =
    "attribute vec2 a_pos;\n"
    "varying vec2 v_uv;\n"
    "void main() {\n"
    "  v_uv = a_pos;\n"
    "  gl_Position = vec4(a_pos * 2.0 - 1.0, 0.0, 1.0);\n"
    "}\n";

bool kms_gl_init(hal_ctx_t *ctx) {
    resolve_gl_procs();

    EGLDisplay dpy = EGL_NO_DISPLAY;
    if (ctx->cfg.headless_p) {
        if (fn_eglGetPlatformDisplayEXT) {
            dpy = fn_eglGetPlatformDisplayEXT(EGL_PLATFORM_SURFACELESS_MESA, EGL_DEFAULT_DISPLAY, NULL);
        }
        if (dpy == EGL_NO_DISPLAY) {
            dpy = eglGetDisplay(EGL_DEFAULT_DISPLAY);
        }
        ctx->egl_surfaceless_p = true;
    } else if (ctx->gbm_dev) {
        if (fn_eglGetPlatformDisplayEXT) {
            dpy = fn_eglGetPlatformDisplayEXT(EGL_PLATFORM_GBM_KHR, ctx->gbm_dev, NULL);
        }
        if (dpy == EGL_NO_DISPLAY) {
            dpy = eglGetDisplay((EGLNativeDisplayType)ctx->gbm_dev);
        }
        ctx->egl_surfaceless_p = false;
    }

    if (dpy == EGL_NO_DISPLAY) {
        fprintf(stderr, "[hal_kms] eglGetDisplay failed\n");
        return false;
    }
    EGLint major = 0, minor = 0;
    if (!eglInitialize(dpy, &major, &minor)) {
        fprintf(stderr, "[hal_kms] eglInitialize failed (0x%x)\n", eglGetError());
        return false;
    }
    if (!eglBindAPI(EGL_OPENGL_ES_API)) {
        fprintf(stderr, "[hal_kms] eglBindAPI(GLES) failed\n");
        eglTerminate(dpy);
        return false;
    }

    EGLint surf_type = ctx->cfg.headless_p ? EGL_PBUFFER_BIT : EGL_WINDOW_BIT;
    EGLint cfg_attribs[] = {
        EGL_SURFACE_TYPE, surf_type,
        EGL_RED_SIZE, 8,
        EGL_GREEN_SIZE, 8,
        EGL_BLUE_SIZE, 8,
        EGL_RENDERABLE_TYPE, EGL_OPENGL_ES2_BIT,
        EGL_NONE
    };
    EGLConfig cfgs[128];
    EGLint ncfg = 0;
    if (!eglChooseConfig(dpy, cfg_attribs, cfgs, 128, &ncfg) || ncfg < 1) {
        /* Fallback for surfaceless Mesa configs without pbuffer bit */
        EGLint fallback_attribs[] = {
            EGL_RED_SIZE, 8, EGL_GREEN_SIZE, 8, EGL_BLUE_SIZE, 8,
            EGL_RENDERABLE_TYPE, EGL_OPENGL_ES2_BIT,
            EGL_NONE
        };
        if (!eglChooseConfig(dpy, fallback_attribs, cfgs, 128, &ncfg) || ncfg < 1) {
            fprintf(stderr, "[hal_kms] eglChooseConfig failed\n");
            eglTerminate(dpy);
            return false;
        }
    }

    EGLConfig cfg = cfgs[0];
    uint32_t chosen_gbm_fmt = GBM_FORMAT_XRGB8888;
    if (!ctx->cfg.headless_p) {
        /* Match EGL_NATIVE_VISUAL_ID to a scanout-compatible GBM fourcc so
         * eglCreateWindowSurface never returns EGL_BAD_MATCH (0x3009) on
         * 10-bit/ARGB Mesa drivers (e.g. AMD Radeon / Panfrost). */
        bool matched = false;
        const uint32_t want_fmts[2] = { GBM_FORMAT_XRGB8888, GBM_FORMAT_ARGB8888 };
        for (int pass = 0; pass < 2 && !matched; pass++) {
            for (EGLint i = 0; i < ncfg; i++) {
                EGLint vis = 0;
                if (eglGetConfigAttrib(dpy, cfgs[i], EGL_NATIVE_VISUAL_ID, &vis) &&
                    (uint32_t)vis == want_fmts[pass]) {
                    cfg = cfgs[i];
                    chosen_gbm_fmt = want_fmts[pass];
                    matched = true;
                    break;
                }
            }
        }
        if (!matched) {
            EGLint vis = 0;
            if (eglGetConfigAttrib(dpy, cfg, EGL_NATIVE_VISUAL_ID, &vis) && vis != 0) {
                chosen_gbm_fmt = (uint32_t)vis;
            }
        }
    }
    ctx->gbm_format = chosen_gbm_fmt;

    /* Try GLES 3.0 first, fall back cleanly to GLES 2.0 (e.g. MNT Reform etnaviv) */
    EGLint ctx_es3[] = { EGL_CONTEXT_CLIENT_VERSION, 3, EGL_NONE };
    EGLint ctx_es2[] = { EGL_CONTEXT_CLIENT_VERSION, 2, EGL_NONE };
    EGLContext ectx = eglCreateContext(dpy, cfg, EGL_NO_CONTEXT, ctx_es3);
    int gles_ver = 3;
    if (ectx == EGL_NO_CONTEXT) {
        ectx = eglCreateContext(dpy, cfg, EGL_NO_CONTEXT, ctx_es2);
        gles_ver = 2;
    }
    if (ectx == EGL_NO_CONTEXT) {
        fprintf(stderr, "[hal_kms] eglCreateContext failed (0x%x)\n", eglGetError());
        eglTerminate(dpy);
        return false;
    }

    /* In headless mode, make surfaceless context current immediately */
    if (ctx->cfg.headless_p) {
        if (!eglMakeCurrent(dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, ectx)) {
            fprintf(stderr, "[hal_kms] eglMakeCurrent(surfaceless) failed (0x%x)\n", eglGetError());
            eglDestroyContext(dpy, ectx);
            eglTerminate(dpy);
            return false;
        }
    }

    ctx->egl_dpy = dpy;
    ctx->egl_ctx = ectx;
    ctx->egl_cfg = cfg;
    atomic_store_explicit(&ctx->gles_version, gles_ver, memory_order_release);
    atomic_store_explicit(&ctx->shader_supported, true, memory_order_release);

    if (ctx->cfg.headless_p) {
        /* Finish GL program init now (for bare-metal, called right after first output EGLSurface) */
        const char *ver_str = (const char *)glGetString(GL_VERSION);
        if (ver_str && strstr(ver_str, "ES 3.")) {
            atomic_store_explicit(&ctx->gles_version, 3, memory_order_release);
        } else if (ver_str && strstr(ver_str, "ES 2.")) {
            atomic_store_explicit(&ctx->gles_version, 2, memory_order_release);
        }
    }
    return true;
}

static bool kms_gl_ensure_programs(hal_ctx_t *ctx) {
    if (ctx->prog_rect && ctx->prog_quad && ctx->unit_quad_vbo) return true;
    resolve_gl_procs();

    const char *ver_str = (const char *)glGetString(GL_VERSION);
    if (ver_str && strstr(ver_str, "ES 3.")) {
        atomic_store_explicit(&ctx->gles_version, 3, memory_order_release);
    } else if (ver_str && strstr(ver_str, "ES 2.")) {
        atomic_store_explicit(&ctx->gles_version, 2, memory_order_release);
    }

    char err[512];
    ctx->prog_rect = link_gl_program(k_rect_vs, k_rect_fs, false, err, sizeof(err));
    if (!ctx->prog_rect) {
        fprintf(stderr, "[hal_kms] rect shader error: %s\n", err);
        return false;
    }
    ctx->rect_u_res    = glGetUniformLocation(ctx->prog_rect, "u_res");
    ctx->rect_u_rect   = glGetUniformLocation(ctx->prog_rect, "u_rect");
    ctx->rect_u_fill   = glGetUniformLocation(ctx->prog_rect, "u_fill");
    ctx->rect_u_border = glGetUniformLocation(ctx->prog_rect, "u_border");
    ctx->rect_u_bw     = glGetUniformLocation(ctx->prog_rect, "u_bw");
    ctx->rect_u_xform  = glGetUniformLocation(ctx->prog_rect, "u_xform");

    ctx->prog_quad = link_gl_program(k_quad_vs, k_quad_fs, false, err, sizeof(err));
    if (!ctx->prog_quad) {
        fprintf(stderr, "[hal_kms] quad shader error: %s\n", err);
        return false;
    }
    ctx->quad_u_res   = glGetUniformLocation(ctx->prog_quad, "u_res");
    ctx->quad_u_rect  = glGetUniformLocation(ctx->prog_quad, "u_rect");
    ctx->quad_u_uv    = glGetUniformLocation(ctx->prog_quad, "u_uv");
    ctx->quad_u_tex   = glGetUniformLocation(ctx->prog_quad, "u_tex");
    ctx->quad_u_bgra  = glGetUniformLocation(ctx->prog_quad, "u_bgra");
    ctx->quad_u_xform = glGetUniformLocation(ctx->prog_quad, "u_xform");

    glGenBuffers(1, &ctx->unit_quad_vbo);
    glBindBuffer(GL_ARRAY_BUFFER, ctx->unit_quad_vbo);
    glBufferData(GL_ARRAY_BUFFER, sizeof(k_unit_quad), k_unit_quad, GL_STATIC_DRAW);

    glGenBuffers(1, &ctx->ui_inst_vbo);
    glBindBuffer(GL_ARRAY_BUFFER, 0);
    return true;
}

EGLSurface kms_gl_create_window_surface(hal_ctx_t *ctx, struct gbm_surface *gbm_surf) {
    if (!ctx || !gbm_surf || ctx->egl_dpy == EGL_NO_DISPLAY) return EGL_NO_SURFACE;
    resolve_gl_procs();
    EGLSurface surf = EGL_NO_SURFACE;
    if (fn_eglCreatePlatformWindowSurfaceEXT) {
        surf = fn_eglCreatePlatformWindowSurfaceEXT(ctx->egl_dpy, ctx->egl_cfg, gbm_surf, NULL);
    }
    if (surf == EGL_NO_SURFACE) {
        surf = eglCreateWindowSurface(ctx->egl_dpy, ctx->egl_cfg,
                                      (EGLNativeWindowType)gbm_surf, NULL);
    }
    return surf;
}

bool kms_gl_activate_first_output(hal_ctx_t *ctx) {
    if (!ctx || ctx->egl_dpy == EGL_NO_DISPLAY || ctx->egl_ctx == EGL_NO_CONTEXT) return false;
    EGLSurface first_surf = EGL_NO_SURFACE;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use && ctx->outputs[i].enabled &&
            ctx->outputs[i].egl_surf != EGL_NO_SURFACE) {
            first_surf = ctx->outputs[i].egl_surf;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    if (!eglMakeCurrent(ctx->egl_dpy, first_surf, first_surf, ctx->egl_ctx)) {
        fprintf(stderr, "[hal_kms] eglMakeCurrent(initial output) failed: 0x%x\n", eglGetError());
        return false;
    }
    return kms_gl_ensure_programs(ctx);
}

bool kms_gl_create_headless_output(hal_ctx_t *ctx, struct kms_output *out, uint32_t w, uint32_t h) {
    if (!kms_gl_ensure_programs(ctx)) return false;
    GLuint tex = 0, fbo = 0;
    glGenTextures(1, &tex);
    glBindTexture(GL_TEXTURE_2D, tex);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
    glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, (GLsizei)w, (GLsizei)h, 0, GL_RGBA, GL_UNSIGNED_BYTE, NULL);

    glGenFramebuffers(1, &fbo);
    glBindFramebuffer(GL_FRAMEBUFFER, fbo);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, tex, 0);
    GLenum st = glCheckFramebufferStatus(GL_FRAMEBUFFER);
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
    glBindTexture(GL_TEXTURE_2D, 0);

    if (st != GL_FRAMEBUFFER_COMPLETE) {
        glDeleteFramebuffers(1, &fbo);
        glDeleteTextures(1, &tex);
        return false;
    }
    out->headless_tex = tex;
    out->headless_fbo = fbo;
    return true;
}

void kms_gl_destroy_output_postprocess(hal_ctx_t *ctx, struct kms_output *out) {
    (void)ctx;
    if (!out) return;
    if (out->pp_scene_fbo) { glDeleteFramebuffers(1, &out->pp_scene_fbo); out->pp_scene_fbo = 0; }
    if (out->pp_scene_tex) { glDeleteTextures(1, &out->pp_scene_tex); out->pp_scene_tex = 0; }
    for (int b = 0; b < 2; b++) {
        if (out->pp_temp_fbo[b])  { glDeleteFramebuffers(1, &out->pp_temp_fbo[b]);  out->pp_temp_fbo[b] = 0; }
        if (out->pp_temp_tex[b])  { glDeleteTextures(1, &out->pp_temp_tex[b]);      out->pp_temp_tex[b] = 0; }
        if (out->pp_bloom_fbo[b]) { glDeleteFramebuffers(1, &out->pp_bloom_fbo[b]); out->pp_bloom_fbo[b] = 0; }
        if (out->pp_bloom_tex[b]) { glDeleteTextures(1, &out->pp_bloom_tex[b]);     out->pp_bloom_tex[b] = 0; }
    }
    out->pp_w = 0;
    out->pp_h = 0;
    out->pp_temp_idx = 0;
    out->pp_temp_valid = false;
}

void kms_gl_destroy_headless_output(hal_ctx_t *ctx, struct kms_output *out) {
    kms_gl_destroy_output_postprocess(ctx, out);
    if (out->headless_fbo) {
        glDeleteFramebuffers(1, &out->headless_fbo);
        out->headless_fbo = 0;
    }
    if (out->headless_tex) {
        glDeleteTextures(1, &out->headless_tex);
        out->headless_tex = 0;
    }
}

static void destroy_texture_slot_gl(hal_ctx_t *ctx, struct kms_texture_slot *ts) {
    if (ts->gpu_fbo[0] || ts->gpu_fbo[1]) {
        for (int b = 0; b < 2; b++) {
            if (ts->gpu_fbo[b]) glDeleteFramebuffers(1, &ts->gpu_fbo[b]);
            if (ts->gpu_tex[b]) glDeleteTextures(1, &ts->gpu_tex[b]);
        }
        ts->gl_fbo = 0;
        ts->gl_tex = 0;
    } else {
        if (ts->gl_fbo) glDeleteFramebuffers(1, &ts->gl_fbo);
        if (ts->gl_tex) glDeleteTextures(1, &ts->gl_tex);
    }
    if (ts->egl_image && fn_eglDestroyImageKHR) {
        fn_eglDestroyImageKHR(ctx->egl_dpy, ts->egl_image);
    }
    if (ts->dmabuf_fd >= 0) close(ts->dmabuf_fd);
    free(ts->cpu_pixels);
    memset(ts, 0, sizeof(*ts));
    ts->dmabuf_fd = -1;
}

void kms_gl_shutdown(hal_ctx_t *ctx) {
    if (ctx->egl_dpy == EGL_NO_DISPLAY) return;
    if (ctx->egl_ctx != EGL_NO_CONTEXT) {
        eglMakeCurrent(ctx->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, ctx->egl_ctx);
        for (uint32_t i = 0; i < KMS_MAX_TEXTURES; i++) {
            struct kms_texture_slot *ts = &ctx->textures[i];
            if (!ts->in_use) continue;
            destroy_texture_slot_gl(ctx, ts);
        }
        for (uint32_t i = 0; i < KMS_MAX_SHADERS; i++) {
            if (ctx->shaders[i].in_use && ctx->shaders[i].program) {
                glDeleteProgram(ctx->shaders[i].program);
            }
            ctx->shaders[i].in_use = false;
            ctx->shaders[i].program = 0;
        }
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use) {
                kms_gl_destroy_headless_output(ctx, &ctx->outputs[i]);
                if (ctx->outputs[i].egl_surf != EGL_NO_SURFACE) {
                    eglDestroySurface(ctx->egl_dpy, ctx->outputs[i].egl_surf);
                    ctx->outputs[i].egl_surf = EGL_NO_SURFACE;
                }
            }
        }
        if (ctx->prog_rect) glDeleteProgram(ctx->prog_rect);
        if (ctx->prog_quad) glDeleteProgram(ctx->prog_quad);
        if (ctx->prog_disp_light)    { glDeleteProgram(ctx->prog_disp_light);    ctx->prog_disp_light = 0; }
        if (ctx->prog_disp_full)     { glDeleteProgram(ctx->prog_disp_full);     ctx->prog_disp_full = 0; }
        if (ctx->prog_disp_temporal) { glDeleteProgram(ctx->prog_disp_temporal); ctx->prog_disp_temporal = 0; }
        if (ctx->prog_disp_blur)     { glDeleteProgram(ctx->prog_disp_blur);     ctx->prog_disp_blur = 0; }
        ctx->disp_progs_tried = false;
        if (ctx->unit_quad_vbo) glDeleteBuffers(1, &ctx->unit_quad_vbo);
        if (ctx->ui_inst_vbo) glDeleteBuffers(1, &ctx->ui_inst_vbo);
        if (ctx->sw_cursor_tex) {
            glDeleteTextures(1, &ctx->sw_cursor_tex);
            ctx->sw_cursor_tex = 0;
        }
        free(ctx->ui_gles2_buf);
        ctx->ui_gles2_buf = NULL;
        ctx->ui_gles2_cap = 0;
        eglMakeCurrent(ctx->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, EGL_NO_CONTEXT);
        eglDestroyContext(ctx->egl_dpy, ctx->egl_ctx);
        ctx->egl_ctx = EGL_NO_CONTEXT;
    }
    eglTerminate(ctx->egl_dpy);
    ctx->egl_dpy = EGL_NO_DISPLAY;
}

void kms_gl_sync_textures(hal_ctx_t *ctx) {
    pthread_mutex_lock(&ctx->tex_lock);
    for (uint32_t i = 0; i < KMS_MAX_TEXTURES; i++) {
        struct kms_texture_slot *ts = &ctx->textures[i];
        if (!ts->in_use) continue;
        if (ts->pending_destroy) {
            destroy_texture_slot_gl(ctx, ts);
            continue;
        }
        if (!ts->is_gpu_target && !ts->is_dmabuf && ts->dirty && ts->cpu_pixels) {
            if (!ts->gl_tex) {
                glGenTextures(1, &ts->gl_tex);
                glBindTexture(GL_TEXTURE_2D, ts->gl_tex);
                glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
                glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
                glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
                glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
                glPixelStorei(GL_UNPACK_ALIGNMENT, 4);
                glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, (GLsizei)ts->width, (GLsizei)ts->height,
                             0, GL_RGBA, GL_UNSIGNED_BYTE, ts->cpu_pixels);
            } else {
                glBindTexture(GL_TEXTURE_2D, ts->gl_tex);
                glPixelStorei(GL_UNPACK_ALIGNMENT, 4);
                uint32_t y0 = ts->dirty_y0 < ts->height ? ts->dirty_y0 : 0;
                uint32_t y1 = ts->dirty_y1 <= ts->height ? ts->dirty_y1 : ts->height;
                if (y1 > y0) {
                    glTexSubImage2D(GL_TEXTURE_2D, 0, 0, (GLint)y0,
                                    (GLsizei)ts->width, (GLsizei)(y1 - y0),
                                    GL_RGBA, GL_UNSIGNED_BYTE,
                                    ts->cpu_pixels + (size_t)y0 * (size_t)ts->width * 4u);
                }
            }
            glBindTexture(GL_TEXTURE_2D, 0);
            ts->dirty = false;
            ts->dirty_x0 = ts->width;
            ts->dirty_y0 = ts->height;
            ts->dirty_x1 = 0;
            ts->dirty_y1 = 0;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
}

static void rgba_u32_to_f4(uint32_t rgba, float out[4]) {
    out[0] = (float)((rgba >> 24) & 0xFFu) / 255.0f;
    out[1] = (float)((rgba >> 16) & 0xFFu) / 255.0f;
    out[2] = (float)((rgba >>  8) & 0xFFu) / 255.0f;
    out[3] = (float)(rgba & 0xFFu) / 255.0f;
}

void kms_gl_destroy_foreign_gl(hal_ctx_t *ctx, struct kms_foreign_surface *fs) {
    if (!fs) return;
    if (fs->gl_tex) {
        glDeleteTextures(1, &fs->gl_tex);
        fs->gl_tex = 0;
    }
    if (fs->egl_image && fn_eglDestroyImageKHR && ctx && ctx->egl_dpy != EGL_NO_DISPLAY) {
        fn_eglDestroyImageKHR(ctx->egl_dpy, fs->egl_image);
        fs->egl_image = EGL_NO_IMAGE_KHR;
    }
}

void kms_gl_sync_foreign_surfaces(hal_ctx_t *ctx) {
    if (!ctx || !ctx->foreign_surfaces) return;
    pthread_mutex_lock(&ctx->foreign_lock);
    for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES; i++) {
        struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
        if (!fs->in_use) continue;
        if (fs->pending_destroy) {
            kms_gl_destroy_foreign_gl(ctx, fs);
            fs->in_use = false;
            fs->pending_destroy = false;
            continue;
        }
        if (!fs->dirty) continue;

        if (fs->buffer_is_dmabuf && fs->pending_dmabuf_n_planes >= 1u &&
            fs->pending_dmabuf_fds[0] >= 0) {
            static const EGLint k_fd_attr[4] = {
                EGL_DMA_BUF_PLANE0_FD_EXT, EGL_DMA_BUF_PLANE1_FD_EXT,
                EGL_DMA_BUF_PLANE2_FD_EXT, EGL_DMA_BUF_PLANE3_FD_EXT,
            };
            static const EGLint k_off_attr[4] = {
                EGL_DMA_BUF_PLANE0_OFFSET_EXT, EGL_DMA_BUF_PLANE1_OFFSET_EXT,
                EGL_DMA_BUF_PLANE2_OFFSET_EXT, EGL_DMA_BUF_PLANE3_OFFSET_EXT,
            };
            static const EGLint k_pitch_attr[4] = {
                EGL_DMA_BUF_PLANE0_PITCH_EXT, EGL_DMA_BUF_PLANE1_PITCH_EXT,
                EGL_DMA_BUF_PLANE2_PITCH_EXT, EGL_DMA_BUF_PLANE3_PITCH_EXT,
            };
            static const EGLint k_mod_lo_attr[4] = {
                EGL_DMA_BUF_PLANE0_MODIFIER_LO_EXT, EGL_DMA_BUF_PLANE1_MODIFIER_LO_EXT,
                EGL_DMA_BUF_PLANE2_MODIFIER_LO_EXT, EGL_DMA_BUF_PLANE3_MODIFIER_LO_EXT,
            };
            static const EGLint k_mod_hi_attr[4] = {
                EGL_DMA_BUF_PLANE0_MODIFIER_HI_EXT, EGL_DMA_BUF_PLANE1_MODIFIER_HI_EXT,
                EGL_DMA_BUF_PLANE2_MODIFIER_HI_EXT, EGL_DMA_BUF_PLANE3_MODIFIER_HI_EXT,
            };

            uint32_t np = fs->pending_dmabuf_n_planes;
            if (np > 4u) np = 4u;
            int fds[4] = { -1, -1, -1, -1 };
            for (uint32_t p = 0; p < np; p++) {
                fds[p] = fs->pending_dmabuf_fds[p];
                fs->pending_dmabuf_fds[p] = -1;
            }
            fs->pending_dmabuf_n_planes = 0;

            if (fn_eglCreateImageKHR && fn_glEGLImageTargetTexture2DOES) {
                bool has_mod = (fs->pending_dmabuf_mod != 0x00ffffffffffffffULL);
                EGLint attrs[64];
                int k = 0;
                attrs[k++] = EGL_WIDTH;                attrs[k++] = (EGLint)fs->pending_dmabuf_w;
                attrs[k++] = EGL_HEIGHT;               attrs[k++] = (EGLint)fs->pending_dmabuf_h;
                attrs[k++] = EGL_LINUX_DRM_FOURCC_EXT; attrs[k++] = (EGLint)fs->pending_dmabuf_fmt;
                for (uint32_t p = 0; p < np; p++) {
                    attrs[k++] = k_fd_attr[p];    attrs[k++] = fds[p];
                    attrs[k++] = k_off_attr[p];   attrs[k++] = (EGLint)fs->pending_dmabuf_offsets[p];
                    attrs[k++] = k_pitch_attr[p]; attrs[k++] = (EGLint)fs->pending_dmabuf_strides[p];
                    if (has_mod) {
                        attrs[k++] = k_mod_lo_attr[p];
                        attrs[k++] = (EGLint)(fs->pending_dmabuf_mod & 0xFFFFFFFFu);
                        attrs[k++] = k_mod_hi_attr[p];
                        attrs[k++] = (EGLint)(fs->pending_dmabuf_mod >> 32);
                    }
                }
                attrs[k++] = EGL_NONE;

                EGLImageKHR img = fn_eglCreateImageKHR(
                    ctx->egl_dpy, EGL_NO_CONTEXT, EGL_LINUX_DMA_BUF_EXT, NULL, attrs);
                /* Fallback for legacy GLES drivers without explicit modifier ext on 1-plane linear */
                if (img == EGL_NO_IMAGE_KHR && np == 1u && fs->pending_dmabuf_mod == 0u) {
                    EGLint fallback_attrs[] = {
                        EGL_WIDTH, (EGLint)fs->pending_dmabuf_w,
                        EGL_HEIGHT, (EGLint)fs->pending_dmabuf_h,
                        EGL_LINUX_DRM_FOURCC_EXT, (EGLint)fs->pending_dmabuf_fmt,
                        EGL_DMA_BUF_PLANE0_FD_EXT, fds[0],
                        EGL_DMA_BUF_PLANE0_OFFSET_EXT, (EGLint)fs->pending_dmabuf_offsets[0],
                        EGL_DMA_BUF_PLANE0_PITCH_EXT, (EGLint)fs->pending_dmabuf_strides[0],
                        EGL_NONE
                    };
                    img = fn_eglCreateImageKHR(
                        ctx->egl_dpy, EGL_NO_CONTEXT, EGL_LINUX_DMA_BUF_EXT, NULL, fallback_attrs);
                }
                if (img != EGL_NO_IMAGE_KHR) {
                    if (fs->egl_image && fn_eglDestroyImageKHR) {
                        fn_eglDestroyImageKHR(ctx->egl_dpy, fs->egl_image);
                    }
                    fs->egl_image = img;
                    if (!fs->gl_tex) {
                        glGenTextures(1, &fs->gl_tex);
                        glBindTexture(GL_TEXTURE_2D, fs->gl_tex);
                        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
                        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
                        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
                        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
                    } else {
                        glBindTexture(GL_TEXTURE_2D, fs->gl_tex);
                    }
                    fn_glEGLImageTargetTexture2DOES(GL_TEXTURE_2D, (GLeglImageOES)img);
                    glBindTexture(GL_TEXTURE_2D, 0);
                } else {
                    static uint32_t s_dmabuf_err_count = 0;
                    if (++s_dmabuf_err_count <= 5u) {
                        fprintf(stderr, "[hal_kms] eglCreateImageKHR DMA-BUF import failed "
                                "(%ux%u fmt=0x%x planes=%u mod=0x%llx eglErr=0x%x)\n",
                                fs->pending_dmabuf_w, fs->pending_dmabuf_h,
                                fs->pending_dmabuf_fmt, np,
                                (unsigned long long)fs->pending_dmabuf_mod,
                                (unsigned)eglGetError());
                    }
                }
            }
            for (uint32_t p = 0; p < np; p++) {
                if (fds[p] >= 0) close(fds[p]);
            }
            fs->dirty = false;
        } else if (!fs->buffer_is_dmabuf && fs->shm_map && fs->shm_w > 0 && fs->shm_h > 0) {
            if (fs->egl_image && fn_eglDestroyImageKHR) {
                fn_eglDestroyImageKHR(ctx->egl_dpy, fs->egl_image);
                fs->egl_image = EGL_NO_IMAGE_KHR;
            }
            if (!fs->gl_tex) {
                glGenTextures(1, &fs->gl_tex);
                glBindTexture(GL_TEXTURE_2D, fs->gl_tex);
                glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
                glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
                glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
                glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
            } else {
                glBindTexture(GL_TEXTURE_2D, fs->gl_tex);
            }
            glPixelStorei(GL_UNPACK_ALIGNMENT, 4);
            if (fs->shm_stride == fs->shm_w * 4u) {
                glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, (GLsizei)fs->shm_w, (GLsizei)fs->shm_h,
                             0, GL_RGBA, GL_UNSIGNED_BYTE, fs->shm_map);
            } else {
                glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, (GLsizei)fs->shm_w, (GLsizei)fs->shm_h,
                             0, GL_RGBA, GL_UNSIGNED_BYTE, NULL);
                for (uint32_t row = 0; row < fs->shm_h; row++) {
                    glTexSubImage2D(GL_TEXTURE_2D, 0, 0, (GLint)row, (GLsizei)fs->shm_w, 1,
                                    GL_RGBA, GL_UNSIGNED_BYTE,
                                    fs->shm_map + (size_t)row * (size_t)fs->shm_stride);
                }
            }
            glBindTexture(GL_TEXTURE_2D, 0);
            fs->dirty = false;
        }
    }
    pthread_mutex_unlock(&ctx->foreign_lock);
}

static void logical_rect_to_gl_scissor(const struct kms_output *out,
                                       float log_w, float log_h,
                                       float lx, float ly, float rw, float rh,
                                       int *ix, int *iy, int *iw, int *ih) {
    uint32_t pw = out->width;
    uint32_t ph = out->height;
    float u0 = (log_w > 0.0f) ? (lx / log_w) : 0.0f;
    float v0 = (log_h > 0.0f) ? (ly / log_h) : 0.0f;
    float u1 = (log_w > 0.0f) ? ((lx + rw) / log_w) : 0.0f;
    float v1 = (log_h > 0.0f) ? ((ly + rh) / log_h) : 0.0f;
    float sx0, sy0, sx1, sy1;
    switch (out->transform & 3u) {
    case 1u:
        sx0 = v0;        sx1 = v1;
        sy0 = u0;        sy1 = u1;
        break;
    case 2u:
        sx0 = 1.0f - u1; sx1 = 1.0f - u0;
        sy0 = v0;        sy1 = v1;
        break;
    case 3u:
        sx0 = 1.0f - v1; sx1 = 1.0f - v0;
        sy0 = 1.0f - u1; sy1 = 1.0f - u0;
        break;
    default:
        sx0 = u0;        sx1 = u1;
        sy0 = 1.0f - v1; sy1 = 1.0f - v0;
        break;
    }
    int x0 = (int)floorf(sx0 * (float)pw);
    int y0 = (int)floorf(sy0 * (float)ph);
    int x1 = (int)ceilf(sx1 * (float)pw);
    int y1 = (int)ceilf(sy1 * (float)ph);
    if (x0 < 0) x0 = 0;
    if (y0 < 0) y0 = 0;
    if (x1 > (int)pw) x1 = (int)pw;
    if (y1 > (int)ph) y1 = (int)ph;
    *ix = x0;
    *iy = y0;
    *iw = (x1 > x0) ? (x1 - x0) : 0;
    *ih = (y1 > y0) ? (y1 - y0) : 0;
}

/* --------------------------------------------------------------------------
 * Whole-Output Display Emulation Post-Process Pipeline (Light / Rich / Ultra)
 * -------------------------------------------------------------------------- */

static const char *k_disp_vert_es100 =
    "#version 100\n"
    "attribute vec2 a_pos;\n"
    "varying vec2 v_uv;\n"
    "void main() {\n"
    "  v_uv = a_pos;\n"
    "  gl_Position = vec4(a_pos * 2.0 - 1.0, 0.0, 1.0);\n"
    "}\n";

/* GLES 2.0 ultra-compact single-pass display emulation (:light, MNT Reform safe!) */
static const char *k_disp_light_frag_es100 =
    "#version 100\n"
    "#ifdef GL_FRAGMENT_PRECISION_HIGH\n"
    "precision highp float;\n"
    "#else\n"
    "precision mediump float;\n"
    "#endif\n"
    "varying vec2 v_uv;\n"
    "uniform sampler2D u_scene;\n"
    "uniform vec2 u_res;\n"
    "uniform vec4 u_mode;\n"
    "uniform vec4 u_p1;\n"
    "uniform vec4 u_p2;\n"
    "uniform vec3 u_tint;\n"
    "uniform vec3 u_bgtint;\n"
    "uniform float u_split;\n"
    "void main() {\n"
    "  if (u_split > 0.002 && v_uv.x < u_split) {\n"
    "    vec3 raw = texture2D(u_scene, v_uv).rgb;\n"
    "    if (abs(v_uv.x - u_split) * u_res.x < 1.5) raw = vec3(1.0, 0.35, 0.45);\n"
    "    gl_FragColor = vec4(raw, 1.0);\n"
    "    return;\n"
    "  }\n"
    "  vec3 col = texture2D(u_scene, v_uv).rgb;\n"
    "  float fam = u_mode.x;\n"
    "  float mtype = u_mode.y;\n"
    "  float isMono = u_mode.w;\n"
    "  vec2 p = v_uv * u_res;\n"
    "  float scan = u_p1.x;\n"
    "  float maskStr = u_p1.y;\n"
    "  float pitch = max(1.5, u_p1.z);\n"
    "  float vig = u_p2.z;\n"
    "  float tintAmt = u_p2.w;\n"
    "  if (isMono > 0.5) {\n"
    "    float lum = dot(col, vec3(0.299, 0.587, 0.114));\n"
    "    col = mix(col, mix(u_bgtint, u_tint, clamp(lum, 0.0, 1.0)), tintAmt);\n"
    "  } else {\n"
    "    col *= mix(vec3(1.0), u_tint, tintAmt);\n"
    "  }\n"
    "  if (fam < 1.5) {\n"
    "    float sl = sin(p.y * 3.1415926 / max(1.0, pitch * 0.55));\n"
    "    col *= (1.0 - scan * (0.5 - 0.5 * sl) * 0.82);\n"
    "    float sx = mod(floor(p.x / max(1.0, pitch * 0.34)), 3.0);\n"
    "    vec3 m = (sx < 0.5) ? vec3(1.16, 0.84, 0.84) : ((sx < 1.5) ? vec3(0.84, 1.16, 0.84) : vec3(0.84, 0.84, 1.16));\n"
    "    col *= mix(vec3(1.0), m, maskStr) * (1.0 + scan * 0.20);\n"
    "  } else if (fam < 2.5) {\n"
    "    vec2 cell = fract(p / pitch);\n"
    "    float g = step(0.10, cell.x) * step(cell.x, 0.90) * step(0.10, cell.y) * step(cell.y, 0.90);\n"
    "    float sl = 1.0 - scan * 0.24 * (0.5 - 0.5 * sin(p.y * 3.14159 / max(1.0, pitch * 0.5)));\n"
    "    col *= mix(1.0, mix(0.74, 1.05, g), maskStr) * sl;\n"
    "  } else if (fam < 3.5) {\n"
    "    vec2 cell = fract(p / pitch) - 0.5;\n"
    "    float d = 1.0 - smoothstep(0.28, 0.48, length(cell));\n"
    "    col *= mix(1.0, d * 1.24, maskStr);\n"
    "  } else {\n"
    "    vec2 gp = mod(floor(p / max(1.0, pitch * 0.5)), 64.0);\n"
    "    float g = (fract(sin(dot(gp, vec2(12.9898, 78.233))) * 437.5453) - 0.5) * 0.08 * maskStr;\n"
    "    col += vec3(g);\n"
    "  }\n"
    "  vec2 vc = v_uv * 2.0 - 1.0;\n"
    "  col *= clamp(1.0 - vig * 0.50 * dot(vc, vc), 0.25, 1.0);\n"
    "  gl_FragColor = vec4(clamp(col, 0.0, 1.0), 1.0);\n"
    "}\n";

/* Full Rich (1-pass) + Ultra (multi-pass bloom + temporal persistence) display emulation */
static const char *k_disp_full_frag_es100 =
    "#version 100\n"
    "#ifdef GL_FRAGMENT_PRECISION_HIGH\n"
    "precision highp float;\n"
    "#else\n"
    "precision mediump float;\n"
    "#endif\n"
    "varying vec2 v_uv;\n"
    "uniform sampler2D u_scene;\n"
    "uniform sampler2D u_bloom;\n"
    "uniform vec2 u_res;\n"
    "uniform vec4 u_mode;\n"
    "uniform vec4 u_p1;\n"
    "uniform vec4 u_p2;\n"
    "uniform vec3 u_tint;\n"
    "uniform vec3 u_bgtint;\n"
    "uniform float u_split;\n"
    "vec2 barrelWarp(vec2 uv, float k) {\n"
    "  if (k <= 0.0001) return uv;\n"
    "  vec2 cc = uv * 2.0 - 1.0;\n"
    "  float r2 = dot(cc, cc);\n"
    "  cc *= 1.0 + k * r2;\n"
    "  return cc * 0.5 + 0.5;\n"
    "}\n"
    "void main() {\n"
    "  if (u_split > 0.002 && v_uv.x < u_split) {\n"
    "    vec3 raw = texture2D(u_scene, v_uv).rgb;\n"
    "    if (abs(v_uv.x - u_split) * u_res.x < 1.5) raw = vec3(1.0, 0.35, 0.45);\n"
    "    gl_FragColor = vec4(raw, 1.0);\n"
    "    return;\n"
    "  }\n"
    "  float fam = u_mode.x;\n"
    "  float mtype = u_mode.y;\n"
    "  float tier = u_mode.z;\n"
    "  float isMono = u_mode.w;\n"
    "  float curv = (tier >= 0.5) ? (u_p1.w * 2.2) : 0.0;\n"
    "  vec2 uv = barrelWarp(v_uv, curv);\n"
    "  if (uv.x < 0.0 || uv.x > 1.0 || uv.y < 0.0 || uv.y > 1.0) {\n"
    "    gl_FragColor = vec4(0.02, 0.02, 0.025, 1.0);\n"
    "    return;\n"
    "  }\n"
    "  float bezel = 1.0;\n"
    "  if (curv > 0.002) {\n"
    "    vec2 edge = abs(uv * 2.0 - 1.0);\n"
    "    vec2 q = max(edge - vec2(0.955), vec2(0.0));\n"
    "    bezel = 1.0 - smoothstep(0.032, 0.048, length(q));\n"
    "  }\n"
    "  float convPx = (tier >= 0.5 && fam < 1.5) ? (u_p2.x * 2.8) : 0.0;\n"
    "  vec3 col;\n"
    "  if (convPx > 0.05) {\n"
    "    vec2 off = vec2(convPx / u_res.x, 0.0);\n"
    "    col.r = texture2D(u_scene, clamp(uv + off, 0.0, 1.0)).r;\n"
    "    col.g = texture2D(u_scene, uv).g;\n"
    "    col.b = texture2D(u_scene, clamp(uv - off, 0.0, 1.0)).b;\n"
    "  } else {\n"
    "    col = texture2D(u_scene, uv).rgb;\n"
    "  }\n"
    "  vec3 hal = vec3(0.0);\n"
    "  if (u_p2.y > 0.01 && tier >= 0.5) {\n"
    "    if (tier >= 1.5) {\n"
    "      hal = texture2D(u_bloom, uv).rgb;\n"
    "    } else {\n"
    "      vec2 px = vec2(2.2) / u_res;\n"
    "      vec3 b = (texture2D(u_scene, uv + vec2(px.x, 0.0)).rgb +\n"
    "                texture2D(u_scene, uv - vec2(px.x, 0.0)).rgb +\n"
    "                texture2D(u_scene, uv + vec2(0.0, px.y)).rgb +\n"
    "                texture2D(u_scene, uv - vec2(0.0, px.y)).rgb) * 0.25;\n"
    "      hal = max(b - vec3(0.28), vec3(0.0)) * 1.1;\n"
    "    }\n"
    "  }\n"
    "  vec2 p = uv * u_res;\n"
    "  float scan = u_p1.x;\n"
    "  float maskStr = u_p1.y;\n"
    "  float pitch = max(1.5, u_p1.z);\n"
    "  float vig = u_p2.z;\n"
    "  float tintAmt = u_p2.w;\n"
    "  if (isMono > 0.5) {\n"
    "    float lum = dot(col, vec3(0.299, 0.587, 0.114));\n"
    "    vec3 mapped = mix(u_bgtint, u_tint, pow(clamp(lum, 0.0, 1.0), fam > 3.5 ? 1.15 : 0.92));\n"
    "    col = mix(col, mapped, tintAmt);\n"
    "    float hlum = dot(hal, vec3(0.299, 0.587, 0.114));\n"
    "    hal = mix(hal, u_tint * hlum, tintAmt);\n"
    "  } else {\n"
    "    col *= mix(vec3(1.0), u_tint, tintAmt);\n"
    "  }\n"
    "  if (fam < 1.5) {\n"
    "    float sl = sin(p.y * 3.14159265 / max(1.0, pitch * 0.55));\n"
    "    float lb = mix(0.65, 1.0, dot(col, vec3(0.299, 0.587, 0.114)));\n"
    "    col *= 1.0 - scan * (0.5 - 0.5 * sl) * (1.0 - 0.35 * lb);\n"
    "    vec3 m = vec3(1.0);\n"
    "    if (mtype < 1.5) {\n"
    "      float sx = mod(floor(p.x / max(1.0, pitch * 0.34)), 3.0);\n"
    "      m = (sx < 0.5) ? vec3(1.18, 0.82, 0.82) : ((sx < 1.5) ? vec3(0.82, 1.18, 0.82) : vec3(0.82, 0.82, 1.18));\n"
    "    } else {\n"
    "      float row = floor(p.y / pitch);\n"
    "      float sx = mod(floor((p.x + mod(row, 2.0) * pitch * 0.5) / max(1.0, pitch * 0.36)), 3.0);\n"
    "      float dotY = 0.72 + 0.28 * sin((p.y / pitch) * 6.28318);\n"
    "      m = ((sx < 0.5) ? vec3(1.22, 0.78, 0.78) : ((sx < 1.5) ? vec3(0.78, 1.22, 0.78) : vec3(0.78, 0.78, 1.22))) * dotY;\n"
    "    }\n"
    "    col *= mix(vec3(1.0), m, maskStr);\n"
    "    col += hal * u_p2.y * 0.72;\n"
    "    col *= 1.0 + scan * 0.22 + maskStr * 0.08;\n"
    "  } else if (fam < 2.5) {\n"
    "    vec2 cell = fract(p / pitch);\n"
    "    float gx = smoothstep(0.0, 0.14, cell.x) * (1.0 - smoothstep(0.86, 1.0, cell.x));\n"
    "    float gy = smoothstep(0.0, 0.14, cell.y) * (1.0 - smoothstep(0.86, 1.0, cell.y));\n"
    "    float grid = mix(1.0, gx * gy, maskStr * 0.85);\n"
    "    if (isMono > 0.5) {\n"
    "      vec3 sh = texture2D(u_scene, clamp(uv - vec2(1.5, 1.5) / u_res, 0.0, 1.0)).rgb;\n"
    "      float darkSh = 1.0 - dot(sh, vec3(0.299, 0.587, 0.114));\n"
    "      col -= vec3(darkSh * 0.085 * maskStr);\n"
    "    }\n"
    "    float sl = 1.0 - scan * 0.28 * (0.5 - 0.5 * sin(p.y * 3.14159 / max(1.0, pitch * 0.5)));\n"
    "    col *= mix(0.72, 1.06, grid) * sl;\n"
    "    if (tier >= 0.5) {\n"
    "      float angleSheen = (1.0 - length(uv - vec2(0.38, 0.30))) * 0.07;\n"
    "      col += u_tint * angleSheen * tintAmt + hal * u_p2.y * 0.22;\n"
    "    }\n"
    "  } else if (fam < 3.5) {\n"
    "    vec2 cell = fract(p / pitch) - 0.5;\n"
    "    float dotMask = 1.0 - smoothstep(0.28, 0.48, length(cell));\n"
    "    float grid = mix(1.0, dotMask, maskStr);\n"
    "    float sl = 1.0 - scan * 0.25 * (0.5 - 0.5 * sin(p.y * 3.14159 / max(1.0, pitch * 0.5)));\n"
    "    col = col * (grid * 1.28) * sl + hal * u_p2.y * 0.95;\n"
    "  } else {\n"
    "    vec2 gp = mod(floor(p / max(1.0, pitch * 0.5)), 64.0);\n"
    "    float cap = (fract(sin(dot(gp, vec2(12.9898, 78.233))) * 437.5453) - 0.5) * 0.085 * maskStr;\n"
    "    vec2 fp = mod(floor(vec2(p.x * 0.33, p.y)), 64.0);\n"
    "    float fib = (fract(sin(dot(fp, vec2(39.346, 11.135))) * 234.631) - 0.5) * 0.04 * maskStr;\n"
    "    col += vec3(cap + fib);\n"
    "  }\n"
    "  vec2 vc = uv * 2.0 - 1.0;\n"
    "  col *= clamp(1.0 - vig * 0.52 * dot(vc, vc), 0.2, 1.0) * bezel;\n"
    "  gl_FragColor = vec4(clamp(col, 0.0, 1.0), 1.0);\n"
    "}\n";

static const char *k_disp_temporal_frag_es100 =
    "#version 100\n"
    "precision highp float;\n"
    "varying vec2 v_uv;\n"
    "uniform sampler2D u_cur;\n"
    "uniform sampler2D u_prev;\n"
    "uniform float u_persist;\n"
    "uniform float u_is_lcd;\n"
    "void main() {\n"
    "  vec3 cur = texture2D(u_cur, v_uv).rgb;\n"
    "  vec3 prev = texture2D(u_prev, v_uv).rgb;\n"
    "  vec3 outc = (u_is_lcd > 0.5) ? mix(cur, prev, u_persist * 0.92)\n"
    "                               : max(cur, prev * (u_persist * 0.95));\n"
    "  gl_FragColor = vec4(outc, 1.0);\n"
    "}\n";

static const char *k_disp_blur_frag_es100 =
    "#version 100\n"
    "precision highp float;\n"
    "varying vec2 v_uv;\n"
    "uniform sampler2D u_tex;\n"
    "uniform vec2 u_dir;\n"
    "uniform float u_thresh;\n"
    "void main() {\n"
    "  vec3 sum = vec3(0.0);\n"
    "  vec3 c0 = texture2D(u_tex, v_uv).rgb;\n"
    "  if (u_thresh > 0.0) c0 = max(c0 - vec3(u_thresh), vec3(0.0)) / max(0.05, 1.0 - u_thresh);\n"
    "  sum += c0 * 0.227027;\n"
    "  for (int i = 1; i < 5; i++) {\n"
    "    float fi = float(i);\n"
    "    float wt = (i == 1) ? 0.1945946 : ((i == 2) ? 0.1216216 : ((i == 3) ? 0.054054 : 0.016216));\n"
    "    vec2 off = u_dir * fi * 1.8;\n"
    "    vec3 ca = texture2D(u_tex, v_uv + off).rgb;\n"
    "    vec3 cb = texture2D(u_tex, v_uv - off).rgb;\n"
    "    if (u_thresh > 0.0) {\n"
    "      ca = max(ca - vec3(u_thresh), vec3(0.0)) / max(0.05, 1.0 - u_thresh);\n"
    "      cb = max(cb - vec3(u_thresh), vec3(0.0)) / max(0.05, 1.0 - u_thresh);\n"
    "    }\n"
    "    sum += (ca + cb) * wt;\n"
    "  }\n"
    "  gl_FragColor = vec4(sum, 1.0);\n"
    "}\n";

static bool create_pp_fbo_tex(uint32_t w, uint32_t h, GLuint *out_fbo, GLuint *out_tex) {
    GLuint tex = 0, fbo = 0;
    glGenTextures(1, &tex);
    glBindTexture(GL_TEXTURE_2D, tex);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
    glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, (GLsizei)w, (GLsizei)h, 0, GL_RGBA, GL_UNSIGNED_BYTE, NULL);
    glGenFramebuffers(1, &fbo);
    glBindFramebuffer(GL_FRAMEBUFFER, fbo);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, tex, 0);
    GLenum st = glCheckFramebufferStatus(GL_FRAMEBUFFER);
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
    glBindTexture(GL_TEXTURE_2D, 0);
    if (st != GL_FRAMEBUFFER_COMPLETE) {
        glDeleteFramebuffers(1, &fbo);
        glDeleteTextures(1, &tex);
        return false;
    }
    *out_fbo = fbo;
    *out_tex = tex;
    return true;
}

static bool kms_gl_ensure_disp_programs(hal_ctx_t *ctx) {
    if (!ctx->disp_progs_tried) {
        ctx->disp_progs_tried = true;
        char err[512];
        err[0] = '\0';
        ctx->prog_disp_light = link_gl_program(k_disp_vert_es100, k_disp_light_frag_es100, false, err, sizeof(err));
        if (!ctx->prog_disp_light) {
            fprintf(stderr, "[hal_kms] display light shader link failed: %s\n", err);
        }
        err[0] = '\0';
        ctx->prog_disp_full = link_gl_program(k_disp_vert_es100, k_disp_full_frag_es100, false, err, sizeof(err));
        if (!ctx->prog_disp_full) {
            fprintf(stderr, "[hal_kms] display full shader link failed (using light fallback): %s\n", err);
        }
        err[0] = '\0';
        ctx->prog_disp_temporal = link_gl_program(k_disp_vert_es100, k_disp_temporal_frag_es100, false, err, sizeof(err));
        err[0] = '\0';
        ctx->prog_disp_blur = link_gl_program(k_disp_vert_es100, k_disp_blur_frag_es100, false, err, sizeof(err));
    }
    return (ctx->prog_disp_light != 0 || ctx->prog_disp_full != 0);
}

static bool kms_gl_ensure_output_pp(hal_ctx_t *ctx, struct kms_output *out, uint32_t pw, uint32_t ph, bool want_ultra) {
    if (out->pp_w != pw || out->pp_h != ph) {
        kms_gl_destroy_output_postprocess(ctx, out);
    }
    if (!out->pp_scene_fbo) {
        if (!create_pp_fbo_tex(pw, ph, &out->pp_scene_fbo, &out->pp_scene_tex)) return false;
        out->pp_w = pw;
        out->pp_h = ph;
    }
    if (want_ultra && !out->pp_temp_fbo[0]) {
        uint32_t bw = (pw > 1u) ? (pw >> 1) : 1u;
        uint32_t bh = (ph > 1u) ? (ph >> 1) : 1u;
        bool ok = create_pp_fbo_tex(pw, ph, &out->pp_temp_fbo[0], &out->pp_temp_tex[0]) &&
                  create_pp_fbo_tex(pw, ph, &out->pp_temp_fbo[1], &out->pp_temp_tex[1]) &&
                  create_pp_fbo_tex(bw, bh, &out->pp_bloom_fbo[0], &out->pp_bloom_tex[0]) &&
                  create_pp_fbo_tex(bw, bh, &out->pp_bloom_fbo[1], &out->pp_bloom_tex[1]);
        if (!ok) {
            for (int b = 0; b < 2; b++) {
                if (out->pp_temp_fbo[b])  { glDeleteFramebuffers(1, &out->pp_temp_fbo[b]);  out->pp_temp_fbo[b] = 0; }
                if (out->pp_temp_tex[b])  { glDeleteTextures(1, &out->pp_temp_tex[b]);      out->pp_temp_tex[b] = 0; }
                if (out->pp_bloom_fbo[b]) { glDeleteFramebuffers(1, &out->pp_bloom_fbo[b]); out->pp_bloom_fbo[b] = 0; }
                if (out->pp_bloom_tex[b]) { glDeleteTextures(1, &out->pp_bloom_tex[b]);     out->pp_bloom_tex[b] = 0; }
            }
        }
        out->pp_temp_idx = 0;
        out->pp_temp_valid = false;
    }
    return true;
}

static void kms_gl_apply_display_postprocess(hal_ctx_t *ctx, struct kms_output *out,
                                             const hal_display_filter_cfg_t *cfg,
                                             GLuint final_fbo) {
    uint32_t pw = out->width;
    uint32_t ph = out->height;
    int gles = atomic_load_explicit(&ctx->gles_version, memory_order_acquire);
    uint32_t eff_tier = cfg->quality;
    if (eff_tier >= 2u && (gles < 3 || !ctx->prog_disp_temporal || !ctx->prog_disp_blur || !out->pp_temp_fbo[0])) {
        eff_tier = 1u;
    }
    if (eff_tier >= 1u && !ctx->prog_disp_full) {
        eff_tier = 0u;
    }

    glDisable(GL_BLEND);
    glDisable(GL_SCISSOR_TEST);
    glDisable(GL_DEPTH_TEST);
    glDisable(GL_CULL_FACE);

    glBindBuffer(GL_ARRAY_BUFFER, ctx->unit_quad_vbo);
    glEnableVertexAttribArray(0);
    glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 8, (const void *)0);

    GLuint active_tex = out->pp_scene_tex;

    /* Ultra Pass 1: Temporal persistence / LCD ghosting ping-pong FBO */
    if (eff_tier >= 2u && cfg->persistence > 0.01f && out->pp_temp_fbo[0] && out->pp_temp_fbo[1]) {
        uint8_t dst_i = out->pp_temp_idx & 1u;
        uint8_t prev_i = 1u - dst_i;
        glBindFramebuffer(GL_FRAMEBUFFER, out->pp_temp_fbo[dst_i]);
        glViewport(0, 0, (GLsizei)pw, (GLsizei)ph);
        glUseProgram(ctx->prog_disp_temporal);
        glActiveTexture(GL_TEXTURE0);
        glBindTexture(GL_TEXTURE_2D, out->pp_scene_tex);
        glUniform1i(glGetUniformLocation(ctx->prog_disp_temporal, "u_cur"), 0);
        glActiveTexture(GL_TEXTURE1);
        glBindTexture(GL_TEXTURE_2D, out->pp_temp_valid ? out->pp_temp_tex[prev_i] : out->pp_scene_tex);
        glUniform1i(glGetUniformLocation(ctx->prog_disp_temporal, "u_prev"), 1);
        glUniform1f(glGetUniformLocation(ctx->prog_disp_temporal, "u_persist"),
                    out->pp_temp_valid ? cfg->persistence : 0.0f);
        glUniform1f(glGetUniformLocation(ctx->prog_disp_temporal, "u_is_lcd"),
                    (cfg->family == 2u || cfg->family == 4u) ? 1.0f : 0.0f);
        glDrawArrays(GL_TRIANGLES, 0, 6);
        active_tex = out->pp_temp_tex[dst_i];
        out->pp_temp_idx = prev_i;
        out->pp_temp_valid = true;
    } else {
        out->pp_temp_valid = false;
    }

    /* Ultra Pass 2: Half-res separable 2-pass Gaussian halation / bloom */
    GLuint bloom_tex = active_tex;
    if (eff_tier >= 2u && cfg->bloom > 0.01f && out->pp_bloom_fbo[0] && out->pp_bloom_fbo[1]) {
        uint32_t bw = (pw > 1u) ? (pw >> 1) : 1u;
        uint32_t bh = (ph > 1u) ? (ph >> 1) : 1u;
        glUseProgram(ctx->prog_disp_blur);
        glViewport(0, 0, (GLsizei)bw, (GLsizei)bh);
        glBindFramebuffer(GL_FRAMEBUFFER, out->pp_bloom_fbo[0]);
        glActiveTexture(GL_TEXTURE0);
        glBindTexture(GL_TEXTURE_2D, active_tex);
        glUniform1i(glGetUniformLocation(ctx->prog_disp_blur, "u_tex"), 0);
        glUniform2f(glGetUniformLocation(ctx->prog_disp_blur, "u_dir"), 1.0f / (float)bw, 0.0f);
        glUniform1f(glGetUniformLocation(ctx->prog_disp_blur, "u_thresh"), 0.22f);
        glDrawArrays(GL_TRIANGLES, 0, 6);

        glBindFramebuffer(GL_FRAMEBUFFER, out->pp_bloom_fbo[1]);
        glActiveTexture(GL_TEXTURE0);
        glBindTexture(GL_TEXTURE_2D, out->pp_bloom_tex[0]);
        glUniform2f(glGetUniformLocation(ctx->prog_disp_blur, "u_dir"), 0.0f, 1.0f / (float)bh);
        glUniform1f(glGetUniformLocation(ctx->prog_disp_blur, "u_thresh"), 0.0f);
        glDrawArrays(GL_TRIANGLES, 0, 6);
        bloom_tex = out->pp_bloom_tex[1];
    }

    /* Final Composite Pass into scanout / headless FBO */
    GLuint prog = (eff_tier == 0u && ctx->prog_disp_light) ? ctx->prog_disp_light : ctx->prog_disp_full;
    glBindFramebuffer(GL_FRAMEBUFFER, final_fbo);
    glViewport(0, 0, (GLsizei)pw, (GLsizei)ph);
    glUseProgram(prog);
    glActiveTexture(GL_TEXTURE0);
    glBindTexture(GL_TEXTURE_2D, active_tex);
    glUniform1i(glGetUniformLocation(prog, "u_scene"), 0);
    if (prog == ctx->prog_disp_full) {
        glActiveTexture(GL_TEXTURE1);
        glBindTexture(GL_TEXTURE_2D, bloom_tex);
        glUniform1i(glGetUniformLocation(prog, "u_bloom"), 1);
    }
    glUniform2f(glGetUniformLocation(prog, "u_res"), (float)pw, (float)ph);
    glUniform4f(glGetUniformLocation(prog, "u_mode"),
                (float)cfg->family, (float)cfg->mask_type, (float)eff_tier, (float)cfg->mono);
    glUniform4f(glGetUniformLocation(prog, "u_p1"),
                cfg->scanline, cfg->mask, cfg->pitch, cfg->curvature);
    glUniform4f(glGetUniformLocation(prog, "u_p2"),
                cfg->convergence, cfg->bloom, cfg->vignette, cfg->tint_amt);
    glUniform3fv(glGetUniformLocation(prog, "u_tint"), 1, cfg->tint_rgb);
    glUniform3fv(glGetUniformLocation(prog, "u_bgtint"), 1, cfg->bg_rgb);
    glUniform1f(glGetUniformLocation(prog, "u_split"), cfg->ab_split);
    glDrawArrays(GL_TRIANGLES, 0, 6);

    glActiveTexture(GL_TEXTURE0);
    glDisableVertexAttribArray(0);
    glBindBuffer(GL_ARRAY_BUFFER, 0);
}

void kms_gl_render_output(hal_ctx_t *ctx, struct kms_output *out, const hal_frame_buffer_t *fb) {
    if (!out || !out->in_use || !out->enabled) return;
    if (!ctx->cfg.headless_p && out->egl_surf != EGL_NO_SURFACE) {
        if (!eglMakeCurrent(ctx->egl_dpy, out->egl_surf, out->egl_surf, ctx->egl_ctx)) {
            return;
        }
    } else if (ctx->cfg.headless_p) {
        eglMakeCurrent(ctx->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, ctx->egl_ctx);
    }

    if (!kms_gl_ensure_programs(ctx)) return;
    kms_gl_sync_textures(ctx);
    kms_gl_sync_foreign_surfaces(ctx);

    const hal_display_filter_cfg_t *dcfg = kms_output_filter(ctx, out);

    GLuint final_fbo = ctx->cfg.headless_p ? out->headless_fbo : 0u;
    uint32_t pw = out->width;
    uint32_t ph = out->height;
    bool use_pp = false;
    if (dcfg->family > 0u && pw > 0u && ph > 0u) {
        bool want_ultra = (dcfg->quality >= 2u &&
                           atomic_load_explicit(&ctx->gles_version, memory_order_acquire) >= 3);
        if (kms_gl_ensure_disp_programs(ctx) &&
            kms_gl_ensure_output_pp(ctx, out, pw, ph, want_ultra)) {
            use_pp = true;
        }
    } else if (out->pp_scene_fbo) {
        /* Release bypassed heads' private buffers on the GL thread. */
        kms_gl_destroy_output_postprocess(ctx, out);
    }

    glBindFramebuffer(GL_FRAMEBUFFER, use_pp ? out->pp_scene_fbo : final_fbo);
    float ox = (float)out->x;
    float oy = (float)out->y;
    uint32_t lw_u = 0, lh_u = 0;
    kms_output_logical_size(out, &lw_u, &lh_u);
    float log_w = (float)lw_u;
    float log_h = (float)lh_u;
    float xform_f = (float)(out->transform & 3u);

    glViewport(0, 0, (GLsizei)pw, (GLsizei)ph);
    glDisable(GL_DEPTH_TEST);
    glDisable(GL_CULL_FACE);
    glDisable(GL_SCISSOR_TEST);
    glEnable(GL_BLEND);
    glBlendFunc(GL_ONE, GL_ONE_MINUS_SRC_ALPHA);

    glClearColor(0.05f, 0.06f, 0.08f, 1.0f);
    glClear(GL_COLOR_BUFFER_BIT);

    if (!fb) return;

    struct { int x, y, w, h; } clip_stack[KMS_MAX_CLIP_STACK];
    uint32_t clip_depth = 0;

    glBindBuffer(GL_ARRAY_BUFFER, ctx->unit_quad_vbo);
    glEnableVertexAttribArray(0);
    glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 8, (const void *)0);

    uint32_t count = fb->op_count <= HAL_MAX_DRAW_OPS ? fb->op_count : HAL_MAX_DRAW_OPS;
    for (uint32_t i = 0; i < count; i++) {
        const hal_draw_op_t *op = &fb->ops[i];
        switch (op->kind) {
        case HAL_OP_CLEAR: {
            float c[4];
            rgba_u32_to_f4(op->color_rgba, c);
            glClearColor(c[0], c[1], c[2], 1.0f);
            glClear(GL_COLOR_BUFFER_BIT);
            break;
        }
        case HAL_OP_PUSH_CLIP: {
            if (clip_depth < KMS_MAX_CLIP_STACK) {
                int ix = 0, iy = 0, iw = 0, ih = 0;
                logical_rect_to_gl_scissor(out, log_w, log_h,
                                           op->x - ox, op->y - oy, op->w, op->h,
                                           &ix, &iy, &iw, &ih);
                clip_stack[clip_depth].x = ix;
                clip_stack[clip_depth].y = iy;
                clip_stack[clip_depth].w = iw;
                clip_stack[clip_depth].h = ih;
                clip_depth++;
                glEnable(GL_SCISSOR_TEST);
                glScissor(ix, iy, iw, ih);
            }
            break;
        }
        case HAL_OP_POP_CLIP: {
            if (clip_depth > 0) clip_depth--;
            if (clip_depth > 0) {
                glEnable(GL_SCISSOR_TEST);
                glScissor(clip_stack[clip_depth - 1].x, clip_stack[clip_depth - 1].y,
                          clip_stack[clip_depth - 1].w, clip_stack[clip_depth - 1].h);
            } else {
                glDisable(GL_SCISSOR_TEST);
            }
            break;
        }
        case HAL_OP_RECT: {
            float lx = op->x - ox;
            float ly = op->y - oy;
            if (lx + op->w <= 0.0f || ly + op->h <= 0.0f || lx >= log_w || ly >= log_h) break;
            float fill[4], border[4];
            rgba_u32_to_f4(op->color_rgba, fill);
            rgba_u32_to_f4(op->border_rgba, border);
            glUseProgram(ctx->prog_rect);
            glUniform2f(ctx->rect_u_res, log_w, log_h);
            glUniform4f(ctx->rect_u_rect, lx, ly, op->w, op->h);
            glUniform4fv(ctx->rect_u_fill, 1, fill);
            glUniform4fv(ctx->rect_u_border, 1, border);
            glUniform1f(ctx->rect_u_bw, op->u0);
            if (ctx->rect_u_xform >= 0) glUniform1f(ctx->rect_u_xform, xform_f);
            glDrawArrays(GL_TRIANGLES, 0, 6);
            break;
        }
        case HAL_OP_TEXTURED_QUAD: {
            float lx = op->x - ox;
            float ly = op->y - oy;
            if (lx + op->w <= 0.0f || ly + op->h <= 0.0f || lx >= log_w || ly >= log_h) break;
            uint32_t tidx = kms_handle_index(op->handle);
            GLuint gl_tex = 0;
            bool bgra = false;
            bool flip_v = false;
            pthread_mutex_lock(&ctx->tex_lock);
            if (tidx < KMS_MAX_TEXTURES) {
                struct kms_texture_slot *ts = &ctx->textures[tidx];
                if (ts->in_use && !ts->pending_destroy &&
                    ts->gen == kms_handle_gen(op->handle) && ts->gl_tex) {
                    gl_tex = ts->gl_tex;
                    bgra = ts->is_bgra_premul && !ts->is_gpu_target;
                    /* GPU FBO textures have GL origin at bottom-left, while CPU uploads are top-down */
                    flip_v = ts->is_gpu_target;
                }
            }
            pthread_mutex_unlock(&ctx->tex_lock);
            if (!gl_tex) break;

            float u0 = op->u0, v0 = op->v0, u1 = op->u1, v1 = op->v1;
            if (u1 <= u0 && v1 <= v0) { u0 = 0.0f; v0 = 0.0f; u1 = 1.0f; v1 = 1.0f; }
            if (flip_v) {
                float tv0 = v0, tv1 = v1;
                v0 = tv0; v1 = tv1;
            }
            glUseProgram(ctx->prog_quad);
            glUniform2f(ctx->quad_u_res, log_w, log_h);
            glUniform4f(ctx->quad_u_rect, lx, ly, op->w, op->h);
            glUniform4f(ctx->quad_u_uv, u0, v0, u1, v1);
            glUniform1f(ctx->quad_u_bgra, bgra ? 1.0f : 0.0f);
            if (ctx->quad_u_xform >= 0) glUniform1f(ctx->quad_u_xform, xform_f);
            glActiveTexture(GL_TEXTURE0);
            glBindTexture(GL_TEXTURE_2D, gl_tex);
            glUniform1i(ctx->quad_u_tex, 0);
            glDrawArrays(GL_TRIANGLES, 0, 6);
            break;
        }
        case HAL_OP_FOREIGN_SURFACE: {
            float lx = op->x - ox;
            float ly = op->y - oy;
            if (!ctx->foreign_surfaces) break;
            uint32_t fidx = kms_handle_index(op->handle);
            GLuint gl_tex = 0;
            float bgra_mode = 0.0f;
            float draw_w = op->w;
            float draw_h = op->h;
            pthread_mutex_lock(&ctx->foreign_lock);
            if (fidx < KMS_MAX_FOREIGN_SURFACES) {
                struct kms_foreign_surface *fs = &ctx->foreign_surfaces[fidx];
                if (fs->in_use && !fs->pending_destroy &&
                    fs->gen == kms_handle_gen(op->handle)) {
                    /* Always use the exact logical dimensions reported by the bridge so
                     * HiDPI/fractional-scale surfaces and small dialogs match Wayland's
                     * logical input coordinates 1:1 on every monitor. */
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
                    if (fs->has_buffer && fs->gl_tex) {
                        gl_tex = fs->gl_tex;
                        draw_w = logical_w;
                        draw_h = logical_h;
                        if (!fs->buffer_is_dmabuf) {
                            bgra_mode = fs->buffer_opaque ? 2.0f : 1.0f;
                        }
                    }
                }
            }
            pthread_mutex_unlock(&ctx->foreign_lock);
            if (!gl_tex) break;
            if (lx + draw_w <= 0.0f || ly + draw_h <= 0.0f || lx >= log_w || ly >= log_h) break;

            glUseProgram(ctx->prog_quad);
            glUniform2f(ctx->quad_u_res, log_w, log_h);
            glUniform4f(ctx->quad_u_rect, lx, ly, draw_w, draw_h);
            glUniform4f(ctx->quad_u_uv, 0.0f, 0.0f, 1.0f, 1.0f);
            glUniform1f(ctx->quad_u_bgra, bgra_mode);
            if (ctx->quad_u_xform >= 0) glUniform1f(ctx->quad_u_xform, xform_f);
            glActiveTexture(GL_TEXTURE0);
            glBindTexture(GL_TEXTURE_2D, gl_tex);
            glUniform1i(ctx->quad_u_tex, 0);
            glDrawArrays(GL_TRIANGLES, 0, 6);
            break;
        }
        default:
            break;
        }
    }

    glDisable(GL_SCISSOR_TEST);

    /* Composite Wayland xdg_popup & XWayland override_redirect popups above all windows
     * (unless Lisp suppressed popups via HAL_HIDE_POPUPS, e.g. for an active shell overlay). */
    pthread_mutex_lock(&ctx->input_lock);
    uint32_t grab_flags = ctx->input_grab;
    pthread_mutex_unlock(&ctx->input_lock);
    if (ctx->foreign_surfaces && !(grab_flags & HAL_HIDE_POPUPS)) {
        struct popup_draw {
            GLuint tex;
            float lx, ly, w, h;
            float bgra_mode;
        } draws[32];
        uint32_t ndraws = 0;

        pthread_mutex_lock(&ctx->foreign_lock);
        for (uint32_t i = 0; i < KMS_MAX_FOREIGN_SURFACES && ndraws < 32u; i++) {
            struct kms_foreign_surface *fs = &ctx->foreign_surfaces[i];
            if (!fs->in_use || fs->pending_destroy || !fs->is_popup) continue;
            if (!fs->has_buffer || !fs->gl_tex) continue;

            float abs_x = (float)fs->popup_rel_x;
            float abs_y = (float)fs->popup_rel_y;
            bool visible = (fs->parent_bridge_id == 0u);
            if (fs->parent_bridge_id != 0u) {
                for (uint32_t j = 0; j < KMS_MAX_FOREIGN_SURFACES; j++) {
                    struct kms_foreign_surface *p = &ctx->foreign_surfaces[j];
                    if (p->in_use && !p->pending_destroy &&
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

            float lx = abs_x - ox;
            float ly = abs_y - oy;
            if (lx + draw_w <= 0.0f || ly + draw_h <= 0.0f || lx >= log_w || ly >= log_h) continue;

            draws[ndraws].tex = fs->gl_tex;
            draws[ndraws].lx = lx;
            draws[ndraws].ly = ly;
            draws[ndraws].w = draw_w;
            draws[ndraws].h = draw_h;
            draws[ndraws].bgra_mode = fs->buffer_is_dmabuf ? 0.0f : (fs->buffer_opaque ? 2.0f : 1.0f);
            ndraws++;
        }
        pthread_mutex_unlock(&ctx->foreign_lock);

        for (uint32_t d = 0; d < ndraws; d++) {
            glUseProgram(ctx->prog_quad);
            glUniform2f(ctx->quad_u_res, log_w, log_h);
            glUniform4f(ctx->quad_u_rect, draws[d].lx, draws[d].ly, draws[d].w, draws[d].h);
            glUniform4f(ctx->quad_u_uv, 0.0f, 0.0f, 1.0f, 1.0f);
            glUniform1f(ctx->quad_u_bgra, draws[d].bgra_mode);
            if (ctx->quad_u_xform >= 0) glUniform1f(ctx->quad_u_xform, xform_f);
            glActiveTexture(GL_TEXTURE0);
            glBindTexture(GL_TEXTURE_2D, draws[d].tex);
            glUniform1i(ctx->quad_u_tex, 0);
            glDrawArrays(GL_TRIANGLES, 0, 6);
        }
    }

    /* GLES software cursor fallback: automatically engaged on rotated outputs,
     * ARM/embedded DRM drivers without a 64x64 ARGB cursor plane, or when
     * GENERIX_KMS_SW_CURSOR=1 is set. Composited above all windows & popups! */
    if (out->use_sw_cursor || ctx->sw_cursor_forced) {
        uint32_t want_shape = atomic_load_explicit(&ctx->pending_cursor_shape, memory_order_acquire);
        if (want_shape != HAL_CURSOR_HIDDEN) {
            pthread_mutex_lock(&ctx->input_lock);
            float px = ctx->pointer_x;
            float py = ctx->pointer_y;
            pthread_mutex_unlock(&ctx->input_lock);

            float sc = (out->scale > 0.1f) ? out->scale : 1.0f;
            float bmp_s = (sc >= 2.5f) ? 3.0f : ((sc >= 1.4f) ? 2.0f : 1.0f);
            float hs_x = 0.0f, hs_y = 0.0f;
            if (want_shape == HAL_CURSOR_TEXT) { hs_x = 8.0f; hs_y = 10.0f; }
            else if (want_shape == HAL_CURSOR_PROBE || want_shape == HAL_CURSOR_RESIZE) {
                hs_x = 10.0f; hs_y = 10.0f;
            }
            float cw = 64.0f / bmp_s;
            float ch = 64.0f / bmp_s;
            float lx = (px - ox) - hs_x;
            float ly = (py - oy) - hs_y;

            if (lx + cw > 0.0f && ly + ch > 0.0f && lx < log_w && ly < log_h) {
                if (!ctx->sw_cursor_tex || ctx->sw_cursor_shape != want_shape ||
                    fabsf(ctx->sw_cursor_scale - bmp_s) > 0.05f) {
                    uint32_t cpx[64 * 64];
                    kms_cursor_paint_pixels(cpx, want_shape, bmp_s);
                    if (!ctx->sw_cursor_tex) {
                        glGenTextures(1, &ctx->sw_cursor_tex);
                    }
                    glBindTexture(GL_TEXTURE_2D, ctx->sw_cursor_tex);
                    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
                    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
                    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
                    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
                    glPixelStorei(GL_UNPACK_ALIGNMENT, 4);
                    glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, 64, 64, 0,
                                 GL_RGBA, GL_UNSIGNED_BYTE, cpx);
                    ctx->sw_cursor_shape = want_shape;
                    ctx->sw_cursor_scale = bmp_s;
                }
                glUseProgram(ctx->prog_quad);
                glUniform2f(ctx->quad_u_res, log_w, log_h);
                glUniform4f(ctx->quad_u_rect, lx, ly, cw, ch);
                glUniform4f(ctx->quad_u_uv, 0.0f, 0.0f, 1.0f, 1.0f);
                glUniform1f(ctx->quad_u_bgra, 1.0f); /* ARGB8888 LE -> BGRA */
                if (ctx->quad_u_xform >= 0) glUniform1f(ctx->quad_u_xform, xform_f);
                glActiveTexture(GL_TEXTURE0);
                glBindTexture(GL_TEXTURE_2D, ctx->sw_cursor_tex);
                glUniform1i(ctx->quad_u_tex, 0);
                glDrawArrays(GL_TRIANGLES, 0, 6);
            }
        }
    }

    glDisableVertexAttribArray(0);
    glBindBuffer(GL_ARRAY_BUFFER, 0);
    if (use_pp) {
        kms_gl_apply_display_postprocess(ctx, out, dcfg, final_fbo);
    }
    glFlush();
}

/* --------------------------------------------------------------------------
 * Tier 0 Shader & Shared-Context GPU-UI Request Handlers (on Render Thread)
 * -------------------------------------------------------------------------- */

static void exec_shader_create(hal_ctx_t *ctx, struct kms_gl_req *req, bool is_pipeline) {
    if (!kms_gl_ensure_programs(ctx)) {
        write_err(req->err_buf, req->err_cap, "GLES context not initialized");
        return;
    }
    const char *vsrc = req->vert_glsl;
    if (!is_pipeline) {
        bool es3 = (req->frag_glsl && strstr(req->frag_glsl, "#version 300 es") != NULL);
        vsrc = es3 ? k_fs_vert_es300 : k_fs_vert_es100;
    }
    GLuint prog = link_gl_program(vsrc, req->frag_glsl, is_pipeline, req->err_buf, req->err_cap);
    if (!prog) return;

    for (uint32_t i = 0; i < KMS_MAX_SHADERS; i++) {
        if (!ctx->shaders[i].in_use) {
            struct kms_shader_slot *ss = &ctx->shaders[i];
            memset(ss, 0, sizeof(*ss));
            ss->in_use = true;
            ss->is_ui_pipeline = is_pipeline;
            ss->gen = ++ctx->shader_gen;
            if (ss->gen == 0) ss->gen = ++ctx->shader_gen;
            ss->handle = kms_make_handle(ss->gen, i);
            ss->program = prog;
            ss->u_resolution = glGetUniformLocation(prog, "u_resolution");
            ss->u_time = glGetUniformLocation(prog, "u_time");
            ss->u_scale = glGetUniformLocation(prog, "u_scale");
            ss->u_ui_env = glGetUniformLocation(prog, "u_ui_env");
            ss->u_ui_ptr = glGetUniformLocation(prog, "u_ui_ptr");
            ss->u_atlas = glGetUniformLocation(prog, "u_atlas");
            req->out_handle = ss->handle;
            req->out_rc = 0;
            return;
        }
    }
    glDeleteProgram(prog);
    write_err(req->err_buf, req->err_cap, "Shader slot table full");
}

static void exec_shader_destroy(hal_ctx_t *ctx, struct kms_gl_req *req) {
    uint32_t idx = kms_handle_index(req->shader_id);
    if (idx < KMS_MAX_SHADERS) {
        struct kms_shader_slot *ss = &ctx->shaders[idx];
        if (ss->in_use && ss->gen == kms_handle_gen(req->shader_id)) {
            if (ss->program) glDeleteProgram(ss->program);
            memset(ss, 0, sizeof(*ss));
        }
    }
    req->out_rc = 0;
}

static void exec_target_create(hal_ctx_t *ctx, struct kms_gl_req *req) {
    if (!kms_gl_ensure_programs(ctx) || req->width == 0 || req->height == 0) return;

    GLuint tex[2] = { 0, 0 };
    GLuint fbo[2] = { 0, 0 };
    glGenTextures(2, tex);
    glGenFramebuffers(2, fbo);
    bool ok = true;
    for (int b = 0; b < 2; b++) {
        glBindTexture(GL_TEXTURE_2D, tex[b]);
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
        glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, (GLsizei)req->width, (GLsizei)req->height,
                     0, GL_RGBA, GL_UNSIGNED_BYTE, NULL);

        glBindFramebuffer(GL_FRAMEBUFFER, fbo[b]);
        glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, tex[b], 0);
        if (glCheckFramebufferStatus(GL_FRAMEBUFFER) != GL_FRAMEBUFFER_COMPLETE) {
            ok = false;
            break;
        }
        glViewport(0, 0, (GLsizei)req->width, (GLsizei)req->height);
        glDisable(GL_SCISSOR_TEST);
        glClearColor(0.0f, 0.0f, 0.0f, 0.0f);
        glClear(GL_COLOR_BUFFER_BIT);
    }
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
    glBindTexture(GL_TEXTURE_2D, 0);

    if (!ok) {
        glDeleteFramebuffers(2, fbo);
        glDeleteTextures(2, tex);
        return;
    }

    pthread_mutex_lock(&ctx->tex_lock);
    for (uint32_t i = 0; i < KMS_MAX_TEXTURES; i++) {
        struct kms_texture_slot *ts = &ctx->textures[i];
        if (!ts->in_use) {
            memset(ts, 0, sizeof(*ts));
            ts->in_use = true;
            ts->is_gpu_target = true;
            ts->dmabuf_fd = -1;
            ts->gen = ++ctx->tex_gen;
            if (ts->gen == 0) ts->gen = ++ctx->tex_gen;
            ts->handle = kms_make_handle(ts->gen, i);
            ts->width = req->width;
            ts->height = req->height;
            ts->gpu_tex[0] = tex[0];
            ts->gpu_tex[1] = tex[1];
            ts->gpu_fbo[0] = fbo[0];
            ts->gpu_fbo[1] = fbo[1];
            ts->gpu_active = 0;
            ts->gl_tex = tex[0];
            ts->gl_fbo = fbo[0];
            req->out_handle = ts->handle;
            req->out_rc = 0;
            pthread_mutex_unlock(&ctx->tex_lock);
            return;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    glDeleteFramebuffers(2, fbo);
    glDeleteTextures(2, tex);
}

static void exec_shader_render(hal_ctx_t *ctx, struct kms_gl_req *req) {
    uint32_t sidx = kms_handle_index(req->shader_id);
    uint32_t tidx = kms_handle_index(req->target_tex_id);
    if (sidx >= KMS_MAX_SHADERS || tidx >= KMS_MAX_TEXTURES) return;
    struct kms_shader_slot *ss = &ctx->shaders[sidx];
    if (!ss->in_use || ss->gen != kms_handle_gen(req->shader_id)) return;

    GLuint fbo = 0;
    uint32_t w = 0, h = 0;
    uint8_t back_idx = 0;
    bool ping_pong = false;
    pthread_mutex_lock(&ctx->tex_lock);
    struct kms_texture_slot *ts = &ctx->textures[tidx];
    if (ts->in_use && !ts->pending_destroy && ts->gen == kms_handle_gen(req->target_tex_id)) {
        if (ts->gpu_fbo[0] && ts->gpu_fbo[1]) {
            back_idx = (uint8_t)(1u - (ts->gpu_active & 1u));
            fbo = ts->gpu_fbo[back_idx];
            ping_pong = true;
        } else {
            fbo = ts->gl_fbo;
        }
        w = ts->width;
        h = ts->height;
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (!fbo || w == 0 || h == 0) return;

    glBindFramebuffer(GL_FRAMEBUFFER, fbo);
    glViewport(0, 0, (GLsizei)w, (GLsizei)h);
    glDisable(GL_SCISSOR_TEST);
    glDisable(GL_BLEND);
    glUseProgram(ss->program);
    if (ss->u_resolution >= 0) glUniform2f(ss->u_resolution, (float)w, (float)h);
    if (ss->u_time >= 0) glUniform1f(ss->u_time, req->time_sec);
    if (ss->u_scale >= 0) glUniform1f(ss->u_scale, req->scale);

    int tex_unit = 0;
    for (uint32_t i = 0; i < req->uniform_count && req->uniforms; i++) {
        const hal_shader_uniform_t *u = &req->uniforms[i];
        if (!u->name) continue;
        GLint loc = shader_uniform_loc(ss, u->name);
        if (loc < 0) continue;
        switch (u->kind) {
        case HAL_UNIFORM_FLOAT: glUniform1f(loc, u->v.f[0]); break;
        case HAL_UNIFORM_INT:
        case HAL_UNIFORM_BOOL:  glUniform1i(loc, u->v.i[0]); break;
        case HAL_UNIFORM_VEC2:  glUniform2fv(loc, 1, u->v.f); break;
        case HAL_UNIFORM_VEC3:  glUniform3fv(loc, 1, u->v.f); break;
        case HAL_UNIFORM_VEC4:  glUniform4fv(loc, 1, u->v.f); break;
        case HAL_UNIFORM_IVEC2: glUniform2iv(loc, 1, u->v.i); break;
        case HAL_UNIFORM_IVEC3: glUniform3iv(loc, 1, u->v.i); break;
        case HAL_UNIFORM_IVEC4: glUniform4iv(loc, 1, u->v.i); break;
        case HAL_UNIFORM_UINT:  if (fn_glUniform1ui) fn_glUniform1ui(loc, u->v.u[0]); break;
        case HAL_UNIFORM_UVEC2: if (fn_glUniform2uiv) fn_glUniform2uiv(loc, 1, u->v.u); break;
        case HAL_UNIFORM_UVEC3: if (fn_glUniform3uiv) fn_glUniform3uiv(loc, 1, u->v.u); break;
        case HAL_UNIFORM_UVEC4: if (fn_glUniform4uiv) fn_glUniform4uiv(loc, 1, u->v.u); break;
        case HAL_UNIFORM_TEX: {
            uint32_t ui = kms_handle_index(u->v.tex_handle);
            GLuint utex = 0;
            pthread_mutex_lock(&ctx->tex_lock);
            if (ui < KMS_MAX_TEXTURES && ctx->textures[ui].in_use &&
                ctx->textures[ui].gen == kms_handle_gen(u->v.tex_handle)) {
                utex = ctx->textures[ui].gl_tex;
            }
            pthread_mutex_unlock(&ctx->tex_lock);
            if (utex && tex_unit < 8) {
                glActiveTexture((GLenum)(GL_TEXTURE0 + tex_unit));
                glBindTexture(GL_TEXTURE_2D, utex);
                glUniform1i(loc, tex_unit);
                tex_unit++;
            }
            break;
        }
        default: break;
        }
    }

    glBindBuffer(GL_ARRAY_BUFFER, ctx->unit_quad_vbo);
    glEnableVertexAttribArray(0);
    glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 8, (const void *)0);
    glDrawArrays(GL_TRIANGLES, 0, 6);
    glDisableVertexAttribArray(0);
    glBindBuffer(GL_ARRAY_BUFFER, 0);
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
    glFlush();
    if (ping_pong) {
        pthread_mutex_lock(&ctx->tex_lock);
        struct kms_texture_slot *ts2 = &ctx->textures[tidx];
        if (ts2->in_use && !ts2->pending_destroy &&
            ts2->gen == kms_handle_gen(req->target_tex_id) &&
            ts2->is_gpu_target) {
            ts2->gpu_active = back_idx;
            ts2->gl_tex = ts2->gpu_tex[back_idx];
            ts2->gl_fbo = ts2->gpu_fbo[back_idx];
        }
        pthread_mutex_unlock(&ctx->tex_lock);
    }
    req->out_rc = 0;
}

static void exec_upload_atlas(hal_ctx_t *ctx, struct kms_gl_req *req) {
    (void)ctx;
    GLuint tex = (GLuint)req->atlas_tex;
    if (!req->atlas_pixels || req->width == 0 || req->height == 0) {
        if (tex) glDeleteTextures(1, &tex);
        req->out_u32 = 0;
        req->out_rc = 0;
        return;
    }
    if (!tex) glGenTextures(1, &tex);
    glBindTexture(GL_TEXTURE_2D, tex);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_NEAREST);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_NEAREST);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
    glPixelStorei(GL_UNPACK_ALIGNMENT, 4);
    glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA, (GLsizei)req->width, (GLsizei)req->height,
                 0, GL_RGBA, GL_UNSIGNED_BYTE, req->atlas_pixels);
    glBindTexture(GL_TEXTURE_2D, 0);
    req->out_u32 = (uint32_t)tex;
    req->out_rc = 0;
}

static void exec_draw_ui_batch(hal_ctx_t *ctx, struct kms_gl_req *req) {
    uint32_t sidx = kms_handle_index(req->shader_id);
    uint32_t tidx = kms_handle_index(req->target_tex_id);
    if (sidx >= KMS_MAX_SHADERS || tidx >= KMS_MAX_TEXTURES) return;
    struct kms_shader_slot *ss = &ctx->shaders[sidx];
    if (!ss->in_use || ss->gen != kms_handle_gen(req->shader_id)) return;

    GLuint fbo = 0;
    uint32_t width = 0, height = 0;
    uint8_t back_idx = 0;
    bool ping_pong = false;
    pthread_mutex_lock(&ctx->tex_lock);
    struct kms_texture_slot *ts = &ctx->textures[tidx];
    if (ts->in_use && !ts->pending_destroy && ts->gen == kms_handle_gen(req->target_tex_id)) {
        if (ts->gpu_fbo[0] && ts->gpu_fbo[1]) {
            back_idx = (uint8_t)(1u - (ts->gpu_active & 1u));
            fbo = ts->gpu_fbo[back_idx];
            ping_pong = true;
        } else {
            fbo = ts->gl_fbo;
        }
        width = ts->width;
        height = ts->height;
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (!fbo || width == 0 || height == 0) return;

    glBindFramebuffer(GL_FRAMEBUFFER, fbo);
    glViewport(0, 0, (GLsizei)width, (GLsizei)height);
    glDisable(GL_SCISSOR_TEST);
    glDisable(GL_DEPTH_TEST);
    glDisable(GL_CULL_FACE);

    if (req->ui_flags & HAL_UI_FLAG_CLEAR) {
        glClearColor(req->clear_rgba[0], req->clear_rgba[1],
                     req->clear_rgba[2], req->clear_rgba[3]);
        glClear(GL_COLOR_BUFFER_BIT);
    }

    if (req->ui_count > 0 && req->ui_instances) {
        glEnable(GL_BLEND);
        glBlendFuncSeparate(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA,
                            GL_ONE, GL_ONE_MINUS_SRC_ALPHA);
        glUseProgram(ss->program);
        if (ss->u_resolution >= 0) glUniform2f(ss->u_resolution, (float)width, (float)height);
        if (ss->u_ui_env >= 0) glUniform4fv(ss->u_ui_env, 1, ctx->ui_env);
        if (ss->u_ui_ptr >= 0) glUniform4fv(ss->u_ui_ptr, 1, ctx->ui_ptr);
        if (req->atlas_tex != 0) {
            glActiveTexture(GL_TEXTURE0);
            glBindTexture(GL_TEXTURE_2D, (GLuint)req->atlas_tex);
            GLint flt = (req->ui_flags & HAL_UI_FLAG_LINEAR) ? GL_LINEAR : GL_NEAREST;
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, flt);
            glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, flt);
            if (ss->u_atlas >= 0) glUniform1i(ss->u_atlas, 0);
        }

        const bool use_inst = (fn_glVertexAttribDivisor != NULL &&
                               fn_glDrawArraysInstanced != NULL &&
                               atomic_load_explicit(&ctx->gles_version, memory_order_acquire) >= 3);
        if (use_inst) {
            glBindBuffer(GL_ARRAY_BUFFER, ctx->unit_quad_vbo);
            glEnableVertexAttribArray(0);
            glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 8, (const void *)0);
            fn_glVertexAttribDivisor(0, 0);

            glBindBuffer(GL_ARRAY_BUFFER, ctx->ui_inst_vbo);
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
            glDisableVertexAttribArray(0);
        } else {
            /* GLES 2.0 universal fallback (MNT Reform 2 etnaviv / Vivante GC7000L) */
            uint32_t need = req->ui_count * 6u * 26u;
            if (need > ctx->ui_gles2_cap) {
                float *nb = realloc(ctx->ui_gles2_buf, (size_t)need * sizeof(float));
                if (nb) {
                    ctx->ui_gles2_buf = nb;
                    ctx->ui_gles2_cap = need;
                }
            }
            if (ctx->ui_gles2_buf && need <= ctx->ui_gles2_cap) {
                float *dst = ctx->ui_gles2_buf;
                for (uint32_t i = 0; i < req->ui_count; i++) {
                    const float *inst = req->ui_instances + (size_t)i * 24u;
                    for (uint32_t v = 0; v < 6u; v++) {
                        dst[0] = k_unit_quad[v * 2u];
                        dst[1] = k_unit_quad[v * 2u + 1u];
                        memcpy(dst + 2, inst, 24u * sizeof(float));
                        dst += 26u;
                    }
                }
                glBindBuffer(GL_ARRAY_BUFFER, ctx->ui_inst_vbo);
                glBufferData(GL_ARRAY_BUFFER, (GLsizeiptr)((size_t)need * sizeof(float)),
                             ctx->ui_gles2_buf, GL_STREAM_DRAW);
                glEnableVertexAttribArray(0);
                glVertexAttribPointer(0, 2, GL_FLOAT, GL_FALSE, 104, (const void *)0);
                for (GLuint loc = 1; loc <= 6; loc++) {
                    glEnableVertexAttribArray(loc);
                    glVertexAttribPointer(loc, 4, GL_FLOAT, GL_FALSE, 104,
                                          (const void *)(uintptr_t)(8u + (loc - 1u) * 16u));
                }
                glDrawArrays(GL_TRIANGLES, 0, (GLsizei)(req->ui_count * 6u));
                for (GLuint loc = 0; loc <= 6; loc++) glDisableVertexAttribArray(loc);
            }
        }
        glBindBuffer(GL_ARRAY_BUFFER, 0);
        glFlush();
    }
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
    if (ping_pong && (req->ui_flags & HAL_UI_FLAG_SWAP)) {
        glFlush();
        pthread_mutex_lock(&ctx->tex_lock);
        struct kms_texture_slot *ts2 = &ctx->textures[tidx];
        if (ts2->in_use && !ts2->pending_destroy &&
            ts2->gen == kms_handle_gen(req->target_tex_id) &&
            ts2->is_gpu_target) {
            ts2->gpu_active = back_idx;
            ts2->gl_tex = ts2->gpu_tex[back_idx];
            ts2->gl_fbo = ts2->gpu_fbo[back_idx];
        }
        pthread_mutex_unlock(&ctx->tex_lock);
    }
    req->out_rc = 0;
}

static void exec_import_dmabuf(hal_ctx_t *ctx, struct kms_gl_req *req) {
    if (!fn_eglCreateImageKHR || !fn_glEGLImageTargetTexture2DOES) return;
    if (req->dmabuf_fd < 0) {
        /* Touch existing imported handle */
        uint32_t idx = kms_handle_index(req->target_tex_id);
        pthread_mutex_lock(&ctx->tex_lock);
        if (idx < KMS_MAX_TEXTURES && ctx->textures[idx].in_use &&
            ctx->textures[idx].gen == kms_handle_gen(req->target_tex_id)) {
            req->out_handle = req->target_tex_id;
            req->out_rc = 0;
        }
        pthread_mutex_unlock(&ctx->tex_lock);
        return;
    }

    EGLint attribs[24];
    int n = 0;
    attribs[n++] = EGL_WIDTH;  attribs[n++] = (EGLint)req->width;
    attribs[n++] = EGL_HEIGHT; attribs[n++] = (EGLint)req->height;
    attribs[n++] = EGL_LINUX_DRM_FOURCC_EXT; attribs[n++] = (EGLint)req->drm_format;
    attribs[n++] = EGL_DMA_BUF_PLANE0_FD_EXT; attribs[n++] = req->dmabuf_fd;
    attribs[n++] = EGL_DMA_BUF_PLANE0_OFFSET_EXT; attribs[n++] = (EGLint)req->offset;
    attribs[n++] = EGL_DMA_BUF_PLANE0_PITCH_EXT; attribs[n++] = (EGLint)req->stride;
    if (req->modifier != 0) {
        attribs[n++] = EGL_DMA_BUF_PLANE0_MODIFIER_LO_EXT;
        attribs[n++] = (EGLint)(req->modifier & 0xFFFFFFFFu);
        attribs[n++] = EGL_DMA_BUF_PLANE0_MODIFIER_HI_EXT;
        attribs[n++] = (EGLint)(req->modifier >> 32);
    }
    attribs[n++] = EGL_NONE;

    EGLImageKHR img = fn_eglCreateImageKHR(ctx->egl_dpy, EGL_NO_CONTEXT,
                                           EGL_LINUX_DMA_BUF_EXT, NULL, attribs);
    if (img == EGL_NO_IMAGE_KHR) return;

    GLuint tex = 0;
    glGenTextures(1, &tex);
    glBindTexture(GL_TEXTURE_2D, tex);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_CLAMP_TO_EDGE);
    glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_CLAMP_TO_EDGE);
    fn_glEGLImageTargetTexture2DOES(GL_TEXTURE_2D, img);
    glBindTexture(GL_TEXTURE_2D, 0);

    pthread_mutex_lock(&ctx->tex_lock);
    uint32_t slot = KMS_MAX_TEXTURES;
    if (req->target_tex_id != HAL_HANDLE_NULL) {
        uint32_t ei = kms_handle_index(req->target_tex_id);
        if (ei < KMS_MAX_TEXTURES && ctx->textures[ei].in_use &&
            ctx->textures[ei].gen == kms_handle_gen(req->target_tex_id)) {
            slot = ei;
            if (ctx->textures[ei].gl_tex) glDeleteTextures(1, &ctx->textures[ei].gl_tex);
            if (ctx->textures[ei].egl_image && fn_eglDestroyImageKHR) {
                fn_eglDestroyImageKHR(ctx->egl_dpy, ctx->textures[ei].egl_image);
            }
            if (ctx->textures[ei].dmabuf_fd >= 0) close(ctx->textures[ei].dmabuf_fd);
        }
    }
    if (slot == KMS_MAX_TEXTURES) {
        for (uint32_t i = 0; i < KMS_MAX_TEXTURES; i++) {
            if (!ctx->textures[i].in_use) {
                slot = i;
                memset(&ctx->textures[i], 0, sizeof(ctx->textures[i]));
                ctx->textures[i].in_use = true;
                ctx->textures[i].gen = ++ctx->tex_gen;
                if (ctx->textures[i].gen == 0) ctx->textures[i].gen = ++ctx->tex_gen;
                ctx->textures[i].handle = kms_make_handle(ctx->textures[i].gen, i);
                break;
            }
        }
    }
    if (slot < KMS_MAX_TEXTURES) {
        struct kms_texture_slot *ts = &ctx->textures[slot];
        ts->is_dmabuf = true;
        ts->is_gpu_target = true;
        ts->width = req->width;
        ts->height = req->height;
        ts->gl_tex = tex;
        ts->egl_image = img;
        ts->dmabuf_fd = req->dmabuf_fd;
        req->out_handle = ts->handle;
        req->out_rc = 0;
    } else {
        glDeleteTextures(1, &tex);
        if (fn_eglDestroyImageKHR) fn_eglDestroyImageKHR(ctx->egl_dpy, img);
    }
    pthread_mutex_unlock(&ctx->tex_lock);
}

static void exec_capture_rgba(hal_ctx_t *ctx, struct kms_gl_req *req) {
    struct kms_output *target = NULL;
    pthread_mutex_lock(&ctx->out_lock);
    for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use && ctx->outputs[i].enabled) {
            if (req->output_id == HAL_HANDLE_NULL || ctx->outputs[i].handle == req->output_id) {
                target = &ctx->outputs[i];
                break;
            }
        }
    }
    pthread_mutex_unlock(&ctx->out_lock);
    if (!target) return;

    uint32_t w = target->width;
    uint32_t h = target->height;
    size_t need = (size_t)w * (size_t)h * 4u;
    if (!req->capture_out || req->capture_cap < need) return;

    if (ctx->cfg.headless_p) {
        glBindFramebuffer(GL_FRAMEBUFFER, target->headless_fbo);
    } else if (target->egl_surf != EGL_NO_SURFACE) {
        eglMakeCurrent(ctx->egl_dpy, target->egl_surf, target->egl_surf, ctx->egl_ctx);
        glBindFramebuffer(GL_FRAMEBUFFER, 0);
    }
    glPixelStorei(GL_PACK_ALIGNMENT, 4);
    glReadPixels(0, 0, (GLsizei)w, (GLsizei)h, GL_RGBA, GL_UNSIGNED_BYTE, req->capture_out);
    /* Flip Y from OpenGL bottom-left origin into standard top-down RGBA8888 */
    size_t row_bytes = (size_t)w * 4u;
    uint8_t *tmp = malloc(row_bytes);
    if (tmp) {
        for (uint32_t y = 0; y < h / 2u; y++) {
            uint8_t *top = req->capture_out + (size_t)y * row_bytes;
            uint8_t *bot = req->capture_out + (size_t)(h - 1u - y) * row_bytes;
            memcpy(tmp, top, row_bytes);
            memcpy(top, bot, row_bytes);
            memcpy(bot, tmp, row_bytes);
        }
        free(tmp);
    }
    if (ctx->cfg.headless_p) glBindFramebuffer(GL_FRAMEBUFFER, 0);
    req->out_w = w;
    req->out_h = h;
    req->out_rc = 0;
}

void kms_gl_exec_req(hal_ctx_t *ctx, struct kms_gl_req *req) {
    if (!req) return;
    if (ctx->cfg.headless_p) {
        eglMakeCurrent(ctx->egl_dpy, EGL_NO_SURFACE, EGL_NO_SURFACE, ctx->egl_ctx);
    } else {
        for (uint32_t i = 0; i < KMS_MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use && ctx->outputs[i].egl_surf != EGL_NO_SURFACE) {
                eglMakeCurrent(ctx->egl_dpy, ctx->outputs[i].egl_surf, ctx->outputs[i].egl_surf, ctx->egl_ctx);
                break;
            }
        }
    }
    switch (req->op) {
    case KMS_GL_OP_SHADER_CREATE:   exec_shader_create(ctx, req, false); break;
    case KMS_GL_OP_CREATE_PIPELINE: exec_shader_create(ctx, req, true);  break;
    case KMS_GL_OP_SHADER_DESTROY:  exec_shader_destroy(ctx, req);       break;
    case KMS_GL_OP_TARGET_CREATE:   exec_target_create(ctx, req);        break;
    case KMS_GL_OP_SHADER_RENDER:   exec_shader_render(ctx, req);        break;
    case KMS_GL_OP_UPLOAD_ATLAS:    exec_upload_atlas(ctx, req);         break;
    case KMS_GL_OP_DRAW_UI_BATCH:   exec_draw_ui_batch(ctx, req);        break;
    case KMS_GL_OP_IMPORT_DMABUF:   exec_import_dmabuf(ctx, req);        break;
    case KMS_GL_OP_CAPTURE_RGBA:        exec_capture_rgba(ctx, req);         break;
    case KMS_GL_OP_DESTROY_TEX:         kms_gl_sync_textures(ctx); req->out_rc = 0; break;
    case KMS_GL_OP_APPLY_OUTPUT_CONFIG:
        req->out_rc = kms_apply_output_config_on_render_thread(ctx, req->output_heads, req->output_head_count);
        break;
    case KMS_GL_OP_SET_OUTPUT_POWER:
        req->out_rc = kms_set_output_power_on_render_thread(ctx, req->output_id, req->power_on);
        break;
    default: break;
    }
}
