#ifndef GENERIX_SHADER_EGL_SHIM_H
#define GENERIX_SHADER_EGL_SHIM_H

#include <stdint.h>
#include "hal.h"

#ifdef __cplusplus
extern "C" {
#endif

typedef struct gx_shader_egl_ctx gx_shader_egl_ctx_t;

gx_shader_egl_ctx_t *gx_shader_egl_create(char *err_buf, uint32_t err_cap);
void                 gx_shader_egl_destroy(gx_shader_egl_ctx_t *ctx);
int                  gx_shader_egl_info(gx_shader_egl_ctx_t *ctx, char *out_buf, uint32_t cap);
uint32_t             gx_shader_egl_compile(gx_shader_egl_ctx_t *ctx, const char *frag_glsl,
                                           char *err_buf, uint32_t err_cap);
void                 gx_shader_egl_program_destroy(gx_shader_egl_ctx_t *ctx, uint32_t prog_id);
uint32_t             gx_shader_egl_upload_texture(gx_shader_egl_ctx_t *ctx,
                                                  uint32_t width, uint32_t height,
                                                  const uint8_t *bgra_premul, uint32_t stride);
void                 gx_shader_egl_texture_destroy(gx_shader_egl_ctx_t *ctx, uint32_t tex_id);
int                  gx_shader_egl_render_bgra(gx_shader_egl_ctx_t *ctx, uint32_t prog_id,
                                               uint32_t width, uint32_t height,
                                               float time_sec, float scale,
                                               const hal_shader_uniform_t *uniforms,
                                               uint32_t uniform_count,
                                               uint8_t *out_bgra, uint32_t out_stride);

#ifdef __cplusplus
}
#endif

#endif /* GENERIX_SHADER_EGL_SHIM_H */
