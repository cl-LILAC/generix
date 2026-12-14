#define _POSIX_C_SOURCE 200809L
#include "hal_wlroots_priv.h"

#include <drm_fourcc.h>
#include <errno.h>
#include <pixman.h>
#include <stdlib.h>
#include <string.h>

#include <wlr/interfaces/wlr_buffer.h>
#include <wlr/render/wlr_texture.h>
#include <wlr/types/wlr_output.h>
#include <wlr/types/wlr_scene.h>
#include <wlr/types/wlr_xdg_shell.h>
#include <wlr/xwayland.h>

/* --------------------------------------------------------------------------
 * Custom CPU-backed wlr_buffer for Lisp-uploaded textures (ARGB8888)
 * -------------------------------------------------------------------------- */
struct hal_wlr_buffer {
    struct wlr_buffer base;
    uint8_t          *data;
    size_t            stride;
    uint32_t          format;
};

static void hal_buf_destroy(struct wlr_buffer *wlr_buf) {
    struct hal_wlr_buffer *buf = wl_container_of(wlr_buf, buf, base);
    free(buf->data);
    free(buf);
}

static bool hal_buf_begin_data_ptr_access(struct wlr_buffer *wlr_buf,
                                          uint32_t flags,
                                          void **data,
                                          uint32_t *format,
                                          size_t *stride) {
    if (flags & WLR_BUFFER_DATA_PTR_ACCESS_WRITE) {
        return false;
    }
    struct hal_wlr_buffer *buf = wl_container_of(wlr_buf, buf, base);
    *data = buf->data;
    *format = buf->format;
    *stride = buf->stride;
    return true;
}

static void hal_buf_end_data_ptr_access(struct wlr_buffer *wlr_buf) {
    (void)wlr_buf;
}

static const struct wlr_buffer_impl hal_wlr_buffer_impl = {
    .destroy = hal_buf_destroy,
    .begin_data_ptr_access = hal_buf_begin_data_ptr_access,
    .end_data_ptr_access = hal_buf_end_data_ptr_access,
};

static struct hal_wlr_buffer *hal_wlr_buffer_create_copy(const uint8_t *argb_src,
                                                         uint32_t width,
                                                         uint32_t height) {
    struct hal_wlr_buffer *buf = calloc(1, sizeof(*buf));
    if (!buf) return NULL;
    size_t stride = (size_t)width * 4u;
    buf->data = malloc(stride * (size_t)height);
    if (!buf->data) {
        free(buf);
        return NULL;
    }
    memcpy(buf->data, argb_src, stride * (size_t)height);
    buf->stride = stride;
    buf->format = DRM_FORMAT_ARGB8888;
    wlr_buffer_init(&buf->base, &hal_wlr_buffer_impl, (int)width, (int)height);
    return buf;
}

static void rgba_u32_to_float4(uint32_t rgba, float out[4]) {
    out[0] = (float)((rgba >> 24) & 0xFFu) / 255.0f;
    out[1] = (float)((rgba >> 16) & 0xFFu) / 255.0f;
    out[2] = (float)((rgba >>  8) & 0xFFu) / 255.0f;
    out[3] = (float)((rgba >>  0) & 0xFFu) / 255.0f;
}

static struct hal_texture_slot *find_texture(hal_ctx_t *ctx, hal_handle_t h) {
    uint32_t idx = handle_index(h);
    if (idx >= MAX_TEXTURES) return NULL;
    struct hal_texture_slot *slot = &ctx->textures[idx];
    if (!slot->in_use || slot->gen != handle_gen(h)) return NULL;
    return slot;
}

/* --------------------------------------------------------------------------
 * Scene Application: Translate Lisp's hal_frame_buffer_t -> wlr_scene
 * -------------------------------------------------------------------------- */
static void clear_transient_scene_children(struct wlr_scene_tree *tree) {
    /* Persistent foreign surface subtrees have node->data != NULL; transient
     * rects and native Lisp textured quads have node->data == NULL. */
    struct wlr_scene_node *node, *tmp;
    wl_list_for_each_safe(node, tmp, &tree->children, link) {
        if (node->data == NULL) {
            wlr_scene_node_destroy(node);
        }
    }
}

static bool refresh_dirty_textures_on_wlr_thread(hal_ctx_t *ctx, bool update_scene_in_place) {
    uint32_t n_updates = 0;
    struct hal_tex_update *updates = ctx->tex_updates;

    pthread_mutex_lock(&ctx->tex_lock);
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        struct hal_texture_slot *slot = &ctx->textures[i];
        if (slot->pending_destroy) {
            struct hal_tex_update *u = &updates[n_updates++];
            u->old_buf = slot->wlr_buf;
            u->new_buf = NULL;
            u->old_pixels = slot->argb_pixels;
            u->dx0 = u->dy0 = u->dx1 = u->dy1 = 0;
            u->width = slot->width;
            u->height = slot->height;
            u->dirty_box_valid = false;
            u->destroyed = true;

            slot->wlr_buf = NULL;
            slot->argb_pixels = NULL;
            slot->dirty = false;
            slot->dirty_box_valid = false;
            slot->pending_destroy = false;
            slot->in_use = false;
            continue;
        }
        if (slot->in_use && slot->dirty && slot->argb_pixels) {
            struct hal_wlr_buffer *nb =
                hal_wlr_buffer_create_copy(slot->argb_pixels, slot->width, slot->height);
            if (nb) {
                struct hal_tex_update *u = &updates[n_updates++];
                u->old_buf = slot->wlr_buf;
                u->new_buf = nb;
                u->old_pixels = NULL;
                u->dx0 = slot->dirty_x0;
                u->dy0 = slot->dirty_y0;
                u->dx1 = slot->dirty_x1;
                u->dy1 = slot->dirty_y1;
                u->width = slot->width;
                u->height = slot->height;
                u->dirty_box_valid = slot->dirty_box_valid;
                u->destroyed = false;

                slot->wlr_buf = nb;
                slot->dirty = false;
                slot->dirty_box_valid = false;
            }
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);

    if (n_updates == 0) return false;

    bool scene_touched = false;
    if (update_scene_in_place && ctx->layer_windows) {
        struct wlr_scene_node *node, *tmp;
        wl_list_for_each_safe(node, tmp, &ctx->layer_windows->children, link) {
            if (node->data != NULL || node->type != WLR_SCENE_NODE_BUFFER) continue;
            struct wlr_scene_buffer *sb = wlr_scene_buffer_from_node(node);
            if (!sb->buffer) continue;
            for (uint32_t j = 0; j < n_updates; j++) {
                struct hal_tex_update *u = &updates[j];
                if (!u->old_buf || sb->buffer != &u->old_buf->base) continue;
                if (u->destroyed) {
                    wlr_scene_node_destroy(node);
                    scene_touched = true;
                } else if (u->new_buf) {
                    if (u->dirty_box_valid && u->dx1 > u->dx0 && u->dy1 > u->dy0 &&
                        !(u->dx0 == 0 && u->dy0 == 0 && u->dx1 == u->width && u->dy1 == u->height)) {
                        pixman_region32_t dmg;
                        pixman_region32_init_rect(&dmg,
                                                  (int)u->dx0, (int)u->dy0,
                                                  (unsigned int)(u->dx1 - u->dx0),
                                                  (unsigned int)(u->dy1 - u->dy0));
                        wlr_scene_buffer_set_buffer_with_damage(sb, &u->new_buf->base, &dmg);
                        pixman_region32_fini(&dmg);
                    } else {
                        wlr_scene_buffer_set_buffer(sb, &u->new_buf->base);
                    }
                    scene_touched = true;
                }
                break;
            }
        }
    }

    /* Drop old wlroots buffers and free destroyed pixel arrays outside tex_lock. */
    for (uint32_t j = 0; j < n_updates; j++) {
        if (updates[j].old_buf) {
            wlr_buffer_drop(&updates[j].old_buf->base);
        }
        if (updates[j].old_pixels) {
            free(updates[j].old_pixels);
        }
    }
    return scene_touched;
}

static void apply_frame_packet(hal_ctx_t *ctx, bool force) {
    if (ctx->layer_xw_popups)
        wlr_scene_node_set_enabled(&ctx->layer_xw_popups->node,
            !(atomic_load_explicit(&ctx->input_grab_flags, memory_order_relaxed) & HAL_HIDE_POPUPS));

    uint32_t count = 0;
    bool rebuild = false;
    pthread_mutex_lock(&ctx->swap_lock);
    uint64_t commits = atomic_load_explicit(&ctx->swap.commit_count, memory_order_acquire);
    if (force || commits != ctx->last_applied_commit) {
        ctx->last_applied_commit = commits;
        uint32_t active = atomic_load_explicit(&ctx->swap.active_idx, memory_order_acquire) & 1u;
        const hal_frame_buffer_t *fb = &ctx->swap.buffers[active];
        count = fb->op_count;
        if (count > HAL_MAX_DRAW_OPS) count = HAL_MAX_DRAW_OPS;
        if (count > 0) {
            memcpy(ctx->frame_ops_snap, fb->ops, (size_t)count * sizeof(hal_draw_op_t));
        }
        rebuild = true;
    }
    pthread_mutex_unlock(&ctx->swap_lock);

    refresh_dirty_textures_on_wlr_thread(ctx, !rebuild);

    if (!rebuild) {
        return;
    }

    clear_transient_scene_children(ctx->layer_windows);

    /* Track which foreign surfaces were explicitly placed this frame */
    bool surface_placed[MAX_SURFACES];
    memset(surface_placed, 0, sizeof(surface_placed));

    for (uint32_t i = 0; i < count; i++) {
        const hal_draw_op_t *op = &ctx->frame_ops_snap[i];
        struct wlr_scene_tree *target_layer = ctx->layer_windows;

        switch (op->kind) {
        case HAL_OP_CLEAR: {
            float c[4];
            rgba_u32_to_float4(op->color_rgba, c);
            wlr_scene_rect_set_color(ctx->bg_rect, c);
            break;
        }
        case HAL_OP_RECT: {
            int x = (int)op->x, y = (int)op->y;
            int w = (int)op->w, h = (int)op->h;
            if (w <= 0 || h <= 0) break;

            if ((op->color_rgba & 0xFFu) > 0u) {
                float fill[4];
                rgba_u32_to_float4(op->color_rgba, fill);
                struct wlr_scene_rect *r = wlr_scene_rect_create(target_layer, w, h, fill);
                if (r) wlr_scene_node_set_position(&r->node, x, y);
            }
            int bw = (int)op->u0;
            if (bw > 0 && (op->border_rgba & 0xFFu) > 0u) {
                float bc[4];
                rgba_u32_to_float4(op->border_rgba, bc);
                struct wlr_scene_rect *top = wlr_scene_rect_create(target_layer, w, bw, bc);
                if (top) wlr_scene_node_set_position(&top->node, x, y);
                struct wlr_scene_rect *bot = wlr_scene_rect_create(target_layer, w, bw, bc);
                if (bot) wlr_scene_node_set_position(&bot->node, x, y + h - bw);
                struct wlr_scene_rect *lft = wlr_scene_rect_create(target_layer, bw, h, bc);
                if (lft) wlr_scene_node_set_position(&lft->node, x, y);
                struct wlr_scene_rect *rgt = wlr_scene_rect_create(target_layer, bw, h, bc);
                if (rgt) wlr_scene_node_set_position(&rgt->node, x + w - bw, y);
            }
            break;
        }
        case HAL_OP_FOREIGN_SURFACE: {
            struct hal_surface_slot *slot = hal_priv_find_surface(ctx, op->handle);
            if (slot && slot->mapped && slot->scene_tree && !(slot->is_xwayland && slot->xw_popup)) {
                uint32_t idx = handle_index(op->handle);
                surface_placed[idx] = true;
                wlr_scene_node_set_enabled(&slot->scene_tree->node, true);
                int px = (int)op->x;
                int py = (int)op->y;
                /* scene_xdg_surface_create already positions the surface relative
                 * to xdg_surface.geometry. The node origin is the window origin. */
                if (slot->is_xwayland && slot->xsurface) {
                    int16_t nx = (int16_t)px;
                    int16_t ny = (int16_t)py;
                    uint16_t nw = slot->xw_has_size ? slot->xw_w : slot->xsurface->width;
                    uint16_t nh = slot->xw_has_size ? slot->xw_h : slot->xsurface->height;
                    slot->xw_has_pos = true;
                    slot->xw_x = nx;
                    slot->xw_y = ny;
                    if (!slot->xsurface->override_redirect && nw > 0 && nh > 0 &&
                        (slot->xsurface->x != nx || slot->xsurface->y != ny)) {
                        wlr_xwayland_surface_configure(slot->xsurface, nx, ny, nw, nh);
                    }
                }
                wlr_scene_node_set_position(&slot->scene_tree->node, px, py);
                wlr_scene_node_raise_to_top(&slot->scene_tree->node);
            }
            break;
        }
        case HAL_OP_TEXTURED_QUAD: {
            struct hal_texture_slot *ts = find_texture(ctx, op->handle);
            if (ts && ts->wlr_buf) {
                struct wlr_scene_buffer *sb =
                    wlr_scene_buffer_create(target_layer, &ts->wlr_buf->base);
                if (sb) {
                    wlr_scene_node_set_position(&sb->node, (int)op->x, (int)op->y);
                    int dw = (int)op->w, dh = (int)op->h;
                    if (dw > 0 && dh > 0) {
                        wlr_scene_buffer_set_dest_size(sb, dw, dh);
                    }
                }
            }
            break;
        }
        default:
            break;
        }
    }

    /* Hide mapped surfaces not included in the current Lisp frame packet */
    for (uint32_t i = 0; i < MAX_SURFACES; i++) {
        struct hal_surface_slot *slot = &ctx->surfaces[i];
        if (slot->in_use && slot->scene_tree && !(slot->is_xwayland && slot->xw_popup) && !surface_placed[i]) {
            wlr_scene_node_set_enabled(&slot->scene_tree->node, false);
        }
    }
}

/* --------------------------------------------------------------------------
 * Output Render + Optional Pixel Readback (Screenshot Capture)
 * -------------------------------------------------------------------------- */
void hal_priv_render_output_slot(struct hal_output_slot *oslot) {
    hal_ctx_t *ctx = oslot->ctx;
    if (!oslot->wlr_output->enabled) return;
    apply_frame_packet(ctx, false);

    struct wlr_output *out = oslot->wlr_output;
    struct wlr_scene_output *sout = oslot->scene_output;

    uint8_t *dst = NULL;
    uint32_t capacity = 0;
    pthread_mutex_lock(&ctx->cap_lock);
    if (ctx->cap_pending && !ctx->cap_in_progress &&
        (ctx->cap_output == HAL_HANDLE_NULL || ctx->cap_output == oslot->handle)) {
        ctx->cap_in_progress = true;
        dst = ctx->cap_dst;
        capacity = ctx->cap_max_bytes;
    }
    pthread_mutex_unlock(&ctx->cap_lock);

    if (dst) {
        int rc = -1;
        uint32_t width = 0, height = 0;
        struct wlr_output_state state;
        wlr_output_state_init(&state);
        if (wlr_scene_output_build_state(sout, &state, NULL) && state.buffer) {
            int bw = state.buffer->width;
            int bh = state.buffer->height;
            uint64_t needed = (uint64_t)(uint32_t)bw * (uint32_t)bh * 4u;

            if (bw > 0 && bh > 0 && needed <= capacity) {
                struct wlr_texture *tex = wlr_texture_from_buffer(ctx->renderer, state.buffer);
                if (tex) {
                    uint8_t *tmp = malloc(needed);
                    if (tmp) {
                        struct wlr_texture_read_pixels_options opts = {
                            .data = tmp,
                            .format = DRM_FORMAT_ARGB8888,
                            .stride = (uint32_t)bw * 4u,
                            .dst_x = 0,
                            .dst_y = 0,
                        };
                        if (wlr_texture_read_pixels(tex, &opts)) {
                            /* Convert little-endian ARGB8888 (B,G,R,A bytes) -> R,G,B,A */
                            for (uint32_t p = 0; p < needed; p += 4u) {
                                dst[p + 0] = tmp[p + 2];
                                dst[p + 1] = tmp[p + 1];
                                dst[p + 2] = tmp[p + 0];
                                dst[p + 3] = tmp[p + 3];
                            }
                            width = (uint32_t)bw;
                            height = (uint32_t)bh;
                            rc = 0;
                        }
                        free(tmp);
                    }
                    wlr_texture_destroy(tex);
                }
            }
            wlr_output_commit_state(out, &state);
        }
        pthread_mutex_lock(&ctx->cap_lock);
        ctx->cap_rc = rc;
        ctx->cap_w = width;
        ctx->cap_h = height;
        ctx->cap_pending = false;
        ctx->cap_done = true;
        ctx->cap_in_progress = false;
        pthread_cond_broadcast(&ctx->cap_cond);
        pthread_mutex_unlock(&ctx->cap_lock);
        wlr_output_state_finish(&state);
    } else {
        wlr_scene_output_commit(sout, NULL);
    }

    struct timespec now_ts;
    clock_gettime(CLOCK_MONOTONIC, &now_ts);
    wlr_scene_output_send_frame_done(sout, &now_ts);

    atomic_fetch_add_explicit(&ctx->swap.scanout_count, 1, memory_order_release);
    oslot->frame_seq++;
}

int hal_priv_on_headless_timer(void *data) {
    hal_ctx_t *ctx = data;
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use) {
            hal_priv_render_output_slot(&ctx->outputs[i]);
        }
    }
    uint32_t hz = ctx->cfg.refresh_hz ? ctx->cfg.refresh_hz : 60u;
    int ms = (int)(1000u / hz);
    if (ms < 1) ms = 1;
    wl_event_source_timer_update(ctx->headless_timer, ms);
    return 0;
}

void hal_priv_drop_scene_buffers(hal_ctx_t *ctx) {
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        if (ctx->textures[i].wlr_buf) {
            wlr_buffer_drop(&ctx->textures[i].wlr_buf->base);
            ctx->textures[i].wlr_buf = NULL;
        }
    }
}

void hal_priv_refresh_textures(hal_ctx_t *ctx) {
    bool touched = refresh_dirty_textures_on_wlr_thread(ctx, true);
    if (touched && !ctx->cfg.headless_p) {
        for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
            if (ctx->outputs[i].in_use && ctx->outputs[i].wlr_output &&
                ctx->outputs[i].wlr_output->enabled) {
                wlr_output_schedule_frame(ctx->outputs[i].wlr_output);
            }
        }
    }
}

void hal_priv_handle_frame_commit(hal_ctx_t *ctx) {
    apply_frame_packet(ctx, false);
    for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
        if (ctx->outputs[i].in_use) {
            if (ctx->cfg.headless_p) {
                hal_priv_render_output_slot(&ctx->outputs[i]);
            } else {
                wlr_output_schedule_frame(ctx->outputs[i].wlr_output);
            }
        }
    }
}

void hal_priv_scene_command(hal_ctx_t *ctx, ctrl_msg_t msg) {
    switch (msg.kind) {
    case CTRL_TEXTURE_REFRESH:
    case CTRL_TEXTURE_DESTROY:
        hal_priv_refresh_textures(ctx);
        break;
    case CTRL_FRAME_COMMIT:
        hal_priv_handle_frame_commit(ctx);
        break;
    case CTRL_CAPTURE_REQUEST: {
        pthread_mutex_lock(&ctx->cap_lock);
        hal_handle_t target = ctx->cap_output;
        pthread_mutex_unlock(&ctx->cap_lock);
        struct hal_output_slot *chosen = NULL;
        for (uint32_t i = 0; i < MAX_OUTPUTS; i++) {
            if (!ctx->outputs[i].in_use || !ctx->outputs[i].wlr_output ||
                !ctx->outputs[i].wlr_output->enabled) {
                continue;
            }
            if (target != HAL_HANDLE_NULL) {
                if (ctx->outputs[i].handle == target) {
                    chosen = &ctx->outputs[i];
                    break;
                }
            } else {
                chosen = &ctx->outputs[i];
                break;
            }
        }
        if (chosen) {
            hal_priv_render_output_slot(chosen);
        } else {
            pthread_mutex_lock(&ctx->cap_lock);
            if (ctx->cap_pending && !ctx->cap_in_progress) {
                ctx->cap_rc = -1;
                ctx->cap_w = 0;
                ctx->cap_h = 0;
                ctx->cap_pending = false;
                ctx->cap_done = true;
                pthread_cond_broadcast(&ctx->cap_cond);
            }
            pthread_mutex_unlock(&ctx->cap_lock);
        }
        break;
    }
    default:
        break;
    }
}

hal_handle_t hal_texture_create(hal_ctx_t *ctx, uint32_t width, uint32_t height, uint32_t format) {
    if (!ctx || width == 0 || height == 0) return HAL_HANDLE_NULL;
    pthread_mutex_lock(&ctx->tex_lock);
    hal_handle_t h = HAL_HANDLE_NULL;
    for (uint32_t i = 0; i < MAX_TEXTURES; i++) {
        if (!ctx->textures[i].in_use && !ctx->textures[i].pending_destroy) {
            struct hal_texture_slot *s = &ctx->textures[i];
            s->argb_pixels = calloc((size_t)width * (size_t)height, 4u);
            if (!s->argb_pixels) break;
            s->in_use = true;
            s->pending_destroy = false;
            s->gen++;
            s->handle = make_handle(s->gen, i);
            s->width = width;
            s->height = height;
            s->format = format;
            s->wlr_buf = NULL;
            s->dirty = true;
            s->dirty_box_valid = true;
            s->dirty_x0 = 0;
            s->dirty_y0 = 0;
            s->dirty_x1 = width;
            s->dirty_y1 = height;
            h = s->handle;
            break;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    return h;
}

void hal_texture_upload_region(hal_ctx_t *ctx, hal_handle_t texture_id,
                               uint32_t x, uint32_t y, uint32_t w, uint32_t h,
                               const void *pixels, uint32_t stride) {
    if (!ctx || !pixels || w == 0 || h == 0) return;
    const uint8_t *src = pixels;
    bool updated = false;
    pthread_mutex_lock(&ctx->tex_lock);
    struct hal_texture_slot *s = find_texture(ctx, texture_id);
    if (s && !s->pending_destroy && s->argb_pixels &&
        x <= s->width && w <= s->width - x &&
        y <= s->height && h <= s->height - y) {
        if (s->format == HAL_TEX_FMT_BGRA8888_PREMUL) {
            /* Zero-swizzle fast path: already premultiplied little-endian ARGB8888 (B,G,R,A) */
            size_t row_bytes = (size_t)w * 4u;
            for (uint32_t row = 0; row < h; row++) {
                const uint8_t *sr = src + (size_t)row * (size_t)stride;
                uint8_t *dr = s->argb_pixels + ((size_t)(y + row) * (size_t)s->width + (size_t)x) * 4u;
                memcpy(dr, sr, row_bytes);
            }
        } else {
            for (uint32_t row = 0; row < h; row++) {
                const uint8_t *sr = src + (size_t)row * (size_t)stride;
                uint8_t *dr = s->argb_pixels + ((size_t)(y + row) * (size_t)s->width + (size_t)x) * 4u;
                /* Convert RGBA8 (straight alpha) -> premultiplied little-endian ARGB8888 (B,G,R,A) */
                for (uint32_t col = 0; col < w; col++) {
                    uint32_t r = sr[col * 4u + 0];
                    uint32_t g = sr[col * 4u + 1];
                    uint32_t b = sr[col * 4u + 2];
                    uint32_t a = sr[col * 4u + 3];
                    dr[col * 4u + 0] = (uint8_t)((b * a + 127u) / 255u);
                    dr[col * 4u + 1] = (uint8_t)((g * a + 127u) / 255u);
                    dr[col * 4u + 2] = (uint8_t)((r * a + 127u) / 255u);
                    dr[col * 4u + 3] = (uint8_t)a;
                }
            }
        }
        if (!s->dirty || !s->dirty_box_valid) {
            s->dirty_x0 = x;
            s->dirty_y0 = y;
            s->dirty_x1 = x + w;
            s->dirty_y1 = y + h;
            s->dirty_box_valid = true;
        } else {
            if (x < s->dirty_x0) s->dirty_x0 = x;
            if (y < s->dirty_y0) s->dirty_y0 = y;
            if (x + w > s->dirty_x1) s->dirty_x1 = x + w;
            if (y + h > s->dirty_y1) s->dirty_y1 = y + h;
        }
        s->dirty = true;
        updated = true;
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (updated) {
        atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
        hal_priv_signal_ctrl(ctx);
    }
}

void hal_texture_destroy(hal_ctx_t *ctx, hal_handle_t texture_id) {
    if (!ctx) return;
    bool queued = false;
    pthread_mutex_lock(&ctx->tex_lock);
    struct hal_texture_slot *s = find_texture(ctx, texture_id);
    if (s) {
        if (s->wlr_buf == NULL) {
            /* Never materialized as a wlroots buffer yet: reclaim slot immediately. */
            free(s->argb_pixels);
            s->argb_pixels = NULL;
            s->dirty = false;
            s->dirty_box_valid = false;
            s->pending_destroy = false;
            s->in_use = false;
        } else {
            s->pending_destroy = true;
            s->dirty = false;
            s->dirty_box_valid = false;
            queued = true;
        }
    }
    pthread_mutex_unlock(&ctx->tex_lock);
    if (queued) {
        atomic_store_explicit(&ctx->tex_refresh_pending, true, memory_order_release);
        hal_priv_signal_ctrl(ctx);
    }
}

int hal_capture_rgba(hal_ctx_t *ctx, hal_handle_t output_id,
                     uint8_t *out_rgba, uint32_t max_bytes,
                     uint32_t *out_width, uint32_t *out_height) {
    if (!ctx || !out_rgba || !atomic_load(&ctx->running)) return -1;

    pthread_mutex_lock(&ctx->cap_lock);
    if (ctx->cap_dst || ctx->cap_in_progress) {
        pthread_mutex_unlock(&ctx->cap_lock);
        return -1;
    }
    ctx->cap_output = output_id;
    ctx->cap_dst = out_rgba;
    ctx->cap_max_bytes = max_bytes;
    ctx->cap_w = 0;
    ctx->cap_h = 0;
    ctx->cap_rc = -1;
    ctx->cap_done = false;
    ctx->cap_pending = true;
    pthread_mutex_unlock(&ctx->cap_lock);

    ctrl_msg_t msg = { .kind = CTRL_CAPTURE_REQUEST };
    hal_priv_push_ctrl(ctx, msg);

    struct timespec deadline;
    clock_gettime(CLOCK_REALTIME, &deadline);
    deadline.tv_sec += 2;

    pthread_mutex_lock(&ctx->cap_lock);
    while (!ctx->cap_done) {
        if (pthread_cond_timedwait(&ctx->cap_cond, &ctx->cap_lock, &deadline) == ETIMEDOUT && !ctx->cap_done) {
            ctx->cap_pending = false;
            ctx->cap_dst = NULL;
            while (ctx->cap_in_progress)
                pthread_cond_wait(&ctx->cap_cond, &ctx->cap_lock);
            pthread_mutex_unlock(&ctx->cap_lock);
            return -2;
        }
    }
    int rc = ctx->cap_rc;
    if (out_width) *out_width = ctx->cap_w;
    if (out_height) *out_height = ctx->cap_h;
    ctx->cap_dst = NULL;
    pthread_mutex_unlock(&ctx->cap_lock);
    return rc;
}
